;; Payment Processor integrating with sBTC Registry
;; NOTE: Update SBTC-REGISTRY and SBTC-TOKEN constants to the correct contract identifiers
;; before deploying on a specific network (testnet/mainnet).

(define-data-var contract-owner principal tx-sender)

;; External contracts (placeholders - replace with real deployed identifiers)
(define-constant SBTC-REGISTRY 'SP0000000000000000000000000000000000000000.sbtc-registry)
(define-constant SBTC-TOKEN    'SP0000000000000000000000000000000000000000.sbtc-token)

;; Error codes
(define-constant ERR-UNAUTHORIZED (err u400))
(define-constant ERR-PAYMENT-NOT-FOUND (err u404))
(define-constant ERR-INVALID-STATE (err u405))

;; Merchant configuration
(define-map merchants
  { merchant: principal }
  {
    active: bool,
    fee-rate: uint,               ;; basis points (e.g., 250 = 2.50%)
    webhook-url: (string-utf8 200),
    min-payout: uint,
    auto-payout: bool
  }
)

;; Payment tracking
(define-map payments
  { payment-id: (string-ascii 64) }
  {
    merchant: principal,
    customer: principal,
    amount: uint,
    status: (string-ascii 20),                      ;; "pending" | "processing" | "confirmed" | "failed"
    btc-recipient: {version: (buff 1), hashbytes: (buff 32)},
    max-fee: uint,

    sbtc-request-id: (optional uint),               ;; sBTC Registry withdrawal request ID
    created-at: uint,
    confirmed-at: (optional uint),

    bitcoin-txid: (optional (buff 32)),             ;; when accepted
    output-index: (optional uint),
    fee-paid: (optional uint),

    metadata: (string-utf8 500)
  }
)

;; ========== Read-only helpers ==========

(define-read-only (get-payment (pid (string-ascii 64)))
  (map-get? payments {payment-id: pid})
)

(define-read-only (get-merchant (who principal))
  (map-get? merchants {merchant: who})
)

(define-read-only (get-owner)
  (var-get contract-owner)
)

;; ========== Admin ==========

(define-public (set-owner (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (var-set contract-owner new-owner)
    (ok new-owner))
)

(define-public (register-merchant
  (webhook-url (string-utf8 200))
  (fee-rate-bp uint)
  (min-payout uint)
  (auto-payout bool))
  (begin
    (map-set merchants {merchant: tx-sender} {
      active: true,
      fee-rate: fee-rate-bp,
      webhook-url: webhook-url,
      min-payout: min-payout,
      auto-payout: auto-payout
    })
    (ok true))
)

(define-public (set-merchant-active (who principal) (active bool))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (let ((conf (map-get? merchants {merchant: who})))
      (asserts! (is-some conf) ERR-PAYMENT-NOT-FOUND)
      (map-set merchants {merchant: who}
        (merge (unwrap-panic conf) {active: active}))
      (ok active)))
)

;; ========== Payment lifecycle ==========

;; Create a payment intent that will be executed via sBTC Registry withdrawal
(define-public (create-payment-intent
  (payment-id (string-ascii 64))
  (merchant principal)
  (amount uint)
  (btc-recipient {version: (buff 1), hashbytes: (buff 32)})
  (max-fee uint)
  (metadata (string-utf8 500)))
  (let
    (
      (existing (map-get? payments {payment-id: payment-id}))
      (mconf (map-get? merchants {merchant: merchant}))
    )
    ;; Must be unique
    (asserts! (is-none existing) ERR-INVALID-STATE)
    ;; Merchant must be active
    (asserts! (and (is-some mconf) (get active (unwrap-panic mconf))) ERR-UNAUTHORIZED)
    (map-set payments {payment-id: payment-id}
      {
        merchant: merchant,
        customer: tx-sender,
        amount: amount,
        status: "pending",
        btc-recipient: btc-recipient,
        max-fee: max-fee,

        sbtc-request-id: none,
        created-at: burn-block-height,
        confirmed-at: none,

        bitcoin-txid: none,
        output-index: none,
        fee-paid: none,

        metadata: metadata
      })
    (print {
      event: "payment-intent-created",
      id: payment-id,
      merchant: merchant,
      customer: tx-sender,
      amount: amount
    })
    (ok payment-id))
)

;; Request sBTC withdrawal via the Registry for an existing intent.
;; The caller must be the customer in the intent.
(define-public (request-withdrawal (payment-id (string-ascii 64)))
  (let
    (
      (p (map-get? payments {payment-id: payment-id}))
    )
    (asserts! (is-some p) ERR-PAYMENT-NOT-FOUND)
    (let
      (
        (payment (unwrap-panic p))
      )
      ;; Only the customer can trigger the withdrawal
      (asserts! (is-eq tx-sender (get customer payment)) ERR-UNAUTHORIZED)
      ;; Only from "pending"
      (asserts! (is-eq (get status payment) "pending") ERR-INVALID-STATE)

      ;; Call into sBTC Registry (contract must be added to protocol allowlist externally)
      (match
        (contract-call? SBTC-REGISTRY
          create-withdrawal-request
          (get amount payment)
          (get max-fee payment)
          (get customer payment)
          (get btc-recipient payment)
          burn-block-height)
        new-id
        (begin
          ;; Update local state
          (map-set payments {payment-id: payment-id}
            (merge payment {
              status: "processing",
              sbtc-request-id: (some new-id)
            }))
          (print {
            event: "withdrawal-requested",
            id: payment-id,
            request-id: new-id
          })
          (ok new-id))
        failure
        (err failure))))
)

;; Mark a request as accepted (owner-gated helper to mirror Registry events on-chain).
;; In production, this should be called by an authorized relay after observing Registry events.
(define-public (mark-withdrawal-accepted
  (payment-id (string-ascii 64))
  (bitcoin-txid (buff 32))
  (output-index uint)
  (signer-bitmap uint)
  (fee uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (let ((p (map-get? payments {payment-id: payment-id})))
      (asserts! (is-some p) ERR-PAYMENT-NOT-FOUND)
      (let ((payment (unwrap-panic p)))
        (asserts! (is-eq (get status payment) "processing") ERR-INVALID-STATE)
        ;; Optionally, you could verify signer-bitmap or store it for audit
        (map-set payments {payment-id: payment-id}
          (merge payment {
            status: "confirmed",
            confirmed-at: (some burn-block-height),
            bitcoin-txid: (some bitcoin-txid),
            output-index: (some output-index),
            fee-paid: (some fee)
          }))
        (print {
          event: "withdrawal-accepted",
          id: payment-id,
          bitcoin-txid: bitcoin-txid,
          output-index: output-index,
          signer-bitmap: signer-bitmap,
          fee: fee
        })
        (ok true))))
)

;; Mark a request as rejected (owner-gated).
(define-public (mark-withdrawal-rejected
  (payment-id (string-ascii 64))
  (signer-bitmap uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (let ((p (map-get? payments {payment-id: payment-id})))
      (asserts! (is-some p) ERR-PAYMENT-NOT-FOUND)
      (let ((payment (unwrap-panic p)))
        (asserts! (is-eq (get status payment) "processing") ERR-INVALID-STATE)
        (map-set payments {payment-id: payment-id}
          (merge payment {status: "failed"}))
        (print {
          event: "withdrawal-rejected",
          id: payment-id,
          signer-bitmap: signer-bitmap
        })
        (ok true))))
)

;; Batch helper to request multiple withdrawals in a single tx (gas-limited).
(define-public (request-batch-withdrawals
  (ids (list 50 (string-ascii 64))))
  (let
    ((results
      (map request-withdrawal-forced ids)))
    (print {
      event: "batch-withdrawals-requested",
      count: (len ids)
    })
    (ok results))
)

;; Private adapter that does the same as request-withdrawal but does not enforce tx-sender = customer.
;; It is used for batching when the customer themselves calls the batch function and we iterate internally.
(define-private (request-withdrawal-forced (pid (string-ascii 64)))
  (let ((p (map-get? payments {payment-id: pid})))
    (if (is-some p)
        (let ((payment (unwrap-panic p)))
          (if (is-eq (get status payment) "pending")
              (contract-call? SBTC-REGISTRY
                create-withdrawal-request
                (get amount payment)
                (get max-fee payment)
                (get customer payment)
                (get btc-recipient payment)
                burn-block-height)
              (err u1)))
        (err u2)))
)