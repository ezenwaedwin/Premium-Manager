;; DECENTRALIZED INSURANCE PROTOCOL - RESTRUCTURED
;; A comprehensive blockchain-based insurance system with enhanced
;; readability and maintainability while preserving all functionality.

;; PROTOCOL OWNERSHIP & GOVERNANCE
(define-constant contract-administrator tx-sender)

;; ERROR CODES - AUTHORIZATION & ACCESS CONTROL
(define-constant ERR-UNAUTHORIZED-OPERATION (err u100))
(define-constant ERR-POLICY-DOES-NOT-EXIST (err u101))
(define-constant ERR-POLICY-HAS-EXPIRED (err u102))
(define-constant ERR-POLICY-ALREADY-TERMINATED (err u103))
(define-constant ERR-PREMIUM-PAYMENT-TOO-LOW (err u104))
(define-constant ERR-CLAIM-DOES-NOT-EXIST (err u105))
(define-constant ERR-CLAIM-ALREADY-FINALIZED (err u106))
(define-constant ERR-COVERAGE-AMOUNT-INVALID (err u107))
(define-constant ERR-PREMIUM-AMOUNT-INVALID (err u108))
(define-constant ERR-POLICY-ID-CONFLICT (err u109))
(define-constant ERR-INSUFFICIENT-PROTOCOL-BALANCE (err u110))
(define-constant ERR-CLAIM-AMOUNT-INVALID (err u111))
(define-constant ERR-POLICY-NOT-ACTIVE (err u112))

;; POLICY LIFECYCLE STATUS CODES
(define-constant STATUS-POLICY-ACTIVE u1)
(define-constant STATUS-POLICY-EXPIRED u2)
(define-constant STATUS-POLICY-CANCELLED u3)

;; CLAIM PROCESSING STATUS CODES
(define-constant STATUS-CLAIM-PENDING u1)
(define-constant STATUS-CLAIM-APPROVED u2)
(define-constant STATUS-CLAIM-REJECTED u3)
(define-constant STATUS-CLAIM-PAID-OUT u4)

;; PROTOCOL STATE VARIABLES
(define-data-var next-available-policy-id uint u1)
(define-data-var next-available-claim-id uint u1)
(define-data-var protocol-treasury-balance uint u0)
(define-data-var cumulative-policies-issued uint u0)
(define-data-var cumulative-claims-filed uint u0)

;; DATA STRUCTURES - POLICY REGISTRY
(define-map policy-registry
  { policy-id: uint }
  {
    policyholder-principal: principal,
    maximum-coverage-limit: uint,
    periodic-premium-required: uint,
    policy-activation-block: uint,
    policy-expiration-block: uint,
    policy-lifecycle-status: uint,
    cumulative-premiums-collected: uint,
    policy-origination-block: uint
  }
)

;; DATA STRUCTURES - CLAIMS REGISTRY
(define-map claim-registry
  { claim-id: uint }
  {
    originating-policy-id: uint,
    claimant-principal: principal,
    claim-payout-requested: uint,
    claim-description-details: (string-ascii 500),
    claim-processing-status: uint,
    claim-filing-block: uint,
    claim-resolution-block: (optional uint),
    claim-adjudicator-principal: (optional principal)
  }
)

;; DATA STRUCTURES - PAYMENT TRACKING
(define-map premium-payment-ledger
  { policy-id: uint, payment-transaction-number: uint }
  {
    premium-amount-paid: uint,
    payment-block-recorded: uint,
    payer-principal-address: principal,
    payment-timestamp-block: uint
  }
)

(define-map policy-payment-counter
  { policy-id: uint }
  { number-of-payments-made: uint }
)

;; DATA STRUCTURES - POLICYHOLDER INDEX
(define-map policyholder-index
  { holder-principal: principal }
  { associated-policy-ids: (list 100 uint) }
)

;; UTILITY FUNCTIONS - BLOCKCHAIN QUERIES
(define-read-only (fetch-current-blockchain-height)
  stacks-block-height
)

;; VALIDATION FUNCTIONS - AUTHORIZATION
(define-private (is-protocol-administrator (caller-principal principal))
  (is-eq caller-principal contract-administrator)
)

;; VALIDATION FUNCTIONS - POLICY VERIFICATION
(define-private (validate-policy-active-and-exists (policy-id uint))
  (match (map-get? policy-registry { policy-id: policy-id })
    policy-data-record 
      (if (and 
            (is-eq (get policy-lifecycle-status policy-data-record) STATUS-POLICY-ACTIVE)
            (< stacks-block-height (get policy-expiration-block policy-data-record)))
        (ok policy-data-record)
        (if (>= stacks-block-height (get policy-expiration-block policy-data-record))
          ERR-POLICY-HAS-EXPIRED
          ERR-POLICY-NOT-ACTIVE))
    ERR-POLICY-DOES-NOT-EXIST
  )
)

;; VALIDATION FUNCTIONS - CLAIM VERIFICATION
(define-private (validate-claim-ownership-and-existence (claim-id uint) (caller-principal principal))
  (match (map-get? claim-registry { claim-id: claim-id })
    claim-data-record
      (if (is-eq (get claimant-principal claim-data-record) caller-principal)
        (ok claim-data-record)
        ERR-UNAUTHORIZED-OPERATION)
    ERR-CLAIM-DOES-NOT-EXIST
  )
)

;; PUBLIC FUNCTIONS - POLICY CREATION
(define-public (create-new-insurance-policy 
  (coverage-limit-amount uint) 
  (premium-payment-amount uint) 
  (duration-in-blocks uint))
  (let (
    (assigned-policy-id (var-get next-available-policy-id))
    (policy-start-block-height stacks-block-height)
    (policy-end-block-height (+ stacks-block-height duration-in-blocks))
    (requesting-policyholder tx-sender)
  )
    ;; Validate all input parameters
    (asserts! (> coverage-limit-amount u0) ERR-COVERAGE-AMOUNT-INVALID)
    (asserts! (> premium-payment-amount u0) ERR-PREMIUM-AMOUNT-INVALID)
    (asserts! (> duration-in-blocks u0) ERR-COVERAGE-AMOUNT-INVALID)
    
    ;; Verify policy ID is available
    (asserts! (is-none (map-get? policy-registry { policy-id: assigned-policy-id })) 
              ERR-POLICY-ID-CONFLICT)
    
    ;; Register new policy in registry
    (map-set policy-registry
      { policy-id: assigned-policy-id }
      {
        policyholder-principal: requesting-policyholder,
        maximum-coverage-limit: coverage-limit-amount,
        periodic-premium-required: premium-payment-amount,
        policy-activation-block: policy-start-block-height,
        policy-expiration-block: policy-end-block-height,
        policy-lifecycle-status: STATUS-POLICY-ACTIVE,
        cumulative-premiums-collected: u0,
        policy-origination-block: stacks-block-height
      }
    )
    
    ;; Initialize payment tracking for policy
    (map-set policy-payment-counter
      { policy-id: assigned-policy-id }
      { number-of-payments-made: u0 }
    )
    
    ;; Update protocol state counters
    (var-set next-available-policy-id (+ assigned-policy-id u1))
    (var-set cumulative-policies-issued (+ (var-get cumulative-policies-issued) u1))
    
    (ok {
      policy-id: assigned-policy-id,
      coverage-amount: coverage-limit-amount,
      premium-amount: premium-payment-amount,
      expiration-block: policy-end-block-height
    })
  )
)

;; PUBLIC FUNCTIONS - PREMIUM PAYMENT PROCESSING
(define-public (process-premium-payment (target-policy-id uint) (payment-amount-stx uint))
  (let (
    ;; Sanitize and validate inputs
    (validated-policy-id (if (> target-policy-id u0) target-policy-id u0))
    (validated-payment-stx (if (> payment-amount-stx u0) payment-amount-stx u0))
    (policy-validation-outcome (validate-policy-active-and-exists validated-policy-id))
    (current-payment-record (default-to { number-of-payments-made: u0 } 
      (map-get? policy-payment-counter { policy-id: validated-policy-id })))
    (incremented-payment-number (+ (get number-of-payments-made current-payment-record) u1))
  )
    ;; Additional input validation
    (asserts! (> target-policy-id u0) ERR-POLICY-DOES-NOT-EXIST)
    (asserts! (> payment-amount-stx u0) ERR-PREMIUM-AMOUNT-INVALID)
    
    (match policy-validation-outcome
      validated-policy-data (begin
        ;; Verify payment meets minimum premium requirement
        (asserts! (>= validated-payment-stx (get periodic-premium-required validated-policy-data)) 
                  ERR-PREMIUM-PAYMENT-TOO-LOW)
        
        ;; Transfer STX from policyholder to protocol contract
        (try! (stx-transfer? validated-payment-stx tx-sender (as-contract tx-sender)))
        
        ;; Record payment transaction in ledger
        (map-set premium-payment-ledger
          { policy-id: validated-policy-id, payment-transaction-number: incremented-payment-number }
          {
            premium-amount-paid: validated-payment-stx,
            payment-block-recorded: stacks-block-height,
            payer-principal-address: tx-sender,
            payment-timestamp-block: stacks-block-height
          }
        )
        
        ;; Update payment counter for policy
        (map-set policy-payment-counter
          { policy-id: validated-policy-id }
          { number-of-payments-made: incremented-payment-number }
        )
        
        ;; Update cumulative premiums collected on policy
        (map-set policy-registry
          { policy-id: validated-policy-id }
          (merge validated-policy-data { 
            cumulative-premiums-collected: (+ (get cumulative-premiums-collected validated-policy-data) validated-payment-stx) 
          })
        )
        
        ;; Update protocol treasury balance
        (var-set protocol-treasury-balance (+ (var-get protocol-treasury-balance) validated-payment-stx))
        
        (ok {
          payment-id: incremented-payment-number,
          amount-paid: validated-payment-stx,
          new-total-paid: (+ (get cumulative-premiums-collected validated-policy-data) validated-payment-stx)
        })
      )
      validation-error-result (err validation-error-result)
    )
  )
)

;; PUBLIC FUNCTIONS - POLICY CANCELLATION
(define-public (cancel-existing-policy (target-policy-id uint))
  (let (
    ;; Sanitize input
    (validated-policy-id (if (> target-policy-id u0) target-policy-id u0))
    (policy-lookup-result (map-get? policy-registry { policy-id: validated-policy-id }))
  )
    ;; Validate policy ID
    (asserts! (> target-policy-id u0) ERR-POLICY-DOES-NOT-EXIST)
    
    (match policy-lookup-result
      policy-data-record (begin
        ;; Verify caller owns the policy
        (asserts! (is-eq tx-sender (get policyholder-principal policy-data-record)) 
                  ERR-UNAUTHORIZED-OPERATION)
        ;; Verify policy is not already cancelled
        (asserts! (not (is-eq (get policy-lifecycle-status policy-data-record) STATUS-POLICY-CANCELLED)) 
                  ERR-POLICY-ALREADY-TERMINATED)
        
        ;; Update policy status to cancelled
        (map-set policy-registry
          { policy-id: validated-policy-id }
          (merge policy-data-record { policy-lifecycle-status: STATUS-POLICY-CANCELLED })
        )
        
        (ok { 
          policy-id: validated-policy-id,
          status: "policy-successfully-cancelled",
          cancellation-block: stacks-block-height
        })
      )
      ERR-POLICY-DOES-NOT-EXIST
    )
  )
)

;; PUBLIC FUNCTIONS - CLAIM SUBMISSION
(define-public (submit-insurance-claim 
  (target-policy-id uint) 
  (requested-payout-amount uint) 
  (claim-description-text (string-ascii 500)))
  (let (
    ;; Sanitize and validate inputs
    (validated-policy-id (if (> target-policy-id u0) target-policy-id u0))
    (validated-payout-amount (if (> requested-payout-amount u0) requested-payout-amount u0))
    (validated-description-text (if (> (len claim-description-text) u0) claim-description-text ""))
    (policy-validation-outcome (validate-policy-active-and-exists validated-policy-id))
    (assigned-claim-id (var-get next-available-claim-id))
  )
    ;; Additional input validation
    (asserts! (> target-policy-id u0) ERR-POLICY-DOES-NOT-EXIST)
    (asserts! (> requested-payout-amount u0) ERR-CLAIM-AMOUNT-INVALID)
    (asserts! (> (len claim-description-text) u0) ERR-CLAIM-AMOUNT-INVALID)
    
    (match policy-validation-outcome
      validated-policy-data (begin
        ;; Verify claimant is the policyholder
        (asserts! (is-eq tx-sender (get policyholder-principal validated-policy-data)) 
                  ERR-UNAUTHORIZED-OPERATION)
        ;; Verify claim amount within coverage limits
        (asserts! (<= validated-payout-amount (get maximum-coverage-limit validated-policy-data)) 
                  ERR-CLAIM-AMOUNT-INVALID)
        
        ;; Register new claim in registry
        (map-set claim-registry
          { claim-id: assigned-claim-id }
          {
            originating-policy-id: validated-policy-id,
            claimant-principal: tx-sender,
            claim-payout-requested: validated-payout-amount,
            claim-description-details: validated-description-text,
            claim-processing-status: STATUS-CLAIM-PENDING,
            claim-filing-block: stacks-block-height,
            claim-resolution-block: none,
            claim-adjudicator-principal: none
          }
        )
        
        ;; Update protocol state counters
        (var-set next-available-claim-id (+ assigned-claim-id u1))
        (var-set cumulative-claims-filed (+ (var-get cumulative-claims-filed) u1))
        
        (ok {
          claim-id: assigned-claim-id,
          policy-id: validated-policy-id,
          requested-amount: validated-payout-amount,
          submission-block: stacks-block-height
        })
      )
      validation-error-result (err validation-error-result)
    )
  )
)

;; PUBLIC FUNCTIONS - CLAIM ADJUDICATION
(define-public (adjudicate-claim (target-claim-id uint) (approve-claim bool))
  (let (
    ;; Sanitize input
    (validated-claim-id (if (> target-claim-id u0) target-claim-id u0))
    (claim-lookup-result (map-get? claim-registry { claim-id: validated-claim-id }))
  )
    ;; Validate claim ID
    (asserts! (> target-claim-id u0) ERR-CLAIM-DOES-NOT-EXIST)
    ;; Verify administrator authorization
    (asserts! (is-protocol-administrator tx-sender) ERR-UNAUTHORIZED-OPERATION)
    
    (match claim-lookup-result
      claim-data-record (begin
        ;; Verify claim is pending adjudication
        (asserts! (is-eq (get claim-processing-status claim-data-record) STATUS-CLAIM-PENDING) 
                  ERR-CLAIM-ALREADY-FINALIZED)
        
        (if approve-claim
          ;; APPROVAL WORKFLOW
          (begin
            ;; Verify sufficient treasury balance for payout
            (asserts! (>= (var-get protocol-treasury-balance) (get claim-payout-requested claim-data-record)) 
                      ERR-INSUFFICIENT-PROTOCOL-BALANCE)
            
            ;; Execute payout transfer to claimant
            (try! (as-contract (stx-transfer? 
              (get claim-payout-requested claim-data-record) 
              tx-sender 
              (get claimant-principal claim-data-record))))
            
            ;; Deduct payout from treasury balance
            (var-set protocol-treasury-balance 
              (- (var-get protocol-treasury-balance) (get claim-payout-requested claim-data-record)))
            
            ;; Update claim status to paid
            (map-set claim-registry
              { claim-id: validated-claim-id }
              (merge claim-data-record {
                claim-processing-status: STATUS-CLAIM-PAID-OUT,
                claim-resolution-block: (some stacks-block-height),
                claim-adjudicator-principal: (some tx-sender)
              })
            )
            
            (ok {
              claim-id: validated-claim-id,
              status: "claim-approved-and-paid",
              payout-amount: (get claim-payout-requested claim-data-record),
              processing-block: stacks-block-height
            })
          )
          ;; REJECTION WORKFLOW
          (begin
            (map-set claim-registry
              { claim-id: validated-claim-id }
              (merge claim-data-record {
                claim-processing-status: STATUS-CLAIM-REJECTED,
                claim-resolution-block: (some stacks-block-height),
                claim-adjudicator-principal: (some tx-sender)
              })
            )
            
            (ok {
              claim-id: validated-claim-id,
              status: "claim-rejected",
              payout-amount: u0,
              processing-block: stacks-block-height
            })
          )
        )
      )
      ERR-CLAIM-DOES-NOT-EXIST
    )
  )
)

;; PUBLIC FUNCTIONS - EMERGENCY TREASURY MANAGEMENT
(define-public (withdraw-from-treasury (withdrawal-amount-stx uint))
  (begin
    ;; Verify administrator authorization
    (asserts! (is-protocol-administrator tx-sender) ERR-UNAUTHORIZED-OPERATION)
    ;; Verify sufficient treasury balance
    (asserts! (<= withdrawal-amount-stx (var-get protocol-treasury-balance)) 
              ERR-INSUFFICIENT-PROTOCOL-BALANCE)
    
    ;; Execute withdrawal transfer to administrator
    (try! (as-contract (stx-transfer? withdrawal-amount-stx tx-sender contract-administrator)))
    
    ;; Deduct withdrawal from treasury balance
    (var-set protocol-treasury-balance (- (var-get protocol-treasury-balance) withdrawal-amount-stx))
    
    (ok {
      withdrawn-amount: withdrawal-amount-stx,
      remaining-balance: (var-get protocol-treasury-balance),
      withdrawal-block: stacks-block-height
    })
  )
)

;; READ-ONLY FUNCTIONS - POLICY QUERIES
(define-read-only (fetch-policy-complete-details (policy-id uint))
  (map-get? policy-registry { policy-id: policy-id })
)

(define-read-only (fetch-policyholder-address (policy-id uint))
  (match (map-get? policy-registry { policy-id: policy-id })
    policy-data-record (some (get policyholder-principal policy-data-record))
    none
  )
)

(define-read-only (check-if-policy-is-active (policy-id uint))
  (match (map-get? policy-registry { policy-id: policy-id })
    policy-data-record (and 
      (is-eq (get policy-lifecycle-status policy-data-record) STATUS-POLICY-ACTIVE)
      (< stacks-block-height (get policy-expiration-block policy-data-record)))
    false
  )
)

(define-read-only (fetch-policy-summary (policy-id uint))
  (match (map-get? policy-registry { policy-id: policy-id })
    policy-data-record (some {
      policy-id: policy-id,
      holder: (get policyholder-principal policy-data-record),
      coverage: (get maximum-coverage-limit policy-data-record),
      premium: (get periodic-premium-required policy-data-record),
      total-paid: (get cumulative-premiums-collected policy-data-record),
      status: (get policy-lifecycle-status policy-data-record),
      active: (and 
        (is-eq (get policy-lifecycle-status policy-data-record) STATUS-POLICY-ACTIVE)
        (< stacks-block-height (get policy-expiration-block policy-data-record))),
      blocks-remaining: (if (> (get policy-expiration-block policy-data-record) stacks-block-height)
        (- (get policy-expiration-block policy-data-record) stacks-block-height)
        u0)
    })
    none
  )
)

;; READ-ONLY FUNCTIONS - CLAIM QUERIES
(define-read-only (fetch-claim-complete-details (claim-id uint))
  (map-get? claim-registry { claim-id: claim-id })
)

;; READ-ONLY FUNCTIONS - PAYMENT QUERIES
(define-read-only (fetch-premium-payment-record (policy-id uint) (payment-number uint))
  (map-get? premium-payment-ledger { 
    policy-id: policy-id, 
    payment-transaction-number: payment-number 
  })
)

(define-read-only (fetch-policy-payment-statistics (policy-id uint))
  (default-to { number-of-payments-made: u0 } 
    (map-get? policy-payment-counter { policy-id: policy-id }))
)

;; READ-ONLY FUNCTIONS - PROTOCOL STATUS QUERIES
(define-read-only (fetch-protocol-financial-overview)
  {
    total-balance: (var-get protocol-treasury-balance),
    total-policies: (var-get cumulative-policies-issued),
    total-claims: (var-get cumulative-claims-filed),
    next-policy-id: (var-get next-available-policy-id),
    next-claim-id: (var-get next-available-claim-id)
  }
)