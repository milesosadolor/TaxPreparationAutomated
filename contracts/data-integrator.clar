;; Data Integrator Smart Contract
;; Integrates tax-relevant data from various financial sources

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u4001))
(define-constant ERR-INVALID-TAXPAYER (err u4002))
(define-constant ERR-INVALID-SOURCE (err u4003))
(define-constant ERR-DATA-NOT-FOUND (err u4004))
(define-constant ERR-INVALID-YEAR (err u4005))
(define-constant ERR-DUPLICATE-DATA (err u4006))
(define-constant ERR-CALCULATION-ERROR (err u4007))
(define-constant ERR-INVALID-DOCUMENT (err u4008))

;; Data Source Types
(define-constant SOURCE-W2 "w2")
(define-constant SOURCE-1099 "1099")
(define-constant SOURCE-BANK "bank")
(define-constant SOURCE-INVESTMENT "investment")
(define-constant SOURCE-BUSINESS "business")

;; Filing Status
(define-constant STATUS-SINGLE "single")
(define-constant STATUS-MARRIED-JOINT "married-joint")
(define-constant STATUS-MARRIED-SEPARATE "married-separate")
(define-constant STATUS-HEAD-OF-HOUSEHOLD "head-of-household")

;; Data Variables
(define-data-var contract-admin principal CONTRACT-OWNER)
(define-data-var taxpayer-counter uint u0)
(define-data-var document-counter uint u0)
(define-data-var total-returns uint u0)

;; Data Maps
(define-map taxpayers
  { taxpayer-id: principal }
  {
    ssn-hash: (string-ascii 64),
    full-name: (string-ascii 100),
    filing-status: (string-ascii 20),
    address: (string-ascii 200),
    phone: (string-ascii 15),
    email: (string-ascii 100),
    registration-date: uint,
    is-active: bool
  }
)

(define-map data-sources
  { source-id: uint }
  {
    source-type: (string-ascii 20),
    source-name: (string-ascii 50),
    api-endpoint: (string-ascii 200),
    is-verified: bool,
    integration-date: uint,
    is-active: bool
  }
)

(define-map financial-documents
  { document-id: uint }
  {
    taxpayer-id: principal,
    source-id: uint,
    document-type: (string-ascii 20),
    tax-year: uint,
    employer-ein: (optional (string-ascii 20)),
    gross-income: uint,
    federal-withholding: uint,
    state-withholding: uint,
    document-hash: (string-ascii 64),
    upload-date: uint,
    is-verified: bool
  }
)

(define-map deduction-records
  { record-id: uint }
  {
    taxpayer-id: principal,
    tax-year: uint,
    deduction-type: (string-ascii 30),
    amount: uint,
    description: (string-ascii 200),
    supporting-docs: (string-ascii 64),
    date-incurred: uint,
    is-business: bool
  }
)

(define-map tax-calculations
  { calculation-id: uint }
  {
    taxpayer-id: principal,
    tax-year: uint,
    gross-income: uint,
    adjusted-gross-income: uint,
    taxable-income: uint,
    federal-tax-owed: uint,
    state-tax-owed: uint,
    total-withholdings: uint,
    refund-amount: uint,
    calculation-date: uint,
    is-final: bool
  }
)

(define-map audit-trail
  { entry-id: uint }
  {
    taxpayer-id: principal,
    action: (string-ascii 50),
    timestamp: uint,
    data-hash: (string-ascii 64),
    ip-address: (string-ascii 45),
    description: (string-ascii 200)
  }
)

(define-map tax-returns
  { return-id: uint }
  {
    taxpayer-id: principal,
    tax-year: uint,
    filing-status: (string-ascii 20),
    gross-income: uint,
    total-tax: uint,
    total-payments: uint,
    refund-due: uint,
    filed-date: uint,
    status: (string-ascii 20),
    return-hash: (string-ascii 64)
  }
)

;; Public Functions

;; Register taxpayer
(define-public (register-taxpayer
    (taxpayer-id principal)
    (ssn-hash (string-ascii 64))
    (full-name (string-ascii 100))
    (filing-status (string-ascii 20))
    (address (string-ascii 200))
    (phone (string-ascii 15))
    (email (string-ascii 100))
  )
  (begin
    (map-set taxpayers
      { taxpayer-id: taxpayer-id }
      {
        ssn-hash: ssn-hash,
        full-name: full-name,
        filing-status: filing-status,
        address: address,
        phone: phone,
        email: email,
        registration-date: stacks-block-height,
        is-active: true
      }
    )
    (var-set taxpayer-counter (+ (var-get taxpayer-counter) u1))
    (ok taxpayer-id)
  )
)

;; Add data source
(define-public (add-data-source
    (source-id uint)
    (source-type (string-ascii 20))
    (source-name (string-ascii 50))
    (api-endpoint (string-ascii 200))
  )
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (asserts! (> source-id u0) ERR-INVALID-SOURCE)
    (map-set data-sources
      { source-id: source-id }
      {
        source-type: source-type,
        source-name: source-name,
        api-endpoint: api-endpoint,
        is-verified: true,
        integration-date: stacks-block-height,
        is-active: true
      }
    )
    (ok source-id)
  )
)

;; Upload financial document
(define-public (upload-document
    (taxpayer-id principal)
    (source-id uint)
    (document-type (string-ascii 20))
    (tax-year uint)
    (employer-ein (optional (string-ascii 20)))
    (gross-income uint)
    (federal-withholding uint)
    (state-withholding uint)
    (document-hash (string-ascii 64))
  )
  (let
    (
      (document-id (+ (var-get document-counter) u1))
    )
    (asserts! (is-some (map-get? taxpayers { taxpayer-id: taxpayer-id })) ERR-INVALID-TAXPAYER)
    (asserts! (is-some (map-get? data-sources { source-id: source-id })) ERR-INVALID-SOURCE)
    (asserts! (>= tax-year u2020) ERR-INVALID-YEAR)
    
    (map-set financial-documents
      { document-id: document-id }
      {
        taxpayer-id: taxpayer-id,
        source-id: source-id,
        document-type: document-type,
        tax-year: tax-year,
        employer-ein: employer-ein,
        gross-income: gross-income,
        federal-withholding: federal-withholding,
        state-withholding: state-withholding,
        document-hash: document-hash,
        upload-date: stacks-block-height,
        is-verified: false
      }
    )
    
    ;; Add audit trail entry
    (map-set audit-trail
      { entry-id: (+ document-id u1000) }
      {
        taxpayer-id: taxpayer-id,
        action: "DOCUMENT_UPLOADED",
        timestamp: stacks-block-height,
        data-hash: document-hash,
        ip-address: "0.0.0.0",
        description: "Financial document uploaded for tax preparation"
      }
    )
    
    (var-set document-counter document-id)
    (ok document-id)
  )
)

;; Record deduction
(define-public (record-deduction
    (taxpayer-id principal)
    (tax-year uint)
    (deduction-type (string-ascii 30))
    (amount uint)
    (description (string-ascii 200))
    (supporting-docs (string-ascii 64))
    (date-incurred uint)
    (is-business bool)
  )
  (let
    (
      (record-id (+ (var-get document-counter) u5000))
    )
    (asserts! (is-some (map-get? taxpayers { taxpayer-id: taxpayer-id })) ERR-INVALID-TAXPAYER)
    (asserts! (>= tax-year u2020) ERR-INVALID-YEAR)
    (asserts! (> amount u0) ERR-CALCULATION-ERROR)
    
    (map-set deduction-records
      { record-id: record-id }
      {
        taxpayer-id: taxpayer-id,
        tax-year: tax-year,
        deduction-type: deduction-type,
        amount: amount,
        description: description,
        supporting-docs: supporting-docs,
        date-incurred: date-incurred,
        is-business: is-business
      }
    )
    
    (ok record-id)
  )
)

;; Calculate taxes
(define-public (calculate-taxes
    (taxpayer-id principal)
    (tax-year uint)
  )
  (let
    (
      (calculation-id (+ (var-get document-counter) u10000))
      (taxpayer-data (unwrap! (map-get? taxpayers { taxpayer-id: taxpayer-id }) ERR-INVALID-TAXPAYER))
      ;; Simplified calculation - in reality would aggregate all documents
      (gross-income u50000)  ;; Would sum from all W2s/1099s
      (standard-deduction u12550)  ;; 2021 standard deduction for single
      (taxable-income (if (> gross-income standard-deduction) 
                         (- gross-income standard-deduction) 
                         u0))
      (federal-tax (/ (* taxable-income u22) u100))  ;; Simplified 22% rate
      (total-withholdings u8000)  ;; Would sum from all documents
      (refund-amount (if (> total-withholdings federal-tax) 
                        (- total-withholdings federal-tax) 
                        u0))
    )
    (asserts! (>= tax-year u2020) ERR-INVALID-YEAR)
    
    (map-set tax-calculations
      { calculation-id: calculation-id }
      {
        taxpayer-id: taxpayer-id,
        tax-year: tax-year,
        gross-income: gross-income,
        adjusted-gross-income: gross-income,
        taxable-income: taxable-income,
        federal-tax-owed: federal-tax,
        state-tax-owed: u0,
        total-withholdings: total-withholdings,
        refund-amount: refund-amount,
        calculation-date: stacks-block-height,
        is-final: false
      }
    )
    
    ;; Add audit trail
    (map-set audit-trail
      { entry-id: (+ calculation-id u2000) }
      {
        taxpayer-id: taxpayer-id,
        action: "TAX_CALCULATED",
        timestamp: stacks-block-height,
        data-hash: "calc-hash",
        ip-address: "0.0.0.0",
        description: "Tax calculation completed"
      }
    )
    
    (ok calculation-id)
  )
)

;; File tax return
(define-public (file-tax-return
    (taxpayer-id principal)
    (tax-year uint)
    (calculation-id uint)
  )
  (let
    (
      (return-id (+ (var-get total-returns) u1))
      (taxpayer-data (unwrap! (map-get? taxpayers { taxpayer-id: taxpayer-id }) ERR-INVALID-TAXPAYER))
      (calculation (unwrap! (map-get? tax-calculations { calculation-id: calculation-id }) ERR-DATA-NOT-FOUND))
    )
    (asserts! (is-eq taxpayer-id (get taxpayer-id calculation)) ERR-UNAUTHORIZED)
    (asserts! (is-eq tax-year (get tax-year calculation)) ERR-INVALID-YEAR)
    
    (map-set tax-returns
      { return-id: return-id }
      {
        taxpayer-id: taxpayer-id,
        tax-year: tax-year,
        filing-status: (get filing-status taxpayer-data),
        gross-income: (get gross-income calculation),
        total-tax: (get federal-tax-owed calculation),
        total-payments: (get total-withholdings calculation),
        refund-due: (get refund-amount calculation),
        filed-date: stacks-block-height,
        status: "filed",
        return-hash: "return-hash-placeholder"
      }
    )
    
    ;; Mark calculation as final
    (map-set tax-calculations
      { calculation-id: calculation-id }
      (merge calculation { is-final: true })
    )
    
    ;; Add audit trail
    (map-set audit-trail
      { entry-id: (+ return-id u3000) }
      {
        taxpayer-id: taxpayer-id,
        action: "RETURN_FILED",
        timestamp: stacks-block-height,
        data-hash: "return-hash-placeholder",
        ip-address: "0.0.0.0",
        description: "Tax return filed successfully"
      }
    )
    
    (var-set total-returns return-id)
    (ok return-id)
  )
)

;; Verify document
(define-public (verify-document (document-id uint))
  (let
    (
      (document (unwrap! (map-get? financial-documents { document-id: document-id }) ERR-INVALID-DOCUMENT))
    )
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    
    (map-set financial-documents
      { document-id: document-id }
      (merge document { is-verified: true })
    )
    
    (ok true)
  )
)

;; Set contract admin
(define-public (set-contract-admin (new-admin principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (var-set contract-admin new-admin)
    (ok true)
  )
)

;; Read-only functions

;; Get taxpayer information
(define-read-only (get-taxpayer (taxpayer-id principal))
  (map-get? taxpayers { taxpayer-id: taxpayer-id })
)

;; Get financial document
(define-read-only (get-document (document-id uint))
  (map-get? financial-documents { document-id: document-id })
)

;; Get tax calculation
(define-read-only (get-calculation (calculation-id uint))
  (map-get? tax-calculations { calculation-id: calculation-id })
)

;; Get tax return
(define-read-only (get-tax-return (return-id uint))
  (map-get? tax-returns { return-id: return-id })
)

;; Get deduction record
(define-read-only (get-deduction (record-id uint))
  (map-get? deduction-records { record-id: record-id })
)

;; Get audit trail entry
(define-read-only (get-audit-entry (entry-id uint))
  (map-get? audit-trail { entry-id: entry-id })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    taxpayer-counter: (var-get taxpayer-counter),
    document-counter: (var-get document-counter),
    total-returns: (var-get total-returns),
    contract-admin: (var-get contract-admin)
  }
)

;; Get contract admin
(define-read-only (get-contract-admin)
  (var-get contract-admin)
)

;; title: data-integrator
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

