;; Decentralized Payroll System Smart Contract
;; Automatic salary distribution with tax compliance

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_EMPLOYEE_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_FUNDS (err u102))
(define-constant ERR_ALREADY_PAID (err u103))
(define-constant ERR_INVALID_AMOUNT (err u104))
(define-constant ERR_INVALID_TAX_RATE (err u105))
(define-constant ERR_PAYROLL_LOCKED (err u106))

;; Tax brackets (in basis points, 100 = 1%)
(define-constant TAX_BRACKET_LOW u1000)    ;; 10% for income <= 50000 STX
(define-constant TAX_BRACKET_MID u2000)    ;; 20% for income 50001-100000 STX
(define-constant TAX_BRACKET_HIGH u3000)   ;; 30% for income > 100000 STX
(define-constant INCOME_THRESHOLD_LOW u5000000000) ;; 50000 STX in microSTX
(define-constant INCOME_THRESHOLD_HIGH u10000000000) ;; 100000 STX in microSTX

;; Data structures
(define-map employees
  { employee-id: uint }
  {
    wallet-address: principal,
    salary: uint,
    department: (string-ascii 50),
    hire-date: uint,
    is-active: bool,
    last-payment-block: uint
  }
)

(define-map payroll-records
  { employee-id: uint, payment-period: uint }
  {
    gross-salary: uint,
    tax-deducted: uint,
    net-salary: uint,
    payment-date: uint,
    payment-status: (string-ascii 20)
  }
)

(define-map company-settings
  { setting: (string-ascii 50) }
  { value: uint }
)

(define-map tax-authorities
  { authority-id: uint }
  {
    wallet-address: principal,
    tax-rate: uint,
    jurisdiction: (string-ascii 100),
    is-active: bool
  }
)

;; Data variables
(define-data-var next-employee-id uint u1)
(define-data-var next-authority-id uint u1)
(define-data-var payroll-locked bool false)
(define-data-var company-balance uint u0)
(define-data-var current-payment-period uint u1)

;; Helper functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (calculate-tax (salary uint))
  (if (<= salary INCOME_THRESHOLD_LOW)
    (/ (* salary TAX_BRACKET_LOW) u10000)
    (if (<= salary INCOME_THRESHOLD_HIGH)
      (/ (* salary TAX_BRACKET_MID) u10000)
      (/ (* salary TAX_BRACKET_HIGH) u10000)
    )
  )
)

(define-private (get-net-salary (gross-salary uint))
  (let ((tax-amount (calculate-tax gross-salary)))
    (- gross-salary tax-amount)
  )
)

;; Public functions

;; Initialize company settings
(define-public (initialize-company (min-salary uint) (max-salary uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (map-set company-settings { setting: "min-salary" } { value: min-salary })
    (map-set company-settings { setting: "max-salary" } { value: max-salary })
    (ok true)
  )
)

;; Add new employee
(define-public (add-employee 
  (wallet-address principal) 
  (salary uint) 
  (department (string-ascii 50)))
  (let ((employee-id (var-get next-employee-id)))
    (begin
      (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
      (asserts! (> salary u0) ERR_INVALID_AMOUNT)
      (map-set employees
        { employee-id: employee-id }
        {
          wallet-address: wallet-address,
          salary: salary,
          department: department,
          hire-date: block-height,
          is-active: true,
          last-payment-block: u0
        }
      )
      (var-set next-employee-id (+ employee-id u1))
      (ok employee-id)
    )
  )
)

;; Update employee salary
(define-public (update-employee-salary (employee-id uint) (new-salary uint))
  (let ((employee-data (map-get? employees { employee-id: employee-id })))
    (begin
      (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
      (asserts! (is-some employee-data) ERR_EMPLOYEE_NOT_FOUND)
      (asserts! (> new-salary u0) ERR_INVALID_AMOUNT)
      (map-set employees
        { employee-id: employee-id }
        (merge (unwrap-panic employee-data) { salary: new-salary })
      )
      (ok true)
    )
  )
)

;; Deactivate employee
(define-public (deactivate-employee (employee-id uint))
  (let ((employee-data (map-get? employees { employee-id: employee-id })))
    (begin
      (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
      (asserts! (is-some employee-data) ERR_EMPLOYEE_NOT_FOUND)
      (map-set employees
        { employee-id: employee-id }
        (merge (unwrap-panic employee-data) { is-active: false })
      )
      (ok true)
    )
  )
)

;; Fund payroll
(define-public (fund-payroll (amount uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set company-balance (+ (var-get company-balance) amount))
    (ok true)
  )
)

;; Process single employee payroll
(define-public (process-employee-payroll (employee-id uint))
  (let (
    (employee-data (map-get? employees { employee-id: employee-id }))
    (payment-period (var-get current-payment-period))
    (existing-record (map-get? payroll-records 
      { employee-id: employee-id, payment-period: payment-period }))
  )
    (begin
      (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
      (asserts! (not (var-get payroll-locked)) ERR_PAYROLL_LOCKED)
      (asserts! (is-some employee-data) ERR_EMPLOYEE_NOT_FOUND)
      (asserts! (is-none existing-record) ERR_ALREADY_PAID)
      
      (let (
        (employee (unwrap-panic employee-data))
        (gross-salary (get salary employee))
        (tax-amount (calculate-tax gross-salary))
        (net-salary (- gross-salary tax-amount))
        (employee-wallet (get wallet-address employee))
      )
        (begin
          (asserts! (get is-active employee) ERR_EMPLOYEE_NOT_FOUND)
          (asserts! (>= (var-get company-balance) net-salary) ERR_INSUFFICIENT_FUNDS)
          
          ;; Transfer net salary to employee
          (try! (as-contract (stx-transfer? net-salary tx-sender employee-wallet)))
          
          ;; Update company balance
          (var-set company-balance (- (var-get company-balance) net-salary))
          
          ;; Record payment
          (map-set payroll-records
            { employee-id: employee-id, payment-period: payment-period }
            {
              gross-salary: gross-salary,
              tax-deducted: tax-amount,
              net-salary: net-salary,
              payment-date: block-height,
              payment-status: "completed"
            }
          )
          
          ;; Update employee last payment block
          (map-set employees
            { employee-id: employee-id }
            (merge employee { last-payment-block: block-height })
          )
          
          (ok net-salary)
        )
      )
    )
  )
)

;; Batch process payroll for all active employees
(define-public (process-batch-payroll (employee-ids (list 50 uint)))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (not (var-get payroll-locked)) ERR_PAYROLL_LOCKED)
    (ok (map process-single-employee employee-ids))
  )
)

(define-private (process-single-employee (employee-id uint))
  (match (process-employee-payroll employee-id)
    success true
    error false
  )
)

;; Add tax authority
(define-public (add-tax-authority 
  (wallet-address principal) 
  (tax-rate uint) 
  (jurisdiction (string-ascii 100)))
  (let ((authority-id (var-get next-authority-id)))
    (begin
      (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
      (asserts! (<= tax-rate u10000) ERR_INVALID_TAX_RATE) ;; Max 100%
      (map-set tax-authorities
        { authority-id: authority-id }
        {
          wallet-address: wallet-address,
          tax-rate: tax-rate,
          jurisdiction: jurisdiction,
          is-active: true
        }
      )
      (var-set next-authority-id (+ authority-id u1))
      (ok authority-id)
    )
  )
)

;; Distribute taxes to authorities
(define-public (distribute-taxes (authority-id uint) (amount uint))
  (let ((authority-data (map-get? tax-authorities { authority-id: authority-id })))
    (begin
      (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
      (asserts! (is-some authority-data) ERR_EMPLOYEE_NOT_FOUND)
      (asserts! (> amount u0) ERR_INVALID_AMOUNT)
      
      (let ((authority (unwrap-panic authority-data)))
        (begin
          (asserts! (get is-active authority) ERR_EMPLOYEE_NOT_FOUND)
          (try! (as-contract (stx-transfer? amount tx-sender (get wallet-address authority))))
          (ok true)
        )
      )
    )
  )
)

;; Lock/unlock payroll processing
(define-public (toggle-payroll-lock)
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (var-set payroll-locked (not (var-get payroll-locked)))
    (ok (var-get payroll-locked))
  )
)

;; Advance payment period
(define-public (advance-payment-period)
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (var-set current-payment-period (+ (var-get current-payment-period) u1))
    (ok (var-get current-payment-period))
  )
)

;; Read-only functions

;; Get employee details
(define-read-only (get-employee (employee-id uint))
  (map-get? employees { employee-id: employee-id })
)

;; Get payroll record
(define-read-only (get-payroll-record (employee-id uint) (payment-period uint))
  (map-get? payroll-records { employee-id: employee-id, payment-period: payment-period })
)

;; Get company balance
(define-read-only (get-company-balance)
  (var-get company-balance)
)

;; Get current payment period
(define-read-only (get-current-payment-period)
  (var-get current-payment-period)
)

;; Check if payroll is locked
(define-read-only (is-payroll-locked)
  (var-get payroll-locked)
)

;; Calculate employee tax
(define-read-only (calculate-employee-tax (salary uint))
  (calculate-tax salary)
)

;; Get net salary for amount
(define-read-only (get-employee-net-salary (salary uint))
  (get-net-salary salary)
)

;; Get tax authority details
(define-read-only (get-tax-authority (authority-id uint))
  (map-get? tax-authorities { authority-id: authority-id })
)