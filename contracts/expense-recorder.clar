;; Expense Recorder Smart Contract
;; Records and categorizes business expenses with receipt verification

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u2001))
(define-constant ERR-INVALID-EXPENSE (err u2002))
(define-constant ERR-EXPENSE-NOT-FOUND (err u2003))
(define-constant ERR-INVALID-AMOUNT (err u2004))
(define-constant ERR-INVALID-CATEGORY (err u2005))
(define-constant ERR-ALREADY-APPROVED (err u2006))
(define-constant ERR-ALREADY-REJECTED (err u2007))
(define-constant ERR-INSUFFICIENT-BALANCE (err u2008))
(define-constant ERR-INVALID-EMPLOYEE (err u2009))
(define-constant ERR-POLICY-VIOLATION (err u2010))
(define-constant ERR-INVALID-RECEIPT (err u2011))

;; Expense Status
(define-constant STATUS-PENDING "pending")
(define-constant STATUS-APPROVED "approved")
(define-constant STATUS-REJECTED "rejected")
(define-constant STATUS-REIMBURSED "reimbursed")

;; Data Variables
(define-data-var contract-admin principal CONTRACT-OWNER)
(define-data-var expense-counter uint u0)
(define-data-var total-expenses uint u0)
(define-data-var total-reimbursed uint u0)

;; Data Maps
(define-map employees
  { employee-id: principal }
  {
    name: (string-ascii 50),
    department: (string-ascii 30),
    manager: (optional principal),
    spending-limit: uint,
    is-active: bool,
    joined-at: uint
  }
)

(define-map expense-categories
  { category-id: uint }
  {
    name: (string-ascii 30),
    daily-limit: uint,
    monthly-limit: uint,
    requires-receipt: bool,
    is-active: bool
  }
)

(define-map expenses
  { expense-id: uint }
  {
    employee: principal,
    category-id: uint,
    amount: uint,
    description: (string-ascii 200),
    receipt-hash: (string-ascii 64),
    expense-date: uint,
    submitted-at: uint,
    status: (string-ascii 20),
    approver: (optional principal),
    approved-at: (optional uint),
    rejection-reason: (optional (string-ascii 100))
  }
)

(define-map expense-approvals
  { expense-id: uint }
  {
    approver: principal,
    approved: bool,
    approval-date: uint,
    comments: (optional (string-ascii 200))
  }
)

(define-map employee-stats
  { employee-id: principal }
  {
    total-expenses: uint,
    total-amount: uint,
    pending-amount: uint,
    approved-amount: uint,
    reimbursed-amount: uint,
    last-expense-date: uint
  }
)

(define-map category-limits
  { employee-id: principal, category-id: uint }
  {
    daily-spent: uint,
    monthly-spent: uint,
    last-reset-date: uint
  }
)

(define-map reimbursement-requests
  { request-id: uint }
  {
    employee: principal,
    total-amount: uint,
    expense-ids: (list 20 uint),
    requested-at: uint,
    processed: bool,
    processed-at: (optional uint)
  }
)

;; Public Functions

;; Add employee
(define-public (add-employee 
    (employee principal)
    (name (string-ascii 50))
    (department (string-ascii 30))
    (manager (optional principal))
    (spending-limit uint)
  )
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (map-set employees
      { employee-id: employee }
      {
        name: name,
        department: department,
        manager: manager,
        spending-limit: spending-limit,
        is-active: true,
        joined-at: stacks-block-height
      }
    )
    (map-set employee-stats
      { employee-id: employee }
      {
        total-expenses: u0,
        total-amount: u0,
        pending-amount: u0,
        approved-amount: u0,
        reimbursed-amount: u0,
        last-expense-date: u0
      }
    )
    (ok true)
  )
)

;; Add expense category
(define-public (add-expense-category
    (category-id uint)
    (name (string-ascii 30))
    (daily-limit uint)
    (monthly-limit uint)
    (requires-receipt bool)
  )
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (asserts! (> category-id u0) ERR-INVALID-CATEGORY)
    (map-set expense-categories
      { category-id: category-id }
      {
        name: name,
        daily-limit: daily-limit,
        monthly-limit: monthly-limit,
        requires-receipt: requires-receipt,
        is-active: true
      }
    )
    (ok category-id)
  )
)

;; Submit expense
(define-public (submit-expense
    (category-id uint)
    (amount uint)
    (description (string-ascii 200))
    (receipt-hash (string-ascii 64))
    (expense-date uint)
  )
  (let
    (
      (expense-id (+ (var-get expense-counter) u1))
      (employee tx-sender)
      (employee-data (unwrap! (map-get? employees { employee-id: employee }) ERR-INVALID-EMPLOYEE))
      (category-data (unwrap! (map-get? expense-categories { category-id: category-id }) ERR-INVALID-CATEGORY))
      (current-stats (default-to
        { total-expenses: u0, total-amount: u0, pending-amount: u0,
          approved-amount: u0, reimbursed-amount: u0, last-expense-date: u0 }
        (map-get? employee-stats { employee-id: employee })
      ))
    )
    (asserts! (get is-active employee-data) ERR-INVALID-EMPLOYEE)
    (asserts! (get is-active category-data) ERR-INVALID-CATEGORY)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= amount (get spending-limit employee-data)) ERR-POLICY-VIOLATION)
    
    ;; Check receipt requirement
    (asserts! 
      (or (not (get requires-receipt category-data))
          (> (len receipt-hash) u0))
      ERR-INVALID-RECEIPT
    )
    
    ;; Record expense
    (map-set expenses
      { expense-id: expense-id }
      {
        employee: employee,
        category-id: category-id,
        amount: amount,
        description: description,
        receipt-hash: receipt-hash,
        expense-date: expense-date,
        submitted-at: stacks-block-height,
        status: STATUS-PENDING,
        approver: none,
        approved-at: none,
        rejection-reason: none
      }
    )
    
    ;; Update statistics
    (map-set employee-stats
      { employee-id: employee }
      {
        total-expenses: (+ (get total-expenses current-stats) u1),
        total-amount: (+ (get total-amount current-stats) amount),
        pending-amount: (+ (get pending-amount current-stats) amount),
        approved-amount: (get approved-amount current-stats),
        reimbursed-amount: (get reimbursed-amount current-stats),
        last-expense-date: expense-date
      }
    )
    
    ;; Update global counters
    (var-set expense-counter expense-id)
    (var-set total-expenses (+ (var-get total-expenses) amount))
    
    (ok expense-id)
  )
)

;; Approve expense
(define-public (approve-expense (expense-id uint))
  (let
    (
      (expense (unwrap! (map-get? expenses { expense-id: expense-id }) ERR-EXPENSE-NOT-FOUND))
      (employee (get employee expense))
      (amount (get amount expense))
      (employee-stats-data (unwrap! (map-get? employee-stats { employee-id: employee }) ERR-INVALID-EMPLOYEE))
    )
    (asserts! (is-eq (get status expense) STATUS-PENDING) ERR-ALREADY-APPROVED)
    ;; Check if sender is authorized to approve (admin or manager)
    (asserts! 
      (or (is-eq tx-sender (var-get contract-admin))
          (is-eq (some tx-sender) (get manager (unwrap! (map-get? employees { employee-id: employee }) ERR-INVALID-EMPLOYEE))))
      ERR-UNAUTHORIZED
    )
    
    ;; Update expense status
    (map-set expenses
      { expense-id: expense-id }
      (merge expense {
        status: STATUS-APPROVED,
        approver: (some tx-sender),
        approved-at: (some stacks-block-height)
      })
    )
    
    ;; Record approval
    (map-set expense-approvals
      { expense-id: expense-id }
      {
        approver: tx-sender,
        approved: true,
        approval-date: stacks-block-height,
        comments: none
      }
    )
    
    ;; Update employee stats
    (map-set employee-stats
      { employee-id: employee }
      {
        total-expenses: (get total-expenses employee-stats-data),
        total-amount: (get total-amount employee-stats-data),
        pending-amount: (- (get pending-amount employee-stats-data) amount),
        approved-amount: (+ (get approved-amount employee-stats-data) amount),
        reimbursed-amount: (get reimbursed-amount employee-stats-data),
        last-expense-date: (get last-expense-date employee-stats-data)
      }
    )
    
    (ok true)
  )
)

;; Reject expense
(define-public (reject-expense (expense-id uint) (reason (string-ascii 100)))
  (let
    (
      (expense (unwrap! (map-get? expenses { expense-id: expense-id }) ERR-EXPENSE-NOT-FOUND))
      (employee (get employee expense))
      (amount (get amount expense))
      (employee-stats-data (unwrap! (map-get? employee-stats { employee-id: employee }) ERR-INVALID-EMPLOYEE))
    )
    (asserts! (is-eq (get status expense) STATUS-PENDING) ERR-ALREADY-REJECTED)
    (asserts! 
      (or (is-eq tx-sender (var-get contract-admin))
          (is-eq (some tx-sender) (get manager (unwrap! (map-get? employees { employee-id: employee }) ERR-INVALID-EMPLOYEE))))
      ERR-UNAUTHORIZED
    )
    
    ;; Update expense status
    (map-set expenses
      { expense-id: expense-id }
      (merge expense {
        status: STATUS-REJECTED,
        approver: (some tx-sender),
        approved-at: (some stacks-block-height),
        rejection-reason: (some reason)
      })
    )
    
    ;; Update employee stats
    (map-set employee-stats
      { employee-id: employee }
      {
        total-expenses: (get total-expenses employee-stats-data),
        total-amount: (get total-amount employee-stats-data),
        pending-amount: (- (get pending-amount employee-stats-data) amount),
        approved-amount: (get approved-amount employee-stats-data),
        reimbursed-amount: (get reimbursed-amount employee-stats-data),
        last-expense-date: (get last-expense-date employee-stats-data)
      }
    )
    
    (ok true)
  )
)

;; Process reimbursement
(define-public (process-reimbursement (employee principal))
  (let
    (
      (stats (unwrap! (map-get? employee-stats { employee-id: employee }) ERR-INVALID-EMPLOYEE))
      (approved-amount (get approved-amount stats))
    )
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (asserts! (> approved-amount u0) ERR-INSUFFICIENT-BALANCE)
    
    ;; Update employee stats
    (map-set employee-stats
      { employee-id: employee }
      {
        total-expenses: (get total-expenses stats),
        total-amount: (get total-amount stats),
        pending-amount: (get pending-amount stats),
        approved-amount: u0,
        reimbursed-amount: (+ (get reimbursed-amount stats) approved-amount),
        last-expense-date: (get last-expense-date stats)
      }
    )
    
    ;; Update global reimbursement counter
    (var-set total-reimbursed (+ (var-get total-reimbursed) approved-amount))
    
    (ok approved-amount)
  )
)

;; Update contract admin
(define-public (set-contract-admin (new-admin principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (var-set contract-admin new-admin)
    (ok true)
  )
)

;; Read-only functions

;; Get employee information
(define-read-only (get-employee (employee principal))
  (map-get? employees { employee-id: employee })
)

;; Get expense information
(define-read-only (get-expense (expense-id uint))
  (map-get? expenses { expense-id: expense-id })
)

;; Get expense category
(define-read-only (get-expense-category (category-id uint))
  (map-get? expense-categories { category-id: category-id })
)

;; Get employee statistics
(define-read-only (get-employee-stats (employee principal))
  (map-get? employee-stats { employee-id: employee })
)

;; Get expense approval
(define-read-only (get-expense-approval (expense-id uint))
  (map-get? expense-approvals { expense-id: expense-id })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-expenses: (var-get total-expenses),
    expense-counter: (var-get expense-counter),
    total-reimbursed: (var-get total-reimbursed),
    contract-admin: (var-get contract-admin)
  }
)

;; Get contract admin
(define-read-only (get-contract-admin)
  (var-get contract-admin)
)

;; title: expense-recorder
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

