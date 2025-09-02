;; Business License Registry Smart Contract
;; Manages business licenses with automated renewals and inter-agency coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-license (err u103))
(define-constant err-license-expired (err u104))
(define-constant err-license-suspended (err u105))

;; License types
(define-constant license-type-business u1)
(define-constant license-type-food-service u2)
(define-constant license-type-construction u3)
(define-constant license-type-professional u4)

;; License status
(define-constant status-active u1)
(define-constant status-expired u2)
(define-constant status-suspended u3)
(define-constant status-revoked u4)

;; Data structures
(define-map licenses
  { license-id: uint }
  {
    business-name: (string-ascii 100),
    owner: principal,
    license-type: uint,
    issue-date: uint,
    expiry-date: uint,
    status: uint,
    renewal-fee: uint,
    agency: (string-ascii 50),
    auto-renewal: bool
  }
)

(define-map business-licenses
  { owner: principal }
  { license-ids: (list 10 uint) }
)

(define-map agency-permissions
  { agency: principal }
  { authorized: bool }
)

;; Data variables
(define-data-var next-license-id uint u1)
(define-data-var total-licenses uint u0)
(define-data-var renewal-grace-period uint u2592000) ;; 30 days in seconds

;; Public functions

;; Issue a new business license
(define-public (issue-license 
    (business-name (string-ascii 100))
    (license-type uint)
    (duration uint)
    (renewal-fee uint)
    (agency (string-ascii 50))
    (auto-renewal bool)
  )
  (let (
    (license-id (var-get next-license-id))
    (current-time stacks-block-height)
    (expiry-date (+ current-time duration))
  )
    (asserts! (or (is-eq tx-sender contract-owner) 
                  (default-to false (get authorized (map-get? agency-permissions { agency: tx-sender })))) err-unauthorized)
    (asserts! (and (>= license-type u1) (<= license-type u4)) err-invalid-license)
    
    ;; Store license
    (map-set licenses
      { license-id: license-id }
      {
        business-name: business-name,
        owner: tx-sender,
        license-type: license-type,
        issue-date: current-time,
        expiry-date: expiry-date,
        status: status-active,
        renewal-fee: renewal-fee,
        agency: agency,
        auto-renewal: auto-renewal
      }
    )
    
    ;; Update business licenses mapping
    (map-set business-licenses
      { owner: tx-sender }
      { license-ids: (unwrap! (as-max-len? 
                                (append (default-to (list) 
                                         (get license-ids (map-get? business-licenses { owner: tx-sender }))) 
                                        license-id) u10) err-invalid-license) }
    )
    
    ;; Update counters
    (var-set next-license-id (+ license-id u1))
    (var-set total-licenses (+ (var-get total-licenses) u1))
    
    (ok license-id)
  )
)

;; Renew a license
(define-public (renew-license (license-id uint))
  (let (
    (license-info (unwrap! (map-get? licenses { license-id: license-id }) err-not-found))
    (current-time stacks-block-height)
    (new-expiry (+ (get expiry-date license-info) u31536000)) ;; Add 1 year
  )
    (asserts! (or (is-eq tx-sender (get owner license-info))
                  (is-eq tx-sender contract-owner)
                  (default-to false (get authorized (map-get? agency-permissions { agency: tx-sender })))) err-unauthorized)
    (asserts! (is-eq (get status license-info) status-active) err-license-suspended)
    
    ;; Update license with new expiry date and active status
    (map-set licenses
      { license-id: license-id }
      (merge license-info { expiry-date: new-expiry, status: status-active })
    )
    
    (ok true)
  )
)

;; Suspend a license
(define-public (suspend-license (license-id uint))
  (let (
    (license-info (unwrap! (map-get? licenses { license-id: license-id }) err-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner)
                  (default-to false (get authorized (map-get? agency-permissions { agency: tx-sender })))) err-unauthorized)
    
    (map-set licenses
      { license-id: license-id }
      (merge license-info { status: status-suspended })
    )
    
    (ok true)
  )
)

;; Authorize an agency
(define-public (authorize-agency (agency principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set agency-permissions
      { agency: agency }
      { authorized: true }
    )
    
    (ok true)
  )
)

;; Check license validity
(define-public (check-license-validity (license-id uint))
  (let (
    (license-info (unwrap! (map-get? licenses { license-id: license-id }) err-not-found))
    (current-time stacks-block-height)
  )
    (if (and (is-eq (get status license-info) status-active)
             (> (get expiry-date license-info) current-time))
      (ok true)
      (err u104)
    )
  )
)

;; Read-only functions

;; Get license information
(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

;; Get business licenses for an owner
(define-read-only (get-business-licenses (owner principal))
  (map-get? business-licenses { owner: owner })
)

;; Get total licenses count
(define-read-only (get-total-licenses)
  (var-get total-licenses)
)

;; Check if agency is authorized
(define-read-only (is-agency-authorized (agency principal))
  (default-to false (get authorized (map-get? agency-permissions { agency: agency })))
)

;; Get next license ID
(define-read-only (get-next-license-id)
  (var-get next-license-id)
)


;; title: license-registry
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

