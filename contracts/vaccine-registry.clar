;; Vaccine Registry Contract
;; Issues verifiable digital vaccine certificates

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-CERT-NOT-FOUND (err u101))
(define-constant ERR-INVALID-PROVIDER (err u102))
(define-constant ERR-CERT-EXPIRED (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))

(define-data-var cert-nonce uint u0)

;; Authorized healthcare providers
(define-map providers
  { provider: principal }
  {
    name: (string-ascii 100),
    is-active: bool,
    certs-issued: uint
  }
)

;; Vaccine certificates
(define-map certificates
  { cert-id: uint }
  {
    recipient: principal,
    provider: principal,
    vaccine-type: (string-ascii 50),
    doses: uint,
    issue-date: uint,
    expiry-date: uint,
    is-valid: bool
  }
)

;; Certificate lookup by recipient
(define-map recipient-certs
  { recipient: principal, cert-id: uint }
  { exists: bool }
)

;; Dose records
(define-map dose-records
  { cert-id: uint, dose-num: uint }
  {
    administered-at: uint,
    batch-number: (string-ascii 50),
    location: (string-ascii 100)
  }
)

;; Read-only functions

(define-read-only (get-certificate (cert-id uint))
  (map-get? certificates { cert-id: cert-id })
)

(define-read-only (get-provider (provider principal))
  (map-get? providers { provider: provider })
)

(define-read-only (get-dose-record (cert-id uint) (dose-num uint))
  (map-get? dose-records { cert-id: cert-id, dose-num: dose-num })
)

(define-read-only (is-cert-valid (cert-id uint))
  (match (get-certificate cert-id)
    cert (ok (and (get is-valid cert) (< block-height (get expiry-date cert))))
    (err ERR-CERT-NOT-FOUND)
  )
)

(define-read-only (verify-recipient (cert-id uint) (recipient principal))
  (match (get-certificate cert-id)
    cert (ok (is-eq (get recipient cert) recipient))
    (err ERR-CERT-NOT-FOUND)
  )
)

;; Public functions

;; Register healthcare provider
(define-public (register-provider (provider principal) (name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (get-provider provider)) ERR-ALREADY-EXISTS)
    (map-set providers
      { provider: provider }
      {
        name: name,
        is-active: true,
        certs-issued: u0
      }
    )
    (ok true)
  )
)

;; Issue vaccine certificate
(define-public (issue-certificate 
    (recipient principal) 
    (vaccine-type (string-ascii 50))
    (doses uint)
    (expiry-blocks uint))
  (let
    (
      (provider-data (unwrap! (get-provider tx-sender) ERR-INVALID-PROVIDER))
      (new-cert-id (+ (var-get cert-nonce) u1))
    )
    (asserts! (get is-active provider-data) ERR-NOT-AUTHORIZED)
    
    (map-set certificates
      { cert-id: new-cert-id }
      {
        recipient: recipient,
        provider: tx-sender,
        vaccine-type: vaccine-type,
        doses: doses,
        issue-date: block-height,
        expiry-date: (+ block-height expiry-blocks),
        is-valid: true
      }
    )
    
    (map-set recipient-certs
      { recipient: recipient, cert-id: new-cert-id }
      { exists: true }
    )
    
    (map-set providers
      { provider: tx-sender }
      (merge provider-data { certs-issued: (+ (get certs-issued provider-data) u1) })
    )
    
    (var-set cert-nonce new-cert-id)
    (ok new-cert-id)
  )
)

;; Record dose administration
(define-public (record-dose
    (cert-id uint)
    (dose-num uint)
    (batch-number (string-ascii 50))
    (location (string-ascii 100)))
  (let
    (
      (cert (unwrap! (get-certificate cert-id) ERR-CERT-NOT-FOUND))
      (provider-data (unwrap! (get-provider tx-sender) ERR-INVALID-PROVIDER))
    )
    (asserts! (get is-active provider-data) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq tx-sender (get provider cert)) ERR-NOT-AUTHORIZED)
    (asserts! (<= dose-num (get doses cert)) ERR-NOT-AUTHORIZED)
    
    (map-set dose-records
      { cert-id: cert-id, dose-num: dose-num }
      {
        administered-at: block-height,
        batch-number: batch-number,
        location: location
      }
    )
    (ok true)
  )
)

;; Revoke certificate
(define-public (revoke-certificate (cert-id uint))
  (let
    (
      (cert (unwrap! (get-certificate cert-id) ERR-CERT-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER)
                  (is-eq tx-sender (get provider cert)))
              ERR-NOT-AUTHORIZED)
    
    (map-set certificates
      { cert-id: cert-id }
      (merge cert { is-valid: false })
    )
    (ok true)
  )
)

;; Deactivate provider
(define-public (deactivate-provider (provider principal))
  (let
    (
      (provider-data (unwrap! (get-provider provider) ERR-INVALID-PROVIDER))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set providers
      { provider: provider }
      (merge provider-data { is-active: false })
    )
    (ok true)
  )
)


;; title: vaccine-registry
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

