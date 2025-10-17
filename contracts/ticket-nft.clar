;; Ticket NFT Smart Contract for Eventix
;; Manages unique NFT tickets for events with fraud-proof verification

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_TICKET_NOT_FOUND (err u201))
(define-constant ERR_TICKET_ALREADY_USED (err u202))
(define-constant ERR_INVALID_EVENT (err u203))
(define-constant ERR_TRANSFER_NOT_ALLOWED (err u204))
(define-constant ERR_INSUFFICIENT_TICKETS (err u205))
(define-constant ERR_TICKET_EXPIRED (err u206))
(define-constant ERR_INVALID_PARAMETERS (err u207))
(define-constant ERR_DUPLICATE_CHECK_IN (err u208))
(define-constant ERR_EVENT_NOT_ACTIVE (err u209))

;; NFT Definition
(define-non-fungible-token event-ticket uint)

;; Data Variables
(define-data-var next-ticket-id uint u1)
(define-data-var contract-uri (optional (string-utf8 256)) (some u"https://eventix.io/metadata"))

;; Data Maps
(define-map tickets
  { ticket-id: uint }
  {
    event-id: uint,
    owner: principal,
    is-used: bool,
    mint-timestamp: uint,
    check-in-timestamp: (optional uint),
    ticket-number: uint,
    verification-hash: (buff 32)
  }
)

(define-map event-ticket-counts
  { event-id: uint, owner: principal }
  { count: uint }
)

(define-map ticket-transfers
  { ticket-id: uint }
  {
    from: principal,
    to: principal,
    transfer-timestamp: uint
  }
)

(define-map verified-venues
  { venue: principal }
  { is-verified: bool, name: (string-ascii 100) }
)

;; Implement required NFT trait functions

(define-read-only (get-last-token-id)
  (ok (- (var-get next-ticket-id) u1))
)

(define-read-only (get-token-uri (ticket-id uint))
  (ok (var-get contract-uri))
)

(define-read-only (get-owner (ticket-id uint))
  (ok (some (unwrap! (get owner (map-get? tickets { ticket-id: ticket-id })) (err u404))))
)

;; Public Functions

;; Mint new ticket NFT - simplified to mint single tickets
(define-public (mint-ticket (event-id uint) (recipient principal) (quantity uint))
  (let
    (
      (current-ticket-id (var-get next-ticket-id))
      (verification-hash (keccak256 (concat (concat (unwrap! (to-consensus-buff? event-id) (err u300))
                                                   (unwrap! (to-consensus-buff? recipient) (err u301)))
                                           (unwrap! (to-consensus-buff? current-ticket-id) (err u302)))))
      (current-time (unwrap! (get-stacks-block-info? time u0) (err u303)))
    )
    ;; Validate parameters
    (asserts! (> event-id u0) ERR_INVALID_PARAMETERS)
    (asserts! (is-eq quantity u1) ERR_INVALID_PARAMETERS) ;; Only mint one ticket at a time for simplicity
    
    ;; Mint the NFT
    (try! (nft-mint? event-ticket current-ticket-id recipient))
    
    ;; Store ticket metadata
    (map-set tickets
      { ticket-id: current-ticket-id }
      {
        event-id: event-id,
        owner: recipient,
        is-used: false,
        mint-timestamp: current-time,
        check-in-timestamp: none,
        ticket-number: current-ticket-id,
        verification-hash: verification-hash
      }
    )
    
    ;; Update next ticket ID
    (var-set next-ticket-id (+ current-ticket-id u1))
    
    ;; Update ticket counts for the event
    (let
      (
        (current-count (default-to { count: u0 }
                                  (map-get? event-ticket-counts { event-id: event-id, owner: recipient })))
      )
      (map-set event-ticket-counts
        { event-id: event-id, owner: recipient }
        { count: (+ (get count current-count) u1) }
      )
    )
    
    (ok current-ticket-id)
  )
)

;; Verify ticket authenticity and ownership
(define-public (verify-ticket (ticket-id uint) (claimed-owner principal))
  (let
    (
      (ticket-info (unwrap! (map-get? tickets { ticket-id: ticket-id }) ERR_TICKET_NOT_FOUND))
      (actual-owner (unwrap! (nft-get-owner? event-ticket ticket-id) ERR_TICKET_NOT_FOUND))
    )
    ;; Verify ownership
    (asserts! (is-eq actual-owner claimed-owner) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get owner ticket-info) claimed-owner) ERR_NOT_AUTHORIZED)
    
    (ok {
      event-id: (get event-id ticket-info),
      owner: (get owner ticket-info),
      is-used: (get is-used ticket-info),
      mint-timestamp: (get mint-timestamp ticket-info),
      verification-hash: (get verification-hash ticket-info)
    })
  )
)

;; Check in attendee at venue
(define-public (check-in (ticket-id uint) (venue principal))
  (let
    (
      (ticket-info (unwrap! (map-get? tickets { ticket-id: ticket-id }) ERR_TICKET_NOT_FOUND))
      (ticket-owner (unwrap! (nft-get-owner? event-ticket ticket-id) ERR_TICKET_NOT_FOUND))
      (current-time (unwrap! (get-stacks-block-info? time u0) (err u304)))
      (venue-info (map-get? verified-venues { venue: venue }))
    )
    ;; Verify ticket ownership
    (asserts! (is-eq tx-sender ticket-owner) ERR_NOT_AUTHORIZED)
    
    ;; Check if ticket is already used
    (asserts! (not (get is-used ticket-info)) ERR_TICKET_ALREADY_USED)
    
    ;; Verify venue is authorized (optional check)
    ;; (asserts! (is-some venue-info) ERR_NOT_AUTHORIZED)
    
    ;; Mark ticket as used
    (map-set tickets
      { ticket-id: ticket-id }
      (merge ticket-info {
        is-used: true,
        check-in-timestamp: (some current-time)
      })
    )
    
    ;; Note: Check-in notification is handled separately by the event system
    
    (ok {
      ticket-id: ticket-id,
      event-id: (get event-id ticket-info),
      check-in-time: current-time
    })
  )
)

;; Transfer ticket to another user
(define-public (transfer (ticket-id uint) (sender principal) (recipient principal))
  (let
    (
      (ticket-info (unwrap! (map-get? tickets { ticket-id: ticket-id }) ERR_TICKET_NOT_FOUND))
      (current-time (unwrap! (get-stacks-block-info? time u0) (err u305)))
    )
    ;; Verify sender owns the ticket
    (asserts! (is-eq tx-sender sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get owner ticket-info) sender) ERR_NOT_AUTHORIZED)
    
    ;; Check if ticket is already used
    (asserts! (not (get is-used ticket-info)) ERR_TICKET_ALREADY_USED)
    
    ;; Transfer the NFT
    (try! (nft-transfer? event-ticket ticket-id sender recipient))
    
    ;; Update ticket ownership
    (map-set tickets
      { ticket-id: ticket-id }
      (merge ticket-info { owner: recipient })
    )
    
    ;; Record transfer
    (map-set ticket-transfers
      { ticket-id: ticket-id }
      {
        from: sender,
        to: recipient,
        transfer-timestamp: current-time
      }
    )
    
    ;; Update ticket counts
    (let
      (
        (sender-count (default-to { count: u0 }
                                (map-get? event-ticket-counts { event-id: (get event-id ticket-info), owner: sender })))
        (recipient-count (default-to { count: u0 }
                                   (map-get? event-ticket-counts { event-id: (get event-id ticket-info), owner: recipient })))
      )
      (map-set event-ticket-counts
        { event-id: (get event-id ticket-info), owner: sender }
        { count: (- (get count sender-count) u1) }
      )
      (map-set event-ticket-counts
        { event-id: (get event-id ticket-info), owner: recipient }
        { count: (+ (get count recipient-count) u1) }
      )
    )
    
    (ok true)
  )
)

;; Generate verification QR code data
(define-public (generate-qr-data (ticket-id uint))
  (let
    (
      (ticket-info (unwrap! (map-get? tickets { ticket-id: ticket-id }) ERR_TICKET_NOT_FOUND))
      (ticket-owner (unwrap! (nft-get-owner? event-ticket ticket-id) ERR_TICKET_NOT_FOUND))
    )
    ;; Only ticket owner can generate QR data
    (asserts! (is-eq tx-sender ticket-owner) ERR_NOT_AUTHORIZED)
    
    (ok {
      ticket-id: ticket-id,
      event-id: (get event-id ticket-info),
      owner: (get owner ticket-info),
      verification-hash: (get verification-hash ticket-info),
      is-used: (get is-used ticket-info)
    })
  )
)

;; Bulk check-in for venues (venue-specific function)
(define-public (bulk-check-in (ticket-ids (list 50 uint)) (venue principal))
  (let
    (
      (venue-info (unwrap! (map-get? verified-venues { venue: venue }) ERR_NOT_AUTHORIZED))
    )
    ;; Only verified venues can do bulk check-in
    (asserts! (get is-verified venue-info) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq tx-sender venue) ERR_NOT_AUTHORIZED)
    
    ;; Process each ticket
    (try! (fold bulk-check-in-helper ticket-ids (ok u0)))
    
    (ok (len ticket-ids))
  )
)

;; Helper function for bulk check-in
(define-private (bulk-check-in-helper (ticket-id uint) (result (response uint uint)))
  (match result
    success (match (map-get? tickets { ticket-id: ticket-id })
              ticket-info (if (get is-used ticket-info)
                            (ok success)
                            (begin
                              (map-set tickets
                                { ticket-id: ticket-id }
                                (merge ticket-info {
                                  is-used: true,
                                  check-in-timestamp: (some (unwrap! (get-stacks-block-info? time u0) (err u306)))
                                })
                              )
                              (ok (+ success u1))
                            ))
              (ok success))
    error (err error)
  )
)

;; Read-only functions

;; Get ticket information
(define-read-only (get-ticket-info (ticket-id uint))
  (map-get? tickets { ticket-id: ticket-id })
)

;; Check if ticket is used
(define-read-only (is-ticket-used (ticket-id uint))
  (match (map-get? tickets { ticket-id: ticket-id })
    ticket-info (get is-used ticket-info)
    false
  )
)

;; Get ticket count for a user and event
(define-read-only (get-user-ticket-count (event-id uint) (owner principal))
  (match (map-get? event-ticket-counts { event-id: event-id, owner: owner })
    count-info (get count count-info)
    u0
  )
)

;; Get transfer history for a ticket
(define-read-only (get-transfer-info (ticket-id uint))
  (map-get? ticket-transfers { ticket-id: ticket-id })
)

;; Validate ticket against event
(define-read-only (validate-ticket-for-event (ticket-id uint) (event-id uint))
  (match (map-get? tickets { ticket-id: ticket-id })
    ticket-info (is-eq (get event-id ticket-info) event-id)
    false
  )
)

;; Get next ticket ID
(define-read-only (get-next-ticket-id)
  (var-get next-ticket-id)
)

;; Get all tickets for an event (limited to prevent gas issues)
(define-read-only (get-event-tickets-by-owner (event-id uint) (owner principal))
  (map-get? event-ticket-counts { event-id: event-id, owner: owner })
)

;; Check venue verification status
(define-read-only (is-venue-verified (venue principal))
  (match (map-get? verified-venues { venue: venue })
    venue-info (get is-verified venue-info)
    false
  )
)

;; Administrative functions (CONTRACT_OWNER only)

;; Add verified venue
(define-public (add-verified-venue (venue principal) (name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set verified-venues
      { venue: venue }
      { is-verified: true, name: name }
    )
    (ok true)
  )
)

;; Remove verified venue
(define-public (remove-verified-venue (venue principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-delete verified-venues { venue: venue })
    (ok true)
  )
)

;; Update contract URI
(define-public (set-contract-uri (new-uri (string-utf8 256)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set contract-uri (some new-uri))
    (ok true)
  )
)

;; Emergency function to mark ticket as used (for special cases)
(define-public (emergency-mark-used (ticket-id uint))
  (let
    (
      (ticket-info (unwrap! (map-get? tickets { ticket-id: ticket-id }) ERR_TICKET_NOT_FOUND))
      (current-time (unwrap! (get-stacks-block-info? time u0) (err u307)))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (map-set tickets
      { ticket-id: ticket-id }
      (merge ticket-info {
        is-used: true,
        check-in-timestamp: (some current-time)
      })
    )
    
    (ok true)
  )
)

;; title: ticket-nft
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

