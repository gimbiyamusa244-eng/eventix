;; Event Manager Smart Contract for Eventix
;; Manages event creation, ticket sales, and revenue distribution

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_EVENT_NOT_FOUND (err u101))
(define-constant ERR_EVENT_CANCELLED (err u102))
(define-constant ERR_EVENT_SOLD_OUT (err u103))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u104))
(define-constant ERR_EVENT_ALREADY_STARTED (err u105))
(define-constant ERR_INVALID_PARAMETERS (err u106))
(define-constant ERR_NO_TICKETS_AVAILABLE (err u107))
(define-constant ERR_REFUND_NOT_AVAILABLE (err u108))
(define-constant ERR_INSUFFICIENT_BALANCE (err u109))

;; Event status constants
(define-constant STATUS_ACTIVE u0)
(define-constant STATUS_CANCELLED u1)
(define-constant STATUS_SOLD_OUT u2)
(define-constant STATUS_COMPLETED u3)

;; Data Variables
(define-data-var next-event-id uint u1)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% in basis points

;; Data Maps
(define-map events
  { event-id: uint }
  {
    organizer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    ticket-price: uint,
    max-tickets: uint,
    tickets-sold: uint,
    event-timestamp: uint,
    status: uint,
    revenue-collected: uint,
    refunds-enabled: bool
  }
)

(define-map event-tickets
  { event-id: uint, buyer: principal }
  { tickets-owned: uint, refunded: bool }
)

(define-map organizer-revenue
  { organizer: principal, event-id: uint }
  { amount: uint, withdrawn: bool }
)

;; Public Functions

;; Create a new event
(define-public (create-event (title (string-ascii 100)) 
                            (description (string-ascii 500))
                            (ticket-price uint)
                            (max-tickets uint)
                            (event-timestamp uint))
  (let
    (
      (event-id (var-get next-event-id))
      (current-time (unwrap! (get-stacks-block-info? time u0) (err u110)))
    )
    (asserts! (> (len title) u0) ERR_INVALID_PARAMETERS)
    (asserts! (> ticket-price u0) ERR_INVALID_PARAMETERS)
    (asserts! (> max-tickets u0) ERR_INVALID_PARAMETERS)
    (asserts! (> event-timestamp current-time) ERR_INVALID_PARAMETERS)
    
    (map-set events
      { event-id: event-id }
      {
        organizer: tx-sender,
        title: title,
        description: description,
        ticket-price: ticket-price,
        max-tickets: max-tickets,
        tickets-sold: u0,
        event-timestamp: event-timestamp,
        status: STATUS_ACTIVE,
        revenue-collected: u0,
        refunds-enabled: false
      }
    )
    
    (var-set next-event-id (+ event-id u1))
    (ok event-id)
  )
)

;; Purchase a single ticket for an event
(define-public (purchase-ticket (event-id uint))
  (let
    (
      (event-info (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
      (total-cost (get ticket-price event-info))
      (platform-fee (/ (* total-cost (var-get platform-fee-percentage)) u10000))
      (organizer-amount (- total-cost platform-fee))
      (current-tickets (default-to { tickets-owned: u0, refunded: false }
                                  (map-get? event-tickets { event-id: event-id, buyer: tx-sender })))
    )
    ;; Validation checks
    (asserts! (is-eq (get status event-info) STATUS_ACTIVE) ERR_EVENT_CANCELLED)
    (asserts! (< (get tickets-sold event-info) (get max-tickets event-info)) ERR_EVENT_SOLD_OUT)
    
    ;; Process payment
    (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
    
    ;; Update event tickets sold
    (map-set events
      { event-id: event-id }
      (merge event-info {
        tickets-sold: (+ (get tickets-sold event-info) u1),
        revenue-collected: (+ (get revenue-collected event-info) total-cost),
        status: (if (is-eq (+ (get tickets-sold event-info) u1) (get max-tickets event-info))
                    STATUS_SOLD_OUT
                    STATUS_ACTIVE)
      })
    )
    
    ;; Update buyer's ticket count
    (map-set event-tickets
      { event-id: event-id, buyer: tx-sender }
      { tickets-owned: (+ (get tickets-owned current-tickets) u1), refunded: false }
    )
    
    ;; Update organizer revenue
    (let
      (
        (current-revenue (default-to { amount: u0, withdrawn: false }
                                    (map-get? organizer-revenue 
                                            { organizer: (get organizer event-info), event-id: event-id })))
      )
      (map-set organizer-revenue
        { organizer: (get organizer event-info), event-id: event-id }
        { amount: (+ (get amount current-revenue) organizer-amount), withdrawn: false }
      )
    )
    
    ;; Note: Ticket minting is handled separately by the ticket-nft contract
    
    (ok u1)
  )
)

;; Cancel an event (organizer only)
(define-public (cancel-event (event-id uint))
  (let
    (
      (event-info (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get organizer event-info)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status event-info) STATUS_ACTIVE) ERR_EVENT_CANCELLED)
    
    ;; Update event status to cancelled and enable refunds
    (map-set events
      { event-id: event-id }
      (merge event-info {
        status: STATUS_CANCELLED,
        refunds-enabled: true
      })
    )
    
    (ok true)
  )
)

;; Request refund for cancelled event
(define-public (request-refund (event-id uint))
  (let
    (
      (event-info (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
      (ticket-info (unwrap! (map-get? event-tickets { event-id: event-id, buyer: tx-sender }) ERR_NOT_AUTHORIZED))
      (refund-amount (* (get ticket-price event-info) (get tickets-owned ticket-info)))
    )
    (asserts! (get refunds-enabled event-info) ERR_REFUND_NOT_AVAILABLE)
    (asserts! (not (get refunded ticket-info)) ERR_REFUND_NOT_AVAILABLE)
    (asserts! (> (get tickets-owned ticket-info) u0) ERR_NO_TICKETS_AVAILABLE)
    
    ;; Process refund
    (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
    
    ;; Mark tickets as refunded
    (map-set event-tickets
      { event-id: event-id, buyer: tx-sender }
      (merge ticket-info { refunded: true })
    )
    
    (ok refund-amount)
  )
)

;; Withdraw revenue (organizer only)
(define-public (withdraw-revenue (event-id uint))
  (let
    (
      (event-info (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
      (revenue-info (unwrap! (map-get? organizer-revenue 
                                     { organizer: tx-sender, event-id: event-id }) ERR_NOT_AUTHORIZED))
    )
    (asserts! (is-eq tx-sender (get organizer event-info)) ERR_NOT_AUTHORIZED)
    (asserts! (not (get withdrawn revenue-info)) ERR_INSUFFICIENT_BALANCE)
    (asserts! (> (get amount revenue-info) u0) ERR_INSUFFICIENT_BALANCE)
    
    ;; Transfer revenue to organizer
    (try! (as-contract (stx-transfer? (get amount revenue-info) tx-sender tx-sender)))
    
    ;; Mark as withdrawn
    (map-set organizer-revenue
      { organizer: tx-sender, event-id: event-id }
      (merge revenue-info { withdrawn: true })
    )
    
    (ok (get amount revenue-info))
  )
)

;; Note: Attendee check-in is handled by the ticket-nft contract independently

;; Read-only functions

;; Get event information
(define-read-only (get-event-info (event-id uint))
  (map-get? events { event-id: event-id })
)

;; Get ticket information for a buyer
(define-read-only (get-ticket-info (event-id uint) (buyer principal))
  (map-get? event-tickets { event-id: event-id, buyer: buyer })
)

;; Get organizer revenue information
(define-read-only (get-organizer-revenue (organizer principal) (event-id uint))
  (map-get? organizer-revenue { organizer: organizer, event-id: event-id })
)

;; Check if event is active and available for ticket purchase
(define-read-only (is-event-available (event-id uint))
  (match (map-get? events { event-id: event-id })
    event-info (and
                (is-eq (get status event-info) STATUS_ACTIVE)
                (< (get tickets-sold event-info) (get max-tickets event-info))
               )
    false
  )
)

;; Get next event ID
(define-read-only (get-next-event-id)
  (var-get next-event-id)
)

;; Get platform fee percentage
(define-read-only (get-platform-fee)
  (var-get platform-fee-percentage)
)

;; Get total tickets available for an event
(define-read-only (get-available-tickets (event-id uint))
  (match (map-get? events { event-id: event-id })
    event-info (- (get max-tickets event-info) (get tickets-sold event-info))
    u0
  )
)

;; Administrative functions (CONTRACT_OWNER only)

;; Update platform fee
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-fee u1000) ERR_INVALID_PARAMETERS) ;; Max 10%
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

;; Emergency function to mark event as completed
(define-public (mark-event-completed (event-id uint))
  (let
    (
      (event-info (unwrap! (map-get? events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get organizer event-info)) ERR_NOT_AUTHORIZED)
    
    (map-set events
      { event-id: event-id }
      (merge event-info { status: STATUS_COMPLETED })
    )
    
    (ok true)
  )
)

;; title: event-manager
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

