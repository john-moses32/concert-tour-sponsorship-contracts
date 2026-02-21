;; title: concert_tour_sponsorship_contracts
;; version: 1.0.0
;; summary: Smart contract for Concert Tour Sponsorship Contracts

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-TOUR-ENDED u410)

(define-data-var next-sponsor-id uint u1)
(define-data-var next-tour-id uint u1)
(define-data-var platform-owner principal tx-sender)

(define-map tours
  { tour-id: uint }
  {
    artist: principal,
    title: (string-ascii 100),
    start-block: uint,
    end-block: uint,
    total-budget: uint,
    active: bool
  }
)

(define-map sponsorships
  { sponsor-id: uint }
  {
    tour-id: uint,
    sponsor: principal,
    amount: uint,
    created-at: uint,
    approved: bool
  }
)

(define-map tour-sponsors
  { tour-id: uint, sponsor: principal }
  { sponsor-id: uint }
)

(define-read-only (get-tour (tour-id uint))
  (map-get? tours { tour-id: tour-id })
)

(define-read-only (get-sponsorship (sponsor-id uint))
  (map-get? sponsorships { sponsor-id: sponsor-id })
)

(define-read-only (get-tour-sponsor-id (tour-id uint) (sponsor principal))
  (map-get? tour-sponsors { tour-id: tour-id, sponsor: sponsor })
)

(define-public (create-tour (title (string-ascii 100)) (duration uint) (budget uint))
  (let
    (
      (tour-id (var-get next-tour-id))
      (start burn-block-height)
      (end (+ start duration))
    )
    (if (> budget u0)
      (begin
        (map-set tours
          { tour-id: tour-id }
          {
            artist: tx-sender,
            title: title,
            start-block: start,
            end-block: end,
            total-budget: budget,
            active: true
          }
        )
        (var-set next-tour-id (+ tour-id u1))
        (ok tour-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (add-sponsorship (tour-id uint) (amount uint))
  (let
    (
      (tour (map-get? tours { tour-id: tour-id }))
      (sponsor-id (var-get next-sponsor-id))
    )
    (match tour
      tour-data
        (if (and (> amount u0) (get active tour-data) (<= burn-block-height (get end-block tour-data)))
          (begin
            (map-set sponsorships
              { sponsor-id: sponsor-id }
              {
                tour-id: tour-id,
                sponsor: tx-sender,
                amount: amount,
                created-at: burn-block-height,
                approved: false
              }
            )
            (map-set tour-sponsors
              { tour-id: tour-id, sponsor: tx-sender }
              { sponsor-id: sponsor-id }
            )
            (var-set next-sponsor-id (+ sponsor-id u1))
            (ok sponsor-id)
          )
          (err ERR-TOUR-ENDED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (approve-sponsorship (sponsor-id uint))
  (let
    (
      (sponsorship (map-get? sponsorships { sponsor-id: sponsor-id }))
    )
    (match sponsorship
      sponsor-data
        (if (is-eq (get artist (unwrap! (map-get? tours { tour-id: (get tour-id sponsor-data) }) (err ERR-NOT-FOUND))) tx-sender)
          (begin
            (map-set sponsorships
              { sponsor-id: sponsor-id }
              (merge sponsor-data { approved: true })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (close-tour (tour-id uint))
  (let
    (
      (tour (map-get? tours { tour-id: tour-id }))
    )
    (match tour
      tour-data
        (if (is-eq (get artist tour-data) tx-sender)
          (begin
            (map-set tours
              { tour-id: tour-id }
              (merge tour-data { active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-tour-budget (tour-id uint) (new-budget uint))
  (let
    (
      (tour (map-get? tours { tour-id: tour-id }))
    )
    (match tour
      tour-data
        (if (and (is-eq (get artist tour-data) tx-sender) (> new-budget u0))
          (begin
            (map-set tours
              { tour-id: tour-id }
              (merge tour-data { total-budget: new-budget })
            )
            (ok new-budget)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)
