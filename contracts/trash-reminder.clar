(define-constant BLOCK_HEIGHT stacks-block-height)
(define-constant ONE_WEEK u1008)  ;; ~1 week in blocks (144/day * 7)
(define-constant CONTRACT_OWNER tx-sender)

(define-data-var next-pickup-block uint u0)
(define-data-var recycling-week bool false)

(define-map user-settings
  principal
  { pickup-day: uint, notifications: bool, backup-neighbor: (optional principal) })

(define-map vacation-coverage
  principal
  { covered-by: principal, start-block: uint, end-block: uint })

(define-map recycling-guidelines
  (string-ascii 20)
  (string-ascii 200))

(define-read-only (get-next-pickup)
  (var-get next-pickup-block))

(define-read-only (is-recycling-week)
  (var-get recycling-week))

(define-read-only (get-user-settings (user principal))
  (map-get? user-settings user))

(define-read-only (get-vacation-coverage (user principal))
  (map-get? vacation-coverage user))

(define-read-only (get-recycling-guide (item (string-ascii 20)))
  (map-get? recycling-guidelines item))

(define-read-only (blocks-until-pickup)
  (let ((next (var-get next-pickup-block))
        (current (get-block-height)))
    (if (> next current)
      (some (- next current))
      none)))

(define-read-only (get-block-height)
  stacks-block-height)

(define-public (set-pickup-schedule (pickup-day uint))
  (let ((user tx-sender))
    (map-set user-settings user
      (merge
        (default-to { pickup-day: u0, notifications: true, backup-neighbor: none }
                   (map-get? user-settings user))
        { pickup-day: pickup-day }))
    (ok true)))

(define-public (toggle-notifications)
  (let ((user tx-sender)
        (current-settings (default-to { pickup-day: u0, notifications: true, backup-neighbor: none }
                                     (map-get? user-settings user))))
    (map-set user-settings user
      (merge current-settings
             { notifications: (not (get notifications current-settings)) }))
    (ok true)))

(define-public (set-backup-neighbor (neighbor principal))
  (let ((user tx-sender)
        (current-settings (default-to { pickup-day: u0, notifications: true, backup-neighbor: none }
                                     (map-get? user-settings user))))
    (map-set user-settings user
      (merge current-settings { backup-neighbor: (some neighbor) }))
    (ok true)))

(define-public (request-vacation-coverage (covered-by principal) (start-block uint) (end-block uint))
  (begin
    (asserts! (> end-block start-block) (err u1))
    (asserts! (> start-block stacks-block-height) (err u2))
    (map-set vacation-coverage tx-sender
      { covered-by: covered-by, start-block: start-block, end-block: end-block })
    (ok true)))

(define-public (update-next-pickup (pickup-block uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) (err u403))
    (var-set next-pickup-block pickup-block)
    (var-set recycling-week (not (var-get recycling-week)))
    (ok true)))

(define-public (add-recycling-guideline (item (string-ascii 20)) (guideline (string-ascii 200)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) (err u403))
    (map-set recycling-guidelines item guideline)
    (ok true)))
