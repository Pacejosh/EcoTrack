;; EcoTrack - Environmental impact and carbon credit tracking platform
(define-data-var eco-monitor principal tx-sender)
(define-data-var total-carbon-offsets uint u0)
(define-data-var credit-valuation uint u45) ;; value per carbon unit
(define-data-var last-offset-verification uint u0)

(define-map participant-offsets principal uint)
(define-map offset-categories principal (string-utf8 64))
(define-map approved-offset-types (string-utf8 64) bool)

;; Error codes
(define-constant err-unauthorized-monitor (err u10700))
(define-constant err-monitor-already-assigned (err u10701))
(define-constant err-invalid-offset-units (err u10702))
(define-constant err-no-credit-rewards (err u10703))
(define-constant err-no-offset-contributions (err u10704))
(define-constant err-invalid-offset-type (err u10705))
(define-constant err-offset-type-not-approved (err u10706))

;; Verify eco monitor authorization
(define-private (is-eco-monitor (caller principal))
  (begin
    (asserts! (is-eq caller (var-get eco-monitor)) err-unauthorized-monitor)
    (ok true)))

;; Initialize environmental tracking network
(define-public (initialize-eco-network (monitor principal))
  (begin
    (asserts! (is-none (map-get? participant-offsets monitor)) err-monitor-already-assigned)
    (var-set eco-monitor monitor)
    (ok "EcoTrack environmental impact network initialized")))

;; Approve carbon offset type
(define-public (approve-offset-type (offset-type (string-utf8 64)))
  (begin
    (try! (is-eco-monitor tx-sender))
    (asserts! (> (len offset-type) u0) err-invalid-offset-type)
    (map-set approved-offset-types offset-type true)
    (ok "Carbon offset type approved for tracking")))

;; Record carbon offset contribution
(define-public (record-carbon-offset (offset-units uint) (offset-type (string-utf8 64)))
  (begin
    (asserts! (> offset-units u0) err-invalid-offset-units)
    (asserts! (default-to false (map-get? approved-offset-types offset-type)) err-offset-type-not-approved)
    
    (let ((current-offsets (default-to u0 (map-get? participant-offsets tx-sender))))
      (map-set participant-offsets tx-sender (+ current-offsets offset-units))
      (map-set offset-categories tx-sender offset-type)
      (var-set total-carbon-offsets (+ (var-get total-carbon-offsets) offset-units))
      (ok (+ current-offsets offset-units)))))

;; Execute offset verification round
(define-public (execute-offset-verification)
  (begin
    (try! (is-eco-monitor tx-sender))
    (let ((current-verification (+ (var-get last-offset-verification) u1))
          (total-offsets (var-get total-carbon-offsets)))
      (asserts! (> total-offsets (var-get last-offset-verification)) err-no-credit-rewards)
      
      (let ((credit-reward-pool (* (var-get credit-valuation) total-offsets)))
        (var-set last-offset-verification current-verification)
        (ok credit-reward-pool)))))

;; Claim carbon credit rewards
(define-public (claim-carbon-credits)
  (begin
    (let ((offset-contribution (default-to u0 (map-get? participant-offsets tx-sender))))
      (asserts! (> offset-contribution u0) err-no-offset-contributions)
      
      (let ((total-offsets (var-get total-carbon-offsets))
            (base-credit-rewards (* (var-get credit-valuation) offset-contribution))
            (contribution-ratio (/ (* offset-contribution u100000) total-offsets)))
        
        (let ((final-credit-rewards (/ (* contribution-ratio base-credit-rewards) u100000)))
          (map-delete participant-offsets tx-sender)
          (map-delete offset-categories tx-sender)
          (var-set total-carbon-offsets (- (var-get total-carbon-offsets) offset-contribution))
          (ok (+ offset-contribution final-credit-rewards)))))))

;; Read-only functions
(define-read-only (get-participant-offsets (participant principal))
  (default-to u0 (map-get? participant-offsets participant)))

(define-read-only (get-offset-category (participant principal))
  (map-get? offset-categories participant))

(define-read-only (get-total-carbon-offsets)
  (var-get total-carbon-offsets))

(define-read-only (is-offset-type-approved (offset-type (string-utf8 64)))
  (default-to false (map-get? approved-offset-types offset-type)))