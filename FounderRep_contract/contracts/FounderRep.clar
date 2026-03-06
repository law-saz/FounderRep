;; FounderRep
;; Founder track record with venture success rates, capital efficiency,
;; and ecosystem contribution scoring on the Stacks blockchain.

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-AUTHORIZED        (err u100))
(define-constant ERR-ALREADY-REGISTERED   (err u101))
(define-constant ERR-NOT-FOUND            (err u102))
(define-constant ERR-INVALID-PARAM        (err u103))
(define-constant ERR-VENTURE-NOT-FOUND    (err u104))
(define-constant ERR-ALREADY-EXISTS       (err u105))
(define-constant ERR-NOT-VERIFIER         (err u106))
(define-constant ERR-VENTURE-CLOSED       (err u107))
(define-constant ERR-SELF-REVIEW          (err u108))
(define-constant ERR-ALREADY-REVIEWED     (err u109))

;; Venture status codes
(define-constant STATUS-ACTIVE     u1)
(define-constant STATUS-EXITED     u2)   ;; successful exit (acquisition / IPO)
(define-constant STATUS-FAILED     u3)   ;; shut down / wound down
(define-constant STATUS-ACQUIRED   u4)   ;; subset of exit - acquired

;; Score weight denominators (basis points, sum = 10 000)
(define-constant WEIGHT-SUCCESS-RATE    u4000)  ;; 40 %
(define-constant WEIGHT-CAP-EFFICIENCY  u3000)  ;; 30 %
(define-constant WEIGHT-ECOSYSTEM       u3000)  ;; 30 %

;; Scaling constants
(define-constant SCORE-SCALE    u100)   ;; scores stored * 100 for 2-decimal precision
(define-constant MAX-SCORE      u10000) ;; 100.00 scaled

;; ============================================================
;; DATA MAPS & VARS
;; ============================================================

;; Global counters
(define-data-var founder-count  uint u0)
(define-data-var venture-count  uint u0)

;; Approved verifiers (oracles / admins that can attest venture outcomes)
(define-map verifiers
  { verifier: principal }
  { active: bool, name: (string-ascii 64) }
)

;; ---- Founder profile ----------------------------------------
(define-map founders
  { founder: principal }
  {
    founder-id:        uint,
    name:              (string-ascii 64),
    bio:               (string-utf8 256),
    registered-at:     uint,          ;; block height
    ;; Venture stats
    total-ventures:    uint,
    active-ventures:   uint,
    exited-ventures:   uint,
    failed-ventures:   uint,
    ;; Capital stats (in micro-STX, i.e. 1 STX = 1 000 000 uSTX)
    total-raised:      uint,
    total-returned:    uint,          ;; capital returned to investors
    ;; Ecosystem
    contributions:     uint,          ;; number of accepted ecosystem contributions
    mentees:           uint,          ;; founders mentored
    ;; Composite score (0-10000 == 0.00-100.00)
    composite-score:   uint,
    ;; Governance
    is-verified:       bool
  }
)

;; Lookup founder id to principal
(define-map founder-id-to-principal
  { founder-id: uint }
  { founder: principal }
)

;; ---- Venture record -----------------------------------------
(define-map ventures
  { venture-id: uint }
  {
    founder:          principal,
    name:             (string-ascii 64),
    description:      (string-utf8 512),
    sector:           (string-ascii 32),
    started-at:       uint,           ;; block height
    closed-at:        uint,           ;; block height (0 = still open)
    status:           uint,           ;; STATUS-* constant
    capital-raised:   uint,           ;; uSTX
    capital-returned: uint,           ;; uSTX
    verified-by:      (optional principal),
    is-verified:      bool
  }
)

;; Maps (founder, index) to venture-id for enumeration
(define-map founder-ventures
  { founder: principal, index: uint }
  { venture-id: uint }
)

;; Founder venture count for enumeration
(define-map founder-venture-count
  { founder: principal }
  { count: uint }
)

;; ---- Ecosystem contributions --------------------------------
(define-data-var contribution-count uint u0)

(define-map contributions
  { contribution-id: uint }
  {
    contributor:   principal,
    title:         (string-ascii 128),
    category:      (string-ascii 32),  ;; e.g. "open-source", "mentorship", "grant", "event"
    detail:        (string-utf8 512),
    submitted-at:  uint,
    verified-by:   (optional principal),
    is-verified:   bool,
    points:        uint                ;; awarded by verifier, 1-100
  }
)

;; ---- Peer reviews -------------------------------------------
(define-data-var review-count uint u0)

(define-map reviews
  { review-id: uint }
  {
    reviewer:     principal,
    reviewee:     principal,
    venture-id:   (optional uint),
    rating:       uint,              ;; 1-100
    comment:      (string-utf8 256),
    submitted-at: uint,
    is-verified:  bool
  }
)

;; Prevent duplicate review per (reviewer, reviewee) pair
(define-map has-reviewed
  { reviewer: principal, reviewee: principal }
  { review-id: uint }
)

;; ---- Aggregate ecosystem score per founder ------------------
(define-map ecosystem-scores
  { founder: principal }
  {
    contribution-points: uint,   ;; sum of awarded points from contributions
    review-score:        uint,   ;; running average review rating * SCORE-SCALE
    review-count:        uint
  }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (is-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-active-verifier (addr principal))
  (match (map-get? verifiers { verifier: addr })
    entry (get active entry)
    false
  )
)

;; Safe division returning 0 on divide-by-zero
(define-private (safe-div (num uint) (den uint))
  (if (is-eq den u0) u0 (/ num den))
)

;; Clamp a uint to [0, MAX-SCORE]
(define-private (clamp-score (v uint))
  (if (> v MAX-SCORE) MAX-SCORE v)
)

;; Calculate success-rate score component (0-10000)
;; success-rate = exited / (exited + failed) - active ventures excluded
(define-private (calc-success-score (exited uint) (failed uint))
  (let ((closed (+ exited failed)))
    (if (is-eq closed u0)
      u5000  ;; neutral score when no history
      (clamp-score (safe-div (* exited MAX-SCORE) closed))
    )
  )
)

;; Capital efficiency score: return multiple (returned / raised), capped at 10x
;; mapped to 0-10000
(define-private (calc-cap-efficiency-score (raised uint) (returned uint))
  (if (is-eq raised u0)
    u5000  ;; neutral when no capital history
    (let (
      (multiple-bp (safe-div (* returned u10000) raised)) ;; e.g. 2x = 20000
      ;; cap at 10x = 100000 bp then map linearly to MAX-SCORE
      (capped (if (> multiple-bp u100000) u100000 multiple-bp))
    )
      (clamp-score (safe-div (* capped MAX-SCORE) u100000))
    )
  )
)

;; Ecosystem score: blend of contribution points + peer review average
;; contribution-points capped at 10000, review-score already 0-10000
(define-private (calc-ecosystem-score (contribution-pts uint) (review-score uint) (rev-count uint))
  (let (
    (capped-contrib (if (> contribution-pts u10000) u10000 contribution-pts))
    ;; weight 50% each component
    (contrib-part (/ (* capped-contrib u5000) u10000))
    (review-part  (if (is-eq rev-count u0)
                    u2500  ;; half of weight as neutral if no reviews
                    (/ (* review-score u5000) u10000)))
  )
    (clamp-score (+ contrib-part review-part))
  )
)

;; Compute weighted composite score from the three sub-scores
(define-private (calc-composite (success-s uint) (cap-eff-s uint) (eco-s uint))
  (clamp-score
    (+
      (/ (* success-s  WEIGHT-SUCCESS-RATE)   u10000)
      (/ (* cap-eff-s  WEIGHT-CAP-EFFICIENCY) u10000)
      (/ (* eco-s      WEIGHT-ECOSYSTEM)      u10000)
    )
  )
)

;; Recompute and persist the composite score for a founder
(define-private (refresh-composite-score (founder principal))
  (match (map-get? founders { founder: founder })
    profile
      (let (
        (eco-data (default-to
                    { contribution-points: u0, review-score: u0, review-count: u0 }
                    (map-get? ecosystem-scores { founder: founder })))
        (success-s  (calc-success-score
                      (get exited-ventures profile)
                      (get failed-ventures  profile)))
        (cap-eff-s  (calc-cap-efficiency-score
                      (get total-raised   profile)
                      (get total-returned profile)))
        (eco-s      (calc-ecosystem-score
                      (get contribution-points eco-data)
                      (get review-score        eco-data)
                      (get review-count        eco-data)))
        (composite  (calc-composite success-s cap-eff-s eco-s))
      )
        (map-set founders { founder: founder }
          (merge profile { composite-score: composite }))
        composite
      )
    u0  ;; founder not found - return 0
  )
)

;; ============================================================
;; ADMIN: VERIFIER MANAGEMENT
;; ============================================================

(define-public (add-verifier (addr principal) (name (string-ascii 64)))
  (begin
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-active-verifier addr)) ERR-ALREADY-EXISTS)
    (map-set verifiers { verifier: addr } { active: true, name: name })
    (ok true)
  )
)

(define-public (remove-verifier (addr principal))
  (begin
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (map-set verifiers { verifier: addr }
      (merge (unwrap! (map-get? verifiers { verifier: addr }) ERR-NOT-FOUND)
             { active: false }))
    (ok true)
  )
)

;; ============================================================
;; FOUNDER REGISTRATION
;; ============================================================

(define-public (register-founder
    (name (string-ascii 64))
    (bio  (string-utf8 256)))
  (begin
    (asserts! (is-none (map-get? founders { founder: tx-sender })) ERR-ALREADY-REGISTERED)
    (asserts! (> (len name) u0) ERR-INVALID-PARAM)
    (let ((new-id (+ (var-get founder-count) u1)))
      (var-set founder-count new-id)
      (map-set founders { founder: tx-sender }
        {
          founder-id:       new-id,
          name:             name,
          bio:              bio,
          registered-at:    stacks-block-height,
          total-ventures:   u0,
          active-ventures:  u0,
          exited-ventures:  u0,
          failed-ventures:  u0,
          total-raised:     u0,
          total-returned:   u0,
          contributions:    u0,
          mentees:          u0,
          composite-score:  u5000,  ;; start at 50.00 (neutral)
          is-verified:      false
        }
      )
      (map-set founder-id-to-principal { founder-id: new-id } { founder: tx-sender })
      (map-set founder-venture-count   { founder: tx-sender } { count: u0 })
      (map-set ecosystem-scores { founder: tx-sender }
        { contribution-points: u0, review-score: u0, review-count: u0 })
      (ok new-id)
    )
  )
)

(define-public (update-profile
    (name (string-ascii 64))
    (bio  (string-utf8 256)))
  (let ((profile (unwrap! (map-get? founders { founder: tx-sender }) ERR-NOT-FOUND)))
    (asserts! (> (len name) u0) ERR-INVALID-PARAM)
    (map-set founders { founder: tx-sender }
      (merge profile { name: name, bio: bio }))
    (ok true)
  )
)

;; Verifier can flag a founder profile as on-chain verified
(define-public (verify-founder (founder principal))
  (begin
    (asserts! (is-active-verifier tx-sender) ERR-NOT-VERIFIER)
    (let ((profile (unwrap! (map-get? founders { founder: founder }) ERR-NOT-FOUND)))
      (map-set founders { founder: founder }
        (merge profile { is-verified: true }))
      (ok true)
    )
  )
)

;; ============================================================
;; VENTURE MANAGEMENT
;; ============================================================

(define-public (add-venture
    (name           (string-ascii 64))
    (description    (string-utf8 512))
    (sector         (string-ascii 32))
    (capital-raised uint))
  (begin
    (asserts! (is-some (map-get? founders { founder: tx-sender })) ERR-NOT-FOUND)
    (asserts! (> (len name) u0) ERR-INVALID-PARAM)
    (let (
      (new-id   (+ (var-get venture-count) u1))
      (profile  (unwrap! (map-get? founders { founder: tx-sender }) ERR-NOT-FOUND))
      (vc-count (get count (default-to { count: u0 }
                   (map-get? founder-venture-count { founder: tx-sender }))))
    )
      (var-set venture-count new-id)
      (map-set ventures { venture-id: new-id }
        {
          founder:          tx-sender,
          name:             name,
          description:      description,
          sector:           sector,
          started-at:       stacks-block-height,
          closed-at:        u0,
          status:           STATUS-ACTIVE,
          capital-raised:   capital-raised,
          capital-returned: u0,
          verified-by:      none,
          is-verified:      false
        }
      )
      ;; Update founder aggregate capital & venture count
      (map-set founders { founder: tx-sender }
        (merge profile
          {
            total-ventures:  (+ (get total-ventures  profile) u1),
            active-ventures: (+ (get active-ventures profile) u1),
            total-raised:    (+ (get total-raised    profile) capital-raised)
          }
        )
      )
      ;; Track this venture in the founder's enumeration index
      (map-set founder-ventures
        { founder: tx-sender, index: vc-count }
        { venture-id: new-id })
      (map-set founder-venture-count
        { founder: tx-sender }
        { count: (+ vc-count u1) })
      (refresh-composite-score tx-sender)
      (ok new-id)
    )
  )
)

;; Only a verifier can close / update a venture's outcome
(define-public (close-venture
    (venture-id       uint)
    (status           uint)    ;; STATUS-EXITED | STATUS-FAILED | STATUS-ACQUIRED
    (capital-returned uint))
  (begin
    (asserts! (is-active-verifier tx-sender) ERR-NOT-VERIFIER)
    (asserts! (or (is-eq status STATUS-EXITED)
                  (or (is-eq status STATUS-FAILED)
                      (is-eq status STATUS-ACQUIRED)))
              ERR-INVALID-PARAM)
    (let (
      (venture (unwrap! (map-get? ventures { venture-id: venture-id }) ERR-VENTURE-NOT-FOUND))
      (founder (get founder venture))
      (profile (unwrap! (map-get? founders { founder: founder }) ERR-NOT-FOUND))
    )
      (asserts! (is-eq (get status venture) STATUS-ACTIVE) ERR-VENTURE-CLOSED)
      ;; Update venture record
      (map-set ventures { venture-id: venture-id }
        (merge venture
          {
            closed-at:        stacks-block-height,
            status:           status,
            capital-returned: capital-returned,
            verified-by:      (some tx-sender),
            is-verified:      true
          }
        )
      )
      ;; Update founder stats
      (let (
        (new-exited (if (or (is-eq status STATUS-EXITED) (is-eq status STATUS-ACQUIRED))
                      (+ (get exited-ventures profile) u1)
                      (get exited-ventures profile)))
        (new-failed (if (is-eq status STATUS-FAILED)
                      (+ (get failed-ventures profile) u1)
                      (get failed-ventures profile)))
      )
        (map-set founders { founder: founder }
          (merge profile
            {
              active-ventures:  (if (> (get active-ventures profile) u0)
                                  (- (get active-ventures profile) u1)
                                  u0),
              exited-ventures:  new-exited,
              failed-ventures:  new-failed,
              total-returned:   (+ (get total-returned profile) capital-returned)
            }
          )
        )
      )
      (refresh-composite-score founder)
      (ok true)
    )
  )
)

;; ============================================================
;; ECOSYSTEM CONTRIBUTIONS
;; ============================================================

(define-public (submit-contribution
    (title    (string-ascii 128))
    (category (string-ascii 32))
    (detail   (string-utf8 512)))
  (begin
    (asserts! (is-some (map-get? founders { founder: tx-sender })) ERR-NOT-FOUND)
    (asserts! (> (len title) u0) ERR-INVALID-PARAM)
    (let ((new-id (+ (var-get contribution-count) u1)))
      (var-set contribution-count new-id)
      (map-set contributions { contribution-id: new-id }
        {
          contributor:  tx-sender,
          title:        title,
          category:     category,
          detail:       detail,
          submitted-at: stacks-block-height,
          verified-by:  none,
          is-verified:  false,
          points:       u0
        }
      )
      (ok new-id)
    )
  )
)

;; Verifier accepts a contribution and awards points (1-100)
(define-public (verify-contribution (contribution-id uint) (points uint))
  (begin
    (asserts! (is-active-verifier tx-sender) ERR-NOT-VERIFIER)
    (asserts! (and (>= points u1) (<= points u100)) ERR-INVALID-PARAM)
    (let (
      (contrib     (unwrap! (map-get? contributions { contribution-id: contribution-id }) ERR-NOT-FOUND))
      (contributor (get contributor contrib))
      (profile     (unwrap! (map-get? founders { founder: contributor }) ERR-NOT-FOUND))
      (eco-data    (default-to
                     { contribution-points: u0, review-score: u0, review-count: u0 }
                     (map-get? ecosystem-scores { founder: contributor })))
    )
      ;; Mark contribution verified
      (map-set contributions { contribution-id: contribution-id }
        (merge contrib
          { is-verified: true, verified-by: (some tx-sender), points: points }))
      ;; Update ecosystem score data
      (map-set ecosystem-scores { founder: contributor }
        (merge eco-data
          { contribution-points: (+ (get contribution-points eco-data) points) }))
      ;; Increment founder contribution counter
      (map-set founders { founder: contributor }
        (merge profile { contributions: (+ (get contributions profile) u1) }))
      (refresh-composite-score contributor)
      (ok true)
    )
  )
)

;; Record a mentorship relationship (verifier attests)
(define-public (record-mentorship (mentor principal) (mentee principal))
  (begin
    (asserts! (is-active-verifier tx-sender) ERR-NOT-VERIFIER)
    (asserts! (is-some (map-get? founders { founder: mentor })) ERR-NOT-FOUND)
    (asserts! (is-some (map-get? founders { founder: mentee })) ERR-NOT-FOUND)
    (asserts! (not (is-eq mentor mentee)) ERR-INVALID-PARAM)
    (let (
      (profile  (unwrap! (map-get? founders { founder: mentor }) ERR-NOT-FOUND))
      (eco-data (default-to
                  { contribution-points: u0, review-score: u0, review-count: u0 }
                  (map-get? ecosystem-scores { founder: mentor })))
    )
      (map-set founders { founder: mentor }
        (merge profile { mentees: (+ (get mentees profile) u1) }))
      ;; Award 10 ecosystem points per recorded mentorship
      (map-set ecosystem-scores { founder: mentor }
        (merge eco-data
          { contribution-points: (+ (get contribution-points eco-data) u10) }))
      (refresh-composite-score mentor)
      (ok true)
    )
  )
)

;; ============================================================
;; PEER REVIEWS
;; ============================================================

(define-public (submit-review
    (reviewee   principal)
    (venture-id (optional uint))
    (rating     uint)
    (comment    (string-utf8 256)))
  (begin
    (asserts! (is-some (map-get? founders { founder: tx-sender })) ERR-NOT-FOUND)
    (asserts! (is-some (map-get? founders { founder: reviewee  })) ERR-NOT-FOUND)
    (asserts! (not (is-eq tx-sender reviewee)) ERR-SELF-REVIEW)
    (asserts! (is-none (map-get? has-reviewed { reviewer: tx-sender, reviewee: reviewee }))
              ERR-ALREADY-REVIEWED)
    (asserts! (and (>= rating u1) (<= rating u100)) ERR-INVALID-PARAM)
    (let ((new-id (+ (var-get review-count) u1)))
      (var-set review-count new-id)
      (map-set reviews { review-id: new-id }
        {
          reviewer:     tx-sender,
          reviewee:     reviewee,
          venture-id:   venture-id,
          rating:       rating,
          comment:      comment,
          submitted-at: stacks-block-height,
          is-verified:  false
        }
      )
      (map-set has-reviewed
        { reviewer: tx-sender, reviewee: reviewee }
        { review-id: new-id })
      ;; Update running average review score for the reviewee
      (let (
        (eco-data    (default-to
                       { contribution-points: u0, review-score: u0, review-count: u0 }
                       (map-get? ecosystem-scores { founder: reviewee })))
        (old-count   (get review-count  eco-data))
        (old-total   (* (get review-score eco-data) old-count))
        (new-count   (+ old-count u1))
        ;; scale rating to SCORE-SCALE range (rating 1-100 -> 100-10000)
        (scaled-rating (* rating SCORE-SCALE))
        (new-avg     (safe-div (+ old-total scaled-rating) new-count))
      )
        (map-set ecosystem-scores { founder: reviewee }
          (merge eco-data
            { review-score: new-avg, review-count: new-count }))
      )
      (refresh-composite-score reviewee)
      (ok new-id)
    )
  )
)

;; Verifier can flag a review as credible
(define-public (verify-review (review-id uint))
  (begin
    (asserts! (is-active-verifier tx-sender) ERR-NOT-VERIFIER)
    (let ((rev (unwrap! (map-get? reviews { review-id: review-id }) ERR-NOT-FOUND)))
      (map-set reviews { review-id: review-id }
        (merge rev { is-verified: true }))
      (ok true)
    )
  )
)

;; ============================================================
;; READ-ONLY QUERIES
;; ============================================================

(define-read-only (get-founder (founder principal))
  (map-get? founders { founder: founder })
)

(define-read-only (get-founder-by-id (founder-id uint))
  (match (map-get? founder-id-to-principal { founder-id: founder-id })
    entry (map-get? founders { founder: (get founder entry) })
    none
  )
)

(define-read-only (get-venture (venture-id uint))
  (map-get? ventures { venture-id: venture-id })
)

(define-read-only (get-contribution (contribution-id uint))
  (map-get? contributions { contribution-id: contribution-id })
)

(define-read-only (get-review (review-id uint))
  (map-get? reviews { review-id: review-id })
)

(define-read-only (get-ecosystem-scores (founder principal))
  (map-get? ecosystem-scores { founder: founder })
)

(define-read-only (get-founder-venture-at-index (founder principal) (index uint))
  (match (map-get? founder-ventures { founder: founder, index: index })
    entry (map-get? ventures { venture-id: (get venture-id entry) })
    none
  )
)

(define-read-only (get-founder-venture-count (founder principal))
  (default-to u0
    (get count (map-get? founder-venture-count { founder: founder })))
)

(define-read-only (get-composite-score (founder principal))
  (default-to u0
    (get composite-score (map-get? founders { founder: founder })))
)

;; Returns a full score breakdown tuple for transparency
(define-read-only (get-score-breakdown (founder principal))
  (match (map-get? founders { founder: founder })
    profile
      (let (
        (eco-data (default-to
                    { contribution-points: u0, review-score: u0, review-count: u0 }
                    (map-get? ecosystem-scores { founder: founder })))
        (success-s  (calc-success-score
                      (get exited-ventures profile)
                      (get failed-ventures  profile)))
        (cap-eff-s  (calc-cap-efficiency-score
                      (get total-raised   profile)
                      (get total-returned profile)))
        (eco-s      (calc-ecosystem-score
                      (get contribution-points eco-data)
                      (get review-score        eco-data)
                      (get review-count        eco-data)))
      )
        (some {
          success-rate-score:       success-s,
          capital-efficiency-score: cap-eff-s,
          ecosystem-score:          eco-s,
          composite-score:          (calc-composite success-s cap-eff-s eco-s),
          total-ventures:           (get total-ventures   profile),
          exited-ventures:          (get exited-ventures  profile),
          failed-ventures:          (get failed-ventures  profile),
          active-ventures:          (get active-ventures  profile),
          total-raised-ustx:        (get total-raised     profile),
          total-returned-ustx:      (get total-returned   profile),
          contributions:            (get contributions    profile),
          mentees:                  (get mentees          profile),
          review-count:             (get review-count     eco-data),
          is-verified:              (get is-verified      profile)
        })
      )
    none
  )
)

(define-read-only (get-total-founders)
  (var-get founder-count)
)

(define-read-only (get-total-ventures)
  (var-get venture-count)
)

(define-read-only (get-total-contributions)
  (var-get contribution-count)
)

(define-read-only (get-total-reviews)
  (var-get review-count)
)

(define-read-only (is-verifier (addr principal))
  (is-active-verifier addr)
)
