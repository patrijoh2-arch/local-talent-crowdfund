;; title: talent-crowdfund
;; version: 1.0.0
;; summary: Goal-based crowdfunding for creators with transparent pro-rata revenue sharing
;; description: Single-contract system; no cross-contract calls, no traits. Fans back creators, creators share a portion of later revenue with backers.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; CONSTANTS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-NOT-AUTHORIZED u100)
(define-constant ERR-CAMPAIGN-NOT-FOUND u101)
(define-constant ERR-CAMPAIGN-INACTIVE u102)
(define-constant ERR-CAMPAIGN-ACTIVE u103)
(define-constant ERR-DEADLINE-PAST u104)
(define-constant ERR-DEADLINE-NOT-REACHED u105)
(define-constant ERR-INVALID-BPS u106)
(define-constant ERR-NONZERO-REQUIRED u107)
(define-constant ERR-ALREADY-FINALIZED u108)
(define-constant ERR-NOT-SUCCEEDED u109)
(define-constant ERR-NOT-FAILED u110)
(define-constant ERR-PLEDGES-ALREADY-WITHDRAWN u111)
(define-constant ERR-NO-CONTRIBUTION u112)
(define-constant ERR-NOTHING-TO-CLAIM u113)
(define-constant ERR-TRANSFER-FAILED u114)
(define-constant ERR-CAMPAIGN-CLOSED u115)

(define-constant MAX-BPS u10000)       ;; 100% in basis points
(define-constant SCALE u1000000)       ;; for precision in reward-per-unit math

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; DATA VARIABLES AND MAPS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var next-campaign-id uint u1)

(define-map campaigns
  { id: uint }
  { creator: principal,
    goal: uint,
    deadline: uint,
    bps: uint,
    total-pledged: uint,
    active: bool,
    succeeded: bool,
    pledges-withdrawn: bool,
    acc-per-unit: uint,            ;; scaled by SCALE
    creator-pool-balance: uint,    ;; revenue remainder available to creator
    total-revenue-in: uint         ;; total revenue deposited by creator
  }
)

(define-map contributions
  { id: uint, backer: principal }
  { amount: uint,
    reward-debt: uint              ;; amount * acc-per-unit at last update
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; HELPERS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (contract-principal) (ok (as-contract tx-sender)))


(define-private (assert-bps (bps uint))
  (if (<= u0 bps)
      (if (<= bps MAX-BPS)
          (ok true)
          (err ERR-INVALID-BPS))
      (err ERR-INVALID-BPS))
)

(define-private (unwrap-campaign (id uint))
  (let ((c (map-get? campaigns { id: id })))
    (match c
      campaign (ok campaign)
      (err ERR-CAMPAIGN-NOT-FOUND)
    )
  )
)

(define-private (is-creator (who principal) (c {creator: principal}))
  (is-eq who (get creator c))
)

(define-read-only (get-pending-internal (id uint) (who principal))
  (let (
        (c (map-get? campaigns { id: id }))
        (con (map-get? contributions { id: id, backer: who }))
      )
    (match c
      campaign
        (let ((acc (get acc-per-unit campaign)))
          (match con
            userc
              (let (
                    (amt (get amount userc))
                    (debt (get reward-debt userc))
                    (pending-scaled (- (* amt acc) debt))
                   )
                (ok (/ pending-scaled SCALE))
              )
            (ok u0)
          )
        )
      (err ERR-CAMPAIGN-NOT-FOUND)
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; PUBLIC FUNCTIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Create a new campaign. Returns its id.
(define-public (create-campaign (goal uint) (deadline uint) (bps uint))
  (if (not (> goal u0))
      (err ERR-NONZERO-REQUIRED)
      (if (not (> deadline u0))
          (err ERR-DEADLINE-PAST)
          (match (assert-bps bps)
            okb
              (let ((id (var-get next-campaign-id)))
                (map-set campaigns { id: id }
                  {
                    creator: tx-sender,
                    goal: goal,
                    deadline: deadline,
                    bps: bps,
                    total-pledged: u0,
                    active: true,
                    succeeded: false,
                    pledges-withdrawn: false,
                    acc-per-unit: u0,
                    creator-pool-balance: u0,
                    total-revenue-in: u0
                  }
                )
                (var-set next-campaign-id (+ id u1))
                (ok id)
              )
            errcode (err errcode)
          )
      )
  )
)

;; Contribute STX to a campaign. The amount is transferred into the contract.
(define-public (contribute (id uint) (amount uint))
  (if (not (> amount u0))
      (err ERR-NONZERO-REQUIRED)
      (let ((mc (map-get? campaigns { id: id })))
        (match mc
          c
            (if (not (get active c))
                (err ERR-CAMPAIGN-CLOSED)
                (let ((acc (get acc-per-unit c))
                      (key { id: id, backer: tx-sender })
                      (prev (map-get? contributions key)))
                  (match (stx-transfer? amount tx-sender (as-contract tx-sender))
                    okv
                      (begin
                        (match prev
                          u (let ((new-amount (+ (get amount u) amount)))
                               (map-set contributions key { amount: new-amount, reward-debt: (* new-amount acc) }))
                          (map-set contributions key { amount: amount, reward-debt: (* amount acc) })
                        )
                        (map-set campaigns { id: id }
                          { creator: (get creator c),
                            goal: (get goal c),
                            deadline: (get deadline c),
                            bps: (get bps c),
                            total-pledged: (+ (get total-pledged c) amount),
                            active: (get active c),
                            succeeded: (get succeeded c),
                            pledges-withdrawn: (get pledges-withdrawn c),
                            acc-per-unit: (get acc-per-unit c),
                            creator-pool-balance: (get creator-pool-balance c),
                            total-revenue-in: (get total-revenue-in c)
                          }
                        )
                        (ok amount)
                      )
                    errcode (err ERR-TRANSFER-FAILED)
                  )
                )
            )
          (err ERR-CAMPAIGN-NOT-FOUND)
        )
      )
  )
)

;; Finalize a campaign after the deadline. Anyone may call.
(define-public (finalize (id uint))
  (let ((mc (map-get? campaigns { id: id })))
    (match mc
      c
        (if (not (get active c))
            (err ERR-ALREADY-FINALIZED)
            (let ((succeeded (>= (get total-pledged c) (get goal c))))
              (map-set campaigns { id: id }
                { creator: (get creator c),
                  goal: (get goal c),
                  deadline: (get deadline c),
                  bps: (get bps c),
                  total-pledged: (get total-pledged c),
                  active: false,
                  succeeded: succeeded,
                  pledges-withdrawn: (get pledges-withdrawn c),
                  acc-per-unit: (get acc-per-unit c),
                  creator-pool-balance: (get creator-pool-balance c),
                  total-revenue-in: (get total-revenue-in c)
                }
              )
              (ok succeeded)
            )
        )
      (err ERR-CAMPAIGN-NOT-FOUND)
    )
  )
)

;; Creator withdraws the pledged funds once, only if succeeded.
(define-public (withdraw-pledges (id uint))
  (let ((mc (map-get? campaigns { id: id })))
    (match mc
      c
        (if (not (is-eq tx-sender (get creator c)))
            (err ERR-NOT-AUTHORIZED)
            (if (get active c)
                (err ERR-CAMPAIGN-ACTIVE)
                (if (not (get succeeded c))
                    (err ERR-NOT-SUCCEEDED)
                    (if (get pledges-withdrawn c)
                        (err ERR-PLEDGES-ALREADY-WITHDRAWN)
                        (let ((amt (get total-pledged c)))
                          (map-set campaigns { id: id }
                            { creator: (get creator c),
                              goal: (get goal c),
                              deadline: (get deadline c),
                              bps: (get bps c),
                              total-pledged: (get total-pledged c),
                              active: (get active c),
                              succeeded: (get succeeded c),
                              pledges-withdrawn: true,
                              acc-per-unit: (get acc-per-unit c),
                              creator-pool-balance: (get creator-pool-balance c),
                              total-revenue-in: (get total-revenue-in c)
                            }
                          )
                          (match (as-contract (stx-transfer? amt tx-sender (get creator c)))
                            okv (ok true)
                            errcode (err ERR-TRANSFER-FAILED)
                          )
                        )
                    )
                )
            )
        )
      (err ERR-CAMPAIGN-NOT-FOUND)
    )
  )
)

;; Backer refunds if campaign failed (after finalize).
(define-public (refund (id uint))
  (let ((mc (map-get? campaigns { id: id })))
    (match mc
      c
        (if (get active c)
            (err ERR-CAMPAIGN-ACTIVE)
            (if (get succeeded c)
                (err ERR-NOT-FAILED)
                (let ((key { id: id, backer: tx-sender })
                      (con (map-get? contributions key)))
                  (match con
                    u
                      (let ((amt (get amount u)))
                        (if (not (> amt u0))
                            (err ERR-NO-CONTRIBUTION)
                            (begin
                              (map-set contributions key { amount: u0, reward-debt: u0 })
                              (map-set campaigns { id: id }
                                { creator: (get creator c),
                                  goal: (get goal c),
                                  deadline: (get deadline c),
                                  bps: (get bps c),
                                  total-pledged: (- (get total-pledged c) amt),
                                  active: (get active c),
                                  succeeded: (get succeeded c),
                                  pledges-withdrawn: (get pledges-withdrawn c),
                                  acc-per-unit: (get acc-per-unit c),
                                  creator-pool-balance: (get creator-pool-balance c),
                                  total-revenue-in: (get total-revenue-in c)
                                }
                              )
                              (match (as-contract (stx-transfer? amt tx-sender tx-sender))
                                okv (ok amt)
                                errcode (err ERR-TRANSFER-FAILED)
                              )
                            )
                        )
                      )
                    (err ERR-NO-CONTRIBUTION)
                  )
                )
            )
        )
      (err ERR-CAMPAIGN-NOT-FOUND)
    )
  )
)

;; Creator deposits revenue; a fixed bps becomes the backer pool.
(define-public (deposit-revenue (id uint) (amount uint))
  (if (not (> amount u0))
      (err ERR-NONZERO-REQUIRED)
      (let ((mc (map-get? campaigns { id: id })))
        (match mc
          c
            (if (not (is-eq tx-sender (get creator c)))
                (err ERR-NOT-AUTHORIZED)
                (if (get active c)
                    (err ERR-CAMPAIGN-ACTIVE)
                    (if (not (get succeeded c))
                        (err ERR-NOT-SUCCEEDED)
                        (if (not (> (get total-pledged c) u0))
                            (err ERR-NONZERO-REQUIRED)
                            (match (stx-transfer? amount tx-sender (as-contract tx-sender))
                              okv
                                (let ((pool (/ (* amount (get bps c)) MAX-BPS))
                                      (delta (/ (* (/ (* amount (get bps c)) MAX-BPS) SCALE) (get total-pledged c)))
                                      (creator-rem (- amount (/ (* amount (get bps c)) MAX-BPS)))
                                      (new-acc (+ (get acc-per-unit c) delta))
                                      (new-creator-bal (+ (get creator-pool-balance c) creator-rem))
                                      (new-rev (+ (get total-revenue-in c) amount)))
                                  (map-set campaigns { id: id }
                                    { creator: (get creator c),
                                      goal: (get goal c),
                                      deadline: (get deadline c),
                                      bps: (get bps c),
                                      total-pledged: (get total-pledged c),
                                      active: (get active c),
                                      succeeded: (get succeeded c),
                                      pledges-withdrawn: (get pledges-withdrawn c),
                                      acc-per-unit: new-acc,
                                      creator-pool-balance: new-creator-bal,
                                      total-revenue-in: new-rev
                                    }
                                  )
                                  (ok true)
                                )
                              errcode (err ERR-TRANSFER-FAILED)
                            )
                        )
                    )
                )
            )
          (err ERR-CAMPAIGN-NOT-FOUND)
        )
      )
  )
)

;; Backer claims their pending rewards.
(define-public (claim-rewards (id uint))
  (let ((mc (map-get? campaigns { id: id })))
    (match mc
      c
        (if (not (get succeeded c))
            (err ERR-NOT-SUCCEEDED)
            (let ((key { id: id, backer: tx-sender })
                  (con (map-get? contributions key)))
              (match con
                u
                  (let ((amt (get amount u))
                        (debt (get reward-debt u))
                        (acc (get acc-per-unit c))
                        (pending (/ (- (* amt acc) debt) SCALE)))
                    (if (not (> pending u0))
                        (err ERR-NOTHING-TO-CLAIM)
                        (begin
                          (map-set contributions key { amount: amt, reward-debt: (* amt acc) })
                          (match (as-contract (stx-transfer? pending tx-sender tx-sender))
                            okv (ok pending)
                            errcode (err ERR-TRANSFER-FAILED)
                          )
                        )
                    )
                  )
                (err ERR-NO-CONTRIBUTION)
              )
            )
        )
      (err ERR-CAMPAIGN-NOT-FOUND)
    )
  )
)

;; Creator withdraws the non-backers remainder from deposited revenue.
(define-public (withdraw-creator-revenue (id uint))
  (let ((mc (map-get? campaigns { id: id })))
    (match mc
      c
        (if (not (is-eq tx-sender (get creator c)))
            (err ERR-NOT-AUTHORIZED)
            (if (not (get succeeded c))
                (err ERR-NOT-SUCCEEDED)
                (let ((amt (get creator-pool-balance c)))
                  (if (not (> amt u0))
                      (err ERR-NONZERO-REQUIRED)
                      (begin
                        (map-set campaigns { id: id }
                          { creator: (get creator c),
                            goal: (get goal c),
                            deadline: (get deadline c),
                            bps: (get bps c),
                            total-pledged: (get total-pledged c),
                            active: (get active c),
                            succeeded: (get succeeded c),
                            pledges-withdrawn: (get pledges-withdrawn c),
                            acc-per-unit: (get acc-per-unit c),
                            creator-pool-balance: u0,
                            total-revenue-in: (get total-revenue-in c)
                          }
                        )
                        (match (as-contract (stx-transfer? amt tx-sender (get creator c)))
                          okv (ok true)
                          errcode (err ERR-TRANSFER-FAILED)
                        )
                      )
                  )
                )
            )
        )
      (err ERR-CAMPAIGN-NOT-FOUND)
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; READ-ONLY FUNCTIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-campaign (id uint))
  (let ((c (map-get? campaigns { id: id })))
    (match c
      data (some data)
      none
    )
  )
)

(define-read-only (get-contribution (id uint) (who principal))
  (let ((c (map-get? contributions { id: id, backer: who })))
    (match c
      data (ok (get amount data))
      (ok u0)
    )
  )
)

(define-read-only (get-pending (id uint) (who principal))
  (get-pending-internal id who)
)

(define-read-only (is-active (id uint))
  (let ((c (map-get? campaigns { id: id })))
    (match c
      data (ok (get active data))
      (err ERR-CAMPAIGN-NOT-FOUND)
    )
  )
)

(define-read-only (has-succeeded (id uint))
  (let ((c (map-get? campaigns { id: id })))
    (match c
      data (ok (get succeeded data))
      (err ERR-CAMPAIGN-NOT-FOUND)
    )
  )
)

(define-read-only (stats (id uint))
  (let ((c (map-get? campaigns { id: id })))
    (match c
      data (ok {
        goal: (get goal data),
        pledged: (get total-pledged data),
        deadline: (get deadline data),
        bps: (get bps data),
        succeeded: (get succeeded data),
        active: (get active data),
        acc-per-unit: (get acc-per-unit data),
        creator-pool-balance: (get creator-pool-balance data),
        total-revenue-in: (get total-revenue-in data)
      })
      (err ERR-CAMPAIGN-NOT-FOUND)
    )
  )
)
