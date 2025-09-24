;; Mesa-Gov Quadratic Voting Escrow System
;; A revolutionary governance platform with time-weighted voting and reputation

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u101))
(define-constant ERR-VOTING-CLOSED (err u102))
(define-constant ERR-INSUFFICIENT-TOKENS (err u103))
(define-constant ERR-ALREADY-VOTED (err u104))
(define-constant ERR-INVALID-AMOUNT (err u105))

;; Data Variables
(define-data-var proposal-counter uint u0)
(define-data-var min-reputation-threshold uint u100)

;; Data Maps
(define-map proposals
  uint
  {
    title: (string-ascii 256),
    description: (string-ascii 1024),
    creator: principal,
    end-height: uint,
    votes-for: uint,
    votes-against: uint,
    total-tokens-for: uint,
    total-tokens-against: uint,
    executed: bool,
    proposal-type: (string-ascii 32) ;; "immediate", "strategic", "constitutional"
  }
)

(define-map votes
  {proposal-id: uint, voter: principal}
  {
    vote-type: bool, ;; true for yes, false for no
    token-amount: uint,
    vote-weight: uint,
    block-height: uint
  }
)

(define-map user-reputation
  principal
  {
    score: uint,
    contributions: uint,
    last-activity: uint,
    total-votes: uint
  }
)

(define-map token-escrow
  principal
  {
    escrowed-amount: uint,
    lock-height: uint
  }
)

(define-map delegations
  {delegator: principal, domain: (string-ascii 64)}
  {
    delegate: principal,
    active: bool
  }
)

;; Private Functions

;; Calculate quadratic voting weight
(define-private (calculate-vote-weight (token-amount uint))
  (let ((sqrt-amount (sqrti token-amount)))
    sqrt-amount
  )
)

;; Calculate reputation multiplier (1x to 3x based on reputation score)
(define-private (calculate-reputation-multiplier (reputation-score uint))
  (if (>= reputation-score u1000)
    u300 ;; 3x multiplier for high reputation
    (if (>= reputation-score u500)
      u200 ;; 2x multiplier for medium reputation
      u100 ;; 1x multiplier (base)
    )
  )
)

;; Update user reputation based on voting activity
(define-private (update-reputation (user principal))
  (let (
    (current-rep (default-to {score: u0, contributions: u0, last-activity: u0, total-votes: u0}
                            (map-get? user-reputation user)))
  )
    (map-set user-reputation user
      (merge current-rep {
        score: (+ (get score current-rep) u10),
        last-activity: block-height,
        total-votes: (+ (get total-votes current-rep) u1)
      })
    )
  )
)

;; Public Functions

;; Initialize user reputation
(define-public (initialize-reputation)
  (ok (map-set user-reputation tx-sender
    {
      score: u50,
      contributions: u0,
      last-activity: block-height,
      total-votes: u0
    }
  ))
)

;; Escrow tokens for governance participation
(define-public (escrow-tokens (amount uint) (lock-blocks uint))
  (begin
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    ;; In a real implementation, this would transfer tokens from user
    (ok (map-set token-escrow tx-sender
      {
        escrowed-amount: amount,
        lock-height: (+ block-height lock-blocks)
      }
    ))
  )
)

;; Create a new proposal
(define-public (create-proposal 
  (title (string-ascii 256)) 
  (description (string-ascii 1024))
  (voting-period uint)
  (proposal-type (string-ascii 32))
)
  (let (
    (proposal-id (+ (var-get proposal-counter) u1))
    (creator-rep (default-to {score: u0, contributions: u0, last-activity: u0, total-votes: u0}
                             (map-get? user-reputation tx-sender)))
  )
    ;; Check reputation requirement for strategic and constitutional proposals
    (asserts! 
      (or 
        (is-eq proposal-type "immediate")
        (>= (get score creator-rep) (var-get min-reputation-threshold))
      )
      ERR-UNAUTHORIZED
    )
    
    (map-set proposals proposal-id
      {
        title: title,
        description: description,
        creator: tx-sender,
        end-height: (+ block-height voting-period),
        votes-for: u0,
        votes-against: u0,
        total-tokens-for: u0,
        total-tokens-against: u0,
        executed: false,
        proposal-type: proposal-type
      }
    )
    (var-set proposal-counter proposal-id)
    (ok proposal-id)
  )
)

;; Cast a quadratic vote
(define-public (vote (proposal-id uint) (support bool) (token-amount uint))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
    (voter-rep (default-to {score: u0, contributions: u0, last-activity: u0, total-votes: u0}
                           (map-get? user-reputation tx-sender)))
    (base-weight (calculate-vote-weight token-amount))
    (rep-multiplier (calculate-reputation-multiplier (get score voter-rep)))
    (final-weight (/ (* base-weight rep-multiplier) u100))
    (vote-key {proposal-id: proposal-id, voter: tx-sender})
  )
    ;; Check if voting is still open
    (asserts! (< block-height (get end-height proposal)) ERR-VOTING-CLOSED)
    
    ;; Check if user hasn't voted yet
    (asserts! (is-none (map-get? votes vote-key)) ERR-ALREADY-VOTED)
    
    ;; Check token amount validity
    (asserts! (> token-amount u0) ERR-INVALID-AMOUNT)
    
    ;; Record the vote
    (map-set votes vote-key
      {
        vote-type: support,
        token-amount: token-amount,
        vote-weight: final-weight,
        block-height: block-height
      }
    )
    
    ;; Update proposal vote counts
    (map-set proposals proposal-id
      (if support
        (merge proposal {
          votes-for: (+ (get votes-for proposal) final-weight),
          total-tokens-for: (+ (get total-tokens-for proposal) token-amount)
        })
        (merge proposal {
          votes-against: (+ (get votes-against proposal) final-weight),
          total-tokens-against: (+ (get total-tokens-against proposal) token-amount)
        })
      )
    )
    
    ;; Update voter reputation
    (update-reputation tx-sender)
    
    (ok final-weight)
  )
)

;; Delegate voting power for specific domain
(define-public (delegate-vote (delegate principal) (domain (string-ascii 64)))
  (ok (map-set delegations 
    {delegator: tx-sender, domain: domain}
    {delegate: delegate, active: true}
  ))
)

;; Execute a passed proposal
(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
  )
    ;; Check if voting period has ended
    (asserts! (>= block-height (get end-height proposal)) ERR-VOTING-CLOSED)
    
    ;; Check if proposal hasn't been executed yet
    (asserts! (not (get executed proposal)) ERR-UNAUTHORIZED)
    
    ;; Check if proposal passed (more votes for than against)
    (asserts! (> (get votes-for proposal) (get votes-against proposal)) ERR-UNAUTHORIZED)
    
    ;; Mark as executed
    (map-set proposals proposal-id
      (merge proposal {executed: true})
    )
    
    (ok true)
  )
)

;; Read-only Functions

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

;; Get user reputation
(define-read-only (get-user-reputation (user principal))
  (map-get? user-reputation user)
)

;; Get user vote on specific proposal
(define-read-only (get-user-vote (proposal-id uint) (user principal))
  (map-get? votes {proposal-id: proposal-id, voter: user})
)

;; Get current proposal counter
(define-read-only (get-proposal-count)
  (var-get proposal-counter)
)

;; Check if user has active delegation for domain
(define-read-only (get-delegation (delegator principal) (domain (string-ascii 64)))
  (map-get? delegations {delegator: delegator, domain: domain})
)

;; Get escrowed tokens for user
(define-read-only (get-escrowed-tokens (user principal))
  (map-get? token-escrow user)
)
