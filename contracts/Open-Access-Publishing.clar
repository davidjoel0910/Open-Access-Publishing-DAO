(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PAPER_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_REVIEWED (err u102))
(define-constant ERR_INSUFFICIENT_BALANCE (err u103))
(define-constant ERR_INVALID_STATUS (err u104))
(define-constant ERR_NOT_REVIEWER (err u105))
(define-constant ERR_PAPER_ALREADY_EXISTS (err u106))
(define-constant ERR_INVALID_REVIEW_SCORE (err u107))

(define-constant PAPER_STATUS_SUBMITTED u1)
(define-constant PAPER_STATUS_UNDER_REVIEW u2)
(define-constant PAPER_STATUS_ACCEPTED u3)
(define-constant PAPER_STATUS_REJECTED u4)

(define-constant REVIEW_REWARD u1000)
(define-constant MIN_REVIEWS_REQUIRED u3)
(define-constant ACCEPTANCE_THRESHOLD u7)

(define-constant VIEW_REWARD u10)
(define-constant TRENDING_REWARD u25)
(define-constant TRENDING_THRESHOLD u50)
(define-constant VIEW_WINDOW_BLOCKS u144)

(define-constant ERR_INVALID_CITATIONS (err u108))
(define-constant ERR_SELF_CITATION (err u109))
(define-constant CITATION_REWARD u50)
(define-constant MAX_CITATIONS u20)

(define-constant SUBSCRIPTION_REWARD u100)
(define-constant MAX_SUBSCRIPTIONS u50)
(define-constant ERR_MAX_SUBSCRIPTIONS_REACHED (err u110))
(define-constant ERR_ALREADY_SUBSCRIBED (err u111))
(define-constant ERR_NOT_SUBSCRIBED (err u112))

(define-constant ERR_NOT_CO_AUTHOR (err u113))
(define-constant ERR_INVALID_SHARES (err u114))
(define-constant ERR_ALREADY_APPROVED (err u115))
(define-constant MAX_CO_AUTHORS u5)

(define-constant ERR_NOT_PAPER_AUTHOR (err u116))
(define-constant ERR_PAPER_NOT_ACCEPTED (err u117))
(define-constant ERR_VERSION_NOT_FOUND (err u118))
(define-constant AMENDMENT_REWARD u75)
(define-constant MAX_VERSIONS u10)

(define-fungible-token dao-token)

(define-non-fungible-token published-paper uint)

(define-data-var next-paper-id uint u1)
(define-data-var next-nft-id uint u1)
(define-data-var total-token-supply uint u0)

(define-map papers
  uint
  {
    author: principal,
    title: (string-ascii 256),
    abstract: (string-ascii 1024),
    ipfs-hash: (string-ascii 64),
    status: uint,
    submission-block: uint,
    review-count: uint,
    total-score: uint,
    nft-id: (optional uint)
  }
)

(define-map paper-reviews
  { paper-id: uint, reviewer: principal }
  {
    score: uint,
    review-block: uint,
    ipfs-review-hash: (string-ascii 64)
  }
)

(define-map authorized-reviewers principal bool)

(define-map reviewer-stats
  principal
  {
    reviews-completed: uint,
    tokens-earned: uint,
    reputation-score: uint
  }
)

(define-map author-papers principal (list 50 uint))

(define-public (initialize-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (try! (ft-mint? dao-token u1000000 CONTRACT_OWNER))
    (var-set total-token-supply u1000000)
    (ok true)
  )
)

(define-public (add-reviewer (reviewer principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set authorized-reviewers reviewer true)
    (map-set reviewer-stats reviewer {
      reviews-completed: u0,
      tokens-earned: u0,
      reputation-score: u100
    })
    (ok true)
  )
)

(define-public (submit-paper (title (string-ascii 256)) (abstract (string-ascii 1024)) (ipfs-hash (string-ascii 64)))
  (let
    (
      (paper-id (var-get next-paper-id))
      (current-papers (default-to (list) (map-get? author-papers tx-sender)))
    )
    (asserts! (< (len current-papers) u50) ERR_PAPER_ALREADY_EXISTS)
    (map-set papers paper-id {
      author: tx-sender,
      title: title,
      abstract: abstract,
      ipfs-hash: ipfs-hash,
      status: PAPER_STATUS_SUBMITTED,
      submission-block: stacks-block-height,
      review-count: u0,
      total-score: u0,
      nft-id: none
    })
    (map-set author-papers tx-sender (unwrap-panic (as-max-len? (append current-papers paper-id) u50)))
    (var-set next-paper-id (+ paper-id u1))
    (ok paper-id)
  )
)

(define-public (submit-review (paper-id uint) (score uint) (ipfs-review-hash (string-ascii 64)))
  (let
    (
      (paper (unwrap! (map-get? papers paper-id) ERR_PAPER_NOT_FOUND))
      (reviewer-key { paper-id: paper-id, reviewer: tx-sender })
      (reviewer-data (default-to { reviews-completed: u0, tokens-earned: u0, reputation-score: u100 } 
                                 (map-get? reviewer-stats tx-sender)))
    )
    (asserts! (default-to false (map-get? authorized-reviewers tx-sender)) ERR_NOT_REVIEWER)
    (asserts! (and (>= score u1) (<= score u10)) ERR_INVALID_REVIEW_SCORE)
    (asserts! (is-none (map-get? paper-reviews reviewer-key)) ERR_ALREADY_REVIEWED)
    (asserts! (not (is-eq (get author paper) tx-sender)) ERR_NOT_AUTHORIZED)
    
    (map-set paper-reviews reviewer-key {
      score: score,
      review-block: stacks-block-height,
      ipfs-review-hash: ipfs-review-hash
    })
    
    (let
      (
        (new-review-count (+ (get review-count paper) u1))
        (new-total-score (+ (get total-score paper) score))
        (new-status (if (>= new-review-count MIN_REVIEWS_REQUIRED) PAPER_STATUS_UNDER_REVIEW (get status paper)))
      )
      (map-set papers paper-id (merge paper {
        review-count: new-review-count,
        total-score: new-total-score,
        status: new-status
      }))
      
      (try! (ft-mint? dao-token REVIEW_REWARD tx-sender))
      (var-set total-token-supply (+ (var-get total-token-supply) REVIEW_REWARD))
      
      (map-set reviewer-stats tx-sender {
        reviews-completed: (+ (get reviews-completed reviewer-data) u1),
        tokens-earned: (+ (get tokens-earned reviewer-data) REVIEW_REWARD),
        reputation-score: (if (>= (+ (get reputation-score reviewer-data) u10) u1000) 
                            u1000 
                            (+ (get reputation-score reviewer-data) u10))
      })
      
      (ok true)
    )
  )
)
(define-public (finalize-paper (paper-id uint))
  (let
    (
      (paper (unwrap! (map-get? papers paper-id) ERR_PAPER_NOT_FOUND))
      (average-score (/ (get total-score paper) (get review-count paper)))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (>= (get review-count paper) MIN_REVIEWS_REQUIRED) ERR_INVALID_STATUS)
    (asserts! (is-eq (get status paper) PAPER_STATUS_UNDER_REVIEW) ERR_INVALID_STATUS)
    
    (if (>= average-score ACCEPTANCE_THRESHOLD)
      (let
        (
          (nft-id (var-get next-nft-id))
        )
        (try! (nft-mint? published-paper nft-id (get author paper)))
        (map-set papers paper-id (merge paper {
          status: PAPER_STATUS_ACCEPTED,
          nft-id: (some nft-id)
        }))
        (var-set next-nft-id (+ nft-id u1))
        (ok { accepted: true, nft-id: nft-id })
      )
      (begin
        (map-set papers paper-id (merge paper { status: PAPER_STATUS_REJECTED }))
        (ok { accepted: false, nft-id: u0 })
      )
    )
  )
)

(define-public (transfer-tokens (amount uint) (recipient principal))
  (begin
    (asserts! (>= (ft-get-balance dao-token tx-sender) amount) ERR_INSUFFICIENT_BALANCE)
    (try! (ft-transfer? dao-token amount tx-sender recipient))
    (ok true)
  )
)

(define-public (transfer-paper-nft (nft-id uint) (recipient principal))
  (begin
    (asserts! (is-eq (some tx-sender) (nft-get-owner? published-paper nft-id)) ERR_NOT_AUTHORIZED)
    (try! (nft-transfer? published-paper nft-id tx-sender recipient))
    (ok true)
  )
)

(define-read-only (get-paper (paper-id uint))
  (map-get? papers paper-id)
)

(define-read-only (get-review (paper-id uint) (reviewer principal))
  (map-get? paper-reviews { paper-id: paper-id, reviewer: reviewer })
)

(define-read-only (get-reviewer-stats (reviewer principal))
  (map-get? reviewer-stats reviewer)
)

(define-read-only (get-author-papers (author principal))
  (map-get? author-papers author)
)

(define-read-only (get-token-balance (account principal))
  (ft-get-balance dao-token account)
)

(define-read-only (get-paper-nft-owner (nft-id uint))
  (nft-get-owner? published-paper nft-id)
)

(define-read-only (is-authorized-reviewer (reviewer principal))
  (default-to false (map-get? authorized-reviewers reviewer))
)

(define-read-only (get-contract-stats)
  {
    total-papers: (- (var-get next-paper-id) u1),
    total-nfts: (- (var-get next-nft-id) u1),
    total-token-supply: (var-get total-token-supply)
  }
)

(define-read-only (get-paper-average-score (paper-id uint))
  (match (map-get? papers paper-id)
    paper (if (> (get review-count paper) u0)
            (some (/ (get total-score paper) (get review-count paper)))
            none)
    none
  )
)


(define-map paper-citations
  uint
  (list 20 uint)
)

(define-map citation-count
  uint
  uint
)

(define-map author-citation-earnings
  principal
  uint
)


(define-public (submit-paper-with-citations 
  (title (string-ascii 256)) 
  (abstract (string-ascii 1024)) 
  (ipfs-hash (string-ascii 64))
  (citations (list 20 uint)))
  (let
    (
      (paper-id (var-get next-paper-id))
      (current-papers (default-to (list) (map-get? author-papers tx-sender)))
      (valid-citations (filter validate-citation citations))
    )
    (asserts! (< (len current-papers) u50) ERR_PAPER_ALREADY_EXISTS)
    (asserts! (<= (len citations) MAX_CITATIONS) ERR_INVALID_CITATIONS)
    (asserts! (is-eq (len valid-citations) (len citations)) ERR_INVALID_CITATIONS)
    
    (map-set papers paper-id {
      author: tx-sender,
      title: title,
      abstract: abstract,
      ipfs-hash: ipfs-hash,
      status: PAPER_STATUS_SUBMITTED,
      submission-block: stacks-block-height,
      review-count: u0,
      total-score: u0,
      nft-id: none
    })
    
    (map-set paper-citations paper-id citations)
    (map-set author-papers tx-sender (unwrap-panic (as-max-len? (append current-papers paper-id) u50)))
    (var-set next-paper-id (+ paper-id u1))
    
    (try! (process-citations citations))
    (ok paper-id)
  )
)


(define-private (validate-citation (cited-paper-id uint))
  (match (map-get? papers cited-paper-id)
    paper (and 
      (is-eq (get status paper) PAPER_STATUS_ACCEPTED)
      (not (is-eq (get author paper) tx-sender)))
    false
  )
)


(define-private (process-citations (citations (list 20 uint)))
  (fold process-single-citation citations (ok true))
)

(define-private (process-single-citation (cited-paper-id uint) (result (response bool uint)))
  (match result
    success (let
      (
        (paper (unwrap-panic (map-get? papers cited-paper-id)))
        (current-count (default-to u0 (map-get? citation-count cited-paper-id)))
        (author-earnings (default-to u0 (map-get? author-citation-earnings (get author paper))))
      )
      (map-set citation-count cited-paper-id (+ current-count u1))
      (map-set author-citation-earnings (get author paper) (+ author-earnings CITATION_REWARD))
      (try! (ft-mint? dao-token CITATION_REWARD (get author paper)))
      (var-set total-token-supply (+ (var-get total-token-supply) CITATION_REWARD))
      (ok true)
    )
    error result
  )
)


(define-read-only (get-paper-citations (paper-id uint))
  (map-get? paper-citations paper-id)
)

(define-read-only (get-citation-count (paper-id uint))
  (default-to u0 (map-get? citation-count paper-id))
)

(define-read-only (get-author-citation-earnings (author principal))
  (default-to u0 (map-get? author-citation-earnings author))
)

(define-read-only (get-most-cited-papers (limit uint))
  (ok "Citation ranking requires off-chain indexing")
)


(define-map author-subscribers
  principal
  (list 50 principal)
)

(define-map user-author-subscriptions
  principal
  (list 50 principal)
)

(define-map topic-subscribers
  (string-ascii 64)
  (list 50 principal)
)

(define-map user-topic-subscriptions
  principal
  (list 50 (string-ascii 64))
)

(define-map subscription-earnings
  principal
  uint
)

(define-public (subscribe-to-author (author principal))
  (let
    (
      (current-subscriptions (default-to (list) (map-get? user-author-subscriptions tx-sender)))
      (author-subs (default-to (list) (map-get? author-subscribers author)))
    )
    (asserts! (< (len current-subscriptions) MAX_SUBSCRIPTIONS) ERR_MAX_SUBSCRIPTIONS_REACHED)
    (asserts! (not (is-some (index-of current-subscriptions author))) ERR_ALREADY_SUBSCRIBED)
    (asserts! (not (is-eq tx-sender author)) ERR_NOT_AUTHORIZED)
    
    (map-set user-author-subscriptions tx-sender 
      (unwrap-panic (as-max-len? (append current-subscriptions author) u50)))
    (map-set author-subscribers author
      (unwrap-panic (as-max-len? (append author-subs tx-sender) u50)))
    (ok true)
  )
)

(define-public (unsubscribe-from-author (author principal))
  (let
    (
      (current-subscriptions (default-to (list) (map-get? user-author-subscriptions tx-sender)))
      (author-subs (default-to (list) (map-get? author-subscribers author)))
    )
    (asserts! (is-some (index-of current-subscriptions author)) ERR_NOT_SUBSCRIBED)
    
    (map-delete user-author-subscriptions tx-sender)
    (map-delete author-subscribers author)
    (ok true)
  )
)

(define-public (subscribe-to-topic (topic (string-ascii 64)))
  (let
    (
      (current-subscriptions (default-to (list) (map-get? user-topic-subscriptions tx-sender)))
      (topic-subs (default-to (list) (map-get? topic-subscribers topic)))
    )
    (asserts! (< (len current-subscriptions) MAX_SUBSCRIPTIONS) ERR_MAX_SUBSCRIPTIONS_REACHED)
    (asserts! (not (is-some (index-of current-subscriptions topic))) ERR_ALREADY_SUBSCRIBED)
    
    (map-set user-topic-subscriptions tx-sender
      (unwrap-panic (as-max-len? (append current-subscriptions topic) u50)))
    (map-set topic-subscribers topic
      (unwrap-panic (as-max-len? (append topic-subs tx-sender) u50)))
    (ok true)
  )
)

(define-read-only (get-author-subscribers (author principal))
  (map-get? author-subscribers author)
)

(define-read-only (get-user-subscriptions (user principal))
  {
    authors: (map-get? user-author-subscriptions user),
    topics: (map-get? user-topic-subscriptions user)
  }
)

(define-read-only (get-subscription-earnings (user principal))
  (default-to u0 (map-get? subscription-earnings user))
)

(define-map paper-views 
  uint 
  { total-views: uint, recent-views: uint, last-reset-block: uint })

(define-map user-paper-views 
  { user: principal, paper-id: uint } 
  uint)

(define-map trending-papers 
  uint 
  { score: uint, last-updated: uint })

(define-map reader-rewards 
  principal 
  uint)

(define-public (view-paper (paper-id uint))
  (let 
    (
      (paper (unwrap! (map-get? papers paper-id) ERR_PAPER_NOT_FOUND))
      (user-views (default-to u0 (map-get? user-paper-views { user: tx-sender, paper-id: paper-id })))
      (paper-view-data (default-to { total-views: u0, recent-views: u0, last-reset-block: stacks-block-height } 
                                   (map-get? paper-views paper-id)))
      (blocks-passed (- stacks-block-height (get last-reset-block paper-view-data)))
      (reset-recent (if (> blocks-passed VIEW_WINDOW_BLOCKS) u0 (get recent-views paper-view-data)))
    )
    (asserts! (is-eq (get status paper) PAPER_STATUS_ACCEPTED) ERR_INVALID_STATUS)
    (asserts! (< user-views u10) ERR_NOT_AUTHORIZED)
    
    (map-set paper-views paper-id {
      total-views: (+ (get total-views paper-view-data) u1),
      recent-views: (+ reset-recent u1),
      last-reset-block: (if (> blocks-passed VIEW_WINDOW_BLOCKS) stacks-block-height (get last-reset-block paper-view-data))
    })
    
    (map-set user-paper-views { user: tx-sender, paper-id: paper-id } (+ user-views u1))
    
    (let ((new-score (+ reset-recent u1)))
      (map-set trending-papers paper-id { score: new-score, last-updated: stacks-block-height })
      
      (if (is-eq (mod new-score u10) u0)
        (begin
          (try! (ft-mint? dao-token VIEW_REWARD tx-sender))
          (var-set total-token-supply (+ (var-get total-token-supply) VIEW_REWARD))
          (map-set reader-rewards tx-sender (+ (default-to u0 (map-get? reader-rewards tx-sender)) VIEW_REWARD))
        )
        true
      )
      
      (if (and (>= new-score TRENDING_THRESHOLD) (is-eq (mod new-score TRENDING_THRESHOLD) u0))
        (begin
          (try! (ft-mint? dao-token TRENDING_REWARD (get author paper)))
          (var-set total-token-supply (+ (var-get total-token-supply) TRENDING_REWARD))
        )
        true
      )
    )
    (ok true)
  )
)

(define-read-only (get-paper-views (paper-id uint))
  (map-get? paper-views paper-id))

(define-read-only (get-trending-score (paper-id uint))
  (map-get? trending-papers paper-id))

(define-read-only (get-user-paper-views (user principal) (paper-id uint))
  (default-to u0 (map-get? user-paper-views { user: user, paper-id: paper-id })))

(define-read-only (get-reader-rewards (user principal))
  (default-to u0 (map-get? reader-rewards user)))

(define-read-only (get-trending-stats)
  { 
    trending-threshold: TRENDING_THRESHOLD,
    view-reward: VIEW_REWARD,
    trending-reward: TRENDING_REWARD,
    view-window-blocks: VIEW_WINDOW_BLOCKS
  })

(define-map paper-co-authors
  uint
  (list 5 { author: principal, share-percentage: uint, approved: bool })
)

(define-map pending-co-author-approvals
  { paper-id: uint, author: principal }
  bool
)

(define-public (submit-collaborative-paper
  (title (string-ascii 256))
  (abstract (string-ascii 1024))
  (ipfs-hash (string-ascii 64))
  (co-authors (list 5 { author: principal, share-percentage: uint })))
  (let
    (
      (paper-id (var-get next-paper-id))
      (total-shares (fold + (map get-share co-authors) u0))
    )
    (asserts! (<= (len co-authors) MAX_CO_AUTHORS) ERR_INVALID_CITATIONS)
    (asserts! (is-eq total-shares u100) ERR_INVALID_SHARES)
    (try! (submit-paper title abstract ipfs-hash))
    (map-set paper-co-authors (- paper-id u1)
      (map mark-pending co-authors))
    (ok (- paper-id u1))
  )
)

(define-public (approve-co-authorship (paper-id uint))
  (let
    (
      (co-authors-list (unwrap! (map-get? paper-co-authors paper-id) ERR_PAPER_NOT_FOUND))
      (approval-key { paper-id: paper-id, author: tx-sender })
    )
    (asserts! (is-some (index-of (map get-author co-authors-list) tx-sender)) ERR_NOT_CO_AUTHOR)
    (asserts! (is-none (map-get? pending-co-author-approvals approval-key)) ERR_ALREADY_APPROVED)
    (map-set pending-co-author-approvals approval-key true)
    (map-set paper-co-authors paper-id (map approve-author co-authors-list))
    (ok true)
  )
)

(define-public (distribute-collaboration-rewards (paper-id uint) (total-reward uint))
  (let
    (
      (co-authors-list (unwrap! (map-get? paper-co-authors paper-id) ERR_PAPER_NOT_FOUND))
      (paper (unwrap! (map-get? papers paper-id) ERR_PAPER_NOT_FOUND))
    )
    (asserts! (is-eq (get author paper) tx-sender) ERR_NOT_AUTHORIZED)
    (fold distribute-to-author co-authors-list total-reward)
    (ok true)
  )
)

(define-private (get-share (co-author { author: principal, share-percentage: uint }))
  (get share-percentage co-author)
)

(define-private (get-author (co-author { author: principal, share-percentage: uint, approved: bool }))
  (get author co-author)
)

(define-private (mark-pending (co-author { author: principal, share-percentage: uint }))
  { author: (get author co-author), share-percentage: (get share-percentage co-author), approved: false }
)

(define-private (approve-author (co-author { author: principal, share-percentage: uint, approved: bool }))
  (if (is-eq (get author co-author) tx-sender)
    { author: (get author co-author), share-percentage: (get share-percentage co-author), approved: true }
    co-author)
)

(define-private (distribute-to-author 
  (co-author { author: principal, share-percentage: uint, approved: bool })
  (total uint))
  (if (get approved co-author)
    (let ((reward (/ (* total (get share-percentage co-author)) u100)))
      (unwrap-panic (ft-transfer? dao-token reward tx-sender (get author co-author)))
      total)
    total)
)

(define-read-only (get-paper-co-authors (paper-id uint))
  (map-get? paper-co-authors paper-id)
)

(define-read-only (is-co-author-approved (paper-id uint) (author principal))
  (default-to false (map-get? pending-co-author-approvals { paper-id: paper-id, author: author }))
)

(define-map paper-versions
  uint
  { 
    current-version: uint,
    total-versions: uint,
    latest-amendment-block: uint
  }
)

(define-map version-details
  { paper-id: uint, version: uint }
  {
    ipfs-hash: (string-ascii 64),
    change-summary: (string-ascii 256),
    amendment-block: uint,
    amendment-type: (string-ascii 32)
  }
)

(define-map author-amendments
  principal
  { total-amendments: uint, quality-score: uint }
)

(define-public (publish-amendment 
  (paper-id uint)
  (new-ipfs-hash (string-ascii 64))
  (change-summary (string-ascii 256))
  (amendment-type (string-ascii 32)))
  (let
    (
      (paper (unwrap! (map-get? papers paper-id) ERR_PAPER_NOT_FOUND))
      (version-info (default-to { current-version: u1, total-versions: u1, latest-amendment-block: u0 }
                                (map-get? paper-versions paper-id)))
      (new-version (+ (get current-version version-info) u1))
      (author-stats (default-to { total-amendments: u0, quality-score: u100 }
                                (map-get? author-amendments tx-sender)))
    )
    (asserts! (is-eq (get author paper) tx-sender) ERR_NOT_PAPER_AUTHOR)
    (asserts! (is-eq (get status paper) PAPER_STATUS_ACCEPTED) ERR_PAPER_NOT_ACCEPTED)
    (asserts! (< (get total-versions version-info) MAX_VERSIONS) ERR_INVALID_STATUS)
    
    (map-set version-details { paper-id: paper-id, version: new-version } {
      ipfs-hash: new-ipfs-hash,
      change-summary: change-summary,
      amendment-block: stacks-block-height,
      amendment-type: amendment-type
    })
    
    (map-set paper-versions paper-id {
      current-version: new-version,
      total-versions: (+ (get total-versions version-info) u1),
      latest-amendment-block: stacks-block-height
    })
    
    (map-set author-amendments tx-sender {
      total-amendments: (+ (get total-amendments author-stats) u1),
      quality-score: (if (< (get quality-score author-stats) u500)
                       (+ (get quality-score author-stats) u25)
                       u500)
    })
    
    (try! (ft-mint? dao-token AMENDMENT_REWARD tx-sender))
    (var-set total-token-supply (+ (var-get total-token-supply) AMENDMENT_REWARD))
    (ok new-version)
  )
)

(define-read-only (get-paper-version-info (paper-id uint))
  (map-get? paper-versions paper-id)
)

(define-read-only (get-version-details (paper-id uint) (version uint))
  (map-get? version-details { paper-id: paper-id, version: version })
)

(define-read-only (get-author-amendment-stats (author principal))
  (map-get? author-amendments author)
)