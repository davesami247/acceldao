;; AccelDAO - Tokenized Startup Accelerator
;; Single-contract implementation: governance token (internal ledger), startup applications,
;; proposals, voting, mentor registry, and on-chain STX treasury for grants.
;; No cross-contract calls or trait usage. Clarity v3 syntax.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Metadata
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant CONTRACT-NAME u1) ;; placeholder
(define-constant DAO-NAME "AccelDAO")
(define-constant DAO-SYMBOL "ADAO")
(define-constant TOKEN-DECIMALS u6) ;; conceptual for display

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Errors
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-UNAUTHORIZED u100)
(define-constant ERR-INSUFFICIENT-BAL u101)
(define-constant ERR-INVALID-AMOUNT u102)
(define-constant ERR-DUPLICATE u103)
(define-constant ERR-NOT-FOUND u104)
(define-constant ERR-ALREADY-VOTED u105)
(define-constant ERR-VOTE-WINDOW u106)
(define-constant ERR-EXEC-CONDITIONS u107)
(define-constant ERR-TREASURY-INSUF u108)
(define-constant ERR-APP-STATUS u109)
(define-constant ERR-PARAM-BOUNDS u110)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Status codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant APP-STATUS-PENDING u0)
(define-constant APP-STATUS-APPROVED u1)  ;; optional/manual flag, not strictly required
(define-constant APP-STATUS-REJECTED u2)
(define-constant APP-STATUS-FUNDED u3)
(define-constant APP-STATUS-CLOSED u4)

(define-constant PROPOSAL-STATUS-ACTIVE u0)
(define-constant PROPOSAL-STATUS-EXECUTED u1)
(define-constant PROPOSAL-STATUS-CANCELED u2)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Admin and parameters
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var contract-owner principal tx-sender)

;; tokens minted per 1_000_000 uSTX deposited (i.e. per 1 STX)
(define-data-var tokens-per-stx uint u100)     ;; default: 100 tokens per STX
(define-constant USTX-PER-STX u1000000)

;; governance parameters
(define-data-var min-quorum uint u1000)
(define-data-var max-voting-duration uint u1000) ;; in burn blocks

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Token ledger (simple governance token - non-transferable)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var total-supply uint u0)
(define-map balances { owner: principal } { amount: uint })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Mentorship registry and notes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-map mentors
  { account: principal }
  { bio: (string-ascii 64), expertise: (string-ascii 32), reputation: uint, active: bool })

;; stores the last note per (app-id, mentor)
(define-map mentor-notes
  { app-id: uint, mentor: principal }
  { note: (string-ascii 80) })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Startup applications
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var next-app-id uint u1)
(define-map applications
  { id: uint }
  { founder: principal,
    name: (string-ascii 32),
    description: (string-ascii 280),
    requested-ustx: uint,
    status: uint })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Proposals and voting
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var next-proposal-id uint u1)
(define-map proposals
  { id: uint }
  { app-id: uint,
    proposer: principal,
    title: (string-ascii 48),
    details: (string-ascii 280),
    grant-ustx: uint,
    yes-votes: uint,
    no-votes: uint,
    status: uint,
    start-burn-block: uint,
    end-burn-block: uint })

(define-map votes
  { proposal-id: uint, voter: principal }
  { support: bool, weight: uint })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Utility helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (is-owner (who principal))
  (is-eq who (var-get contract-owner)))

(define-private (assert-owner (who principal))
  (if (is-eq who (var-get contract-owner)) (ok true) (err ERR-UNAUTHORIZED)))

(define-private (get-balance-internal (who principal))
  (default-to u0 (get amount (map-get? balances { owner: who }))))

(define-private (set-balance! (who principal) (new uint))
  (begin
    (if (is-eq new u0)
        (map-delete balances { owner: who })
        (map-set balances { owner: who } { amount: new }))
    true))

(define-private (contract-principal)
  (as-contract tx-sender))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Admin functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (set-owner (new-owner principal))
  (begin
    (try! (assert-owner tx-sender))
    (var-set contract-owner new-owner)
    (ok new-owner)))

(define-public (set-tokens-per-stx (new-rate uint))
  (begin
    (try! (assert-owner tx-sender))
    (if (or (is-eq new-rate u0) (> new-rate u100000000))
        (err ERR-PARAM-BOUNDS)
        (begin (var-set tokens-per-stx new-rate) (ok new-rate)))))

(define-public (set-min-quorum (new-quorum uint))
  (begin
    (try! (assert-owner tx-sender))
    (if (is-eq new-quorum u0)
        (err ERR-PARAM-BOUNDS)
        (begin (var-set min-quorum new-quorum) (ok new-quorum)))))

(define-public (set-max-voting-duration (new-max uint))
  (begin
    (try! (assert-owner tx-sender))
    (if (or (is-eq new-max u0) (> new-max u100000))
        (err ERR-PARAM-BOUNDS)
        (begin (var-set max-voting-duration new-max) (ok new-max)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Token mechanics (non-transferable governance token)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (buy-tokens (amount-ustx uint))
  (begin
    (if (is-eq amount-ustx u0) (err ERR-INVALID-AMOUNT)
      (let
        ((c (contract-principal))
         (rate (var-get tokens-per-stx))
         (minted (/ (* amount-ustx rate) USTX-PER-STX))
         (prev (get-balance-internal tx-sender)))
        (if (is-eq minted u0)
            (err ERR-INVALID-AMOUNT)
            (match (stx-transfer? amount-ustx tx-sender c)
              s (begin
                   (var-set total-supply (+ (var-get total-supply) minted))
                   (set-balance! tx-sender (+ prev minted))
                   (ok minted))
              e (err ERR-INVALID-AMOUNT)))))))

(define-public (burn-tokens (amount uint))
  (begin
    (if (is-eq amount u0) (err ERR-INVALID-AMOUNT)
      (let ((bal (get-balance-internal tx-sender)))
        (if (< bal amount)
            (err ERR-INSUFFICIENT-BAL)
            (begin
              (set-balance! tx-sender (- bal amount))
              (var-set total-supply (- (var-get total-supply) amount))
              (ok amount)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Mentor registry
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (register-mentor (bio (string-ascii 64)) (expertise (string-ascii 32)))
  (begin
    (map-set mentors { account: tx-sender }
      { bio: bio, expertise: expertise, reputation: (default-to u0 (get reputation (map-get? mentors { account: tx-sender }))), active: true })
    (ok true)))

(define-public (set-mentor-active (active bool))
  (begin
    (if (is-some (map-get? mentors { account: tx-sender }))
        (begin (map-set mentors { account: tx-sender } (merge (unwrap! (map-get? mentors { account: tx-sender }) (err ERR-NOT-FOUND)) { active: active })) (ok active))
        (err ERR-NOT-FOUND))))

(define-public (add-mentorship-note (app-id uint) (note (string-ascii 80)))
  (let ((mentor (map-get? mentors { account: tx-sender })))
    (if (is-none mentor)
        (err ERR-UNAUTHORIZED)
        (let ((app (map-get? applications { id: app-id })))
          (if (is-none app)
              (err ERR-NOT-FOUND)
              (begin
                (map-set mentor-notes { app-id: app-id, mentor: tx-sender } { note: note })
                (let ((rep (+ (get reputation (unwrap! mentor (err ERR-NOT-FOUND))) u1)))
                  (map-set mentors { account: tx-sender } (merge (unwrap! mentor (err ERR-NOT-FOUND)) { reputation: rep }))
                  (ok rep))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Applications
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (submit-application (name (string-ascii 32)) (description (string-ascii 280)) (requested-ustx uint))
  (begin
    (if (is-eq requested-ustx u0)
        (err ERR-INVALID-AMOUNT)
        (let ((id (var-get next-app-id)))
          (map-insert applications { id: id }
            { founder: tx-sender,
              name: name,
              description: description,
              requested-ustx: requested-ustx,
              status: APP-STATUS-PENDING })
          (var-set next-app-id (+ id u1))
          (ok id)))))

(define-public (set-application-status (app-id uint) (status uint))
  (begin
    (try! (assert-owner tx-sender))
    (if (is-none (map-get? applications { id: app-id }))
        (err ERR-NOT-FOUND)
        (begin
          (map-set applications { id: app-id }
            (merge (unwrap! (map-get? applications { id: app-id }) (err ERR-NOT-FOUND)) { status: status }))
          (ok status)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Governance: proposals and voting
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (create-proposal
  (app-id uint)
  (grant-ustx uint)
  (title (string-ascii 48))
  (details (string-ascii 280))
  (start-delay uint)
  (duration uint))
  (begin
    (if (or (is-eq grant-ustx u0) (is-eq duration u0) (> duration (var-get max-voting-duration)))
        (err ERR-INVALID-AMOUNT)
        (let ((app (map-get? applications { id: app-id })))
          (if (is-none app)
              (err ERR-NOT-FOUND)
              (let ((st (get status (unwrap! app (err ERR-NOT-FOUND)))))
                (if (or (is-eq st APP-STATUS-FUNDED) (is-eq st APP-STATUS-CLOSED))
                    (err ERR-APP-STATUS)
                    (let ((id (var-get next-proposal-id))
                          (start (+ burn-block-height start-delay))
                          (end   (+ (+ burn-block-height start-delay) duration)))
                      (map-insert proposals { id: id }
                        { app-id: app-id,
                          proposer: tx-sender,
                          title: title,
                          details: details,
                          grant-ustx: grant-ustx,
                          yes-votes: u0,
                          no-votes: u0,
                          status: PROPOSAL-STATUS-ACTIVE,
                          start-burn-block: start,
                          end-burn-block: end })
                      (var-set next-proposal-id (+ id u1))
                      (ok id)))))))))

(define-public (vote (proposal-id uint) (support bool))
  (let ((p (map-get? proposals { id: proposal-id })))
    (if (is-none p)
        (err ERR-NOT-FOUND)
        (let ((pr (unwrap! p (err ERR-NOT-FOUND)))
              (already (is-some (map-get? votes { proposal-id: proposal-id, voter: tx-sender })))
              (now burn-block-height))
          (if already
              (err ERR-ALREADY-VOTED)
              (if (or (< now (get start-burn-block pr)) (>= now (get end-burn-block pr)))
                  (err ERR-VOTE-WINDOW)
                  (let ((weight (get-balance-internal tx-sender)))
                    (if (is-eq weight u0)
                        (err ERR-INSUFFICIENT-BAL)
                        (begin
                          (map-insert votes { proposal-id: proposal-id, voter: tx-sender } { support: support, weight: weight })
                          (if support
                              (map-set proposals { id: proposal-id } (merge pr { yes-votes: (+ (get yes-votes pr) weight) }))
                              (map-set proposals { id: proposal-id } (merge pr { no-votes: (+ (get no-votes pr) weight) })))
                          (ok weight))))))))))

(define-public (execute-proposal (proposal-id uint))
  (let ((p? (map-get? proposals { id: proposal-id })))
    (if (is-none p?)
        (err ERR-NOT-FOUND)
        (let ((p (unwrap! p? (err ERR-NOT-FOUND)))
              (now burn-block-height))
          (if (not (is-eq (get status p) PROPOSAL-STATUS-ACTIVE))
              (err ERR-EXEC-CONDITIONS)
              (if (< now (get end-burn-block p))
                  (err ERR-VOTE-WINDOW)
                  (let ((yes (get yes-votes p))
                        (no (get no-votes p))
                        (required (var-get min-quorum))
                        (grant (get grant-ustx p))
                        (recipient (get founder (unwrap! (map-get? applications { id: (get app-id p) }) (err ERR-NOT-FOUND)))))
                    (if (or (<= yes no) (< yes required))
                        (err ERR-EXEC-CONDITIONS)
                        (let ((treasury (stx-get-balance (contract-principal))))
                          (if (< treasury grant)
                              (err ERR-TREASURY-INSUF)
                              (match (stx-transfer? grant (contract-principal) recipient)
                                s (begin
                                     (map-set proposals { id: proposal-id } (merge p { status: PROPOSAL-STATUS-EXECUTED }))
                                     (map-set applications { id: (get app-id p) } (merge (unwrap! (map-get? applications { id: (get app-id p) }) (err ERR-NOT-FOUND)) { status: APP-STATUS-FUNDED }))
                                     (ok grant))
                                e (err ERR-TREASURY-INSUF))))))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-name) DAO-NAME)
(define-read-only (get-symbol) DAO-SYMBOL)
(define-read-only (get-decimals) TOKEN-DECIMALS)

(define-read-only (get-total-supply) (var-get total-supply))
(define-read-only (get-balance (who principal)) (get-balance-internal who))
(define-read-only (get-contract-principal) (contract-principal))

(define-read-only (get-treasury-balance)
  (stx-get-balance (contract-principal)))

(define-read-only (get-params)
  { owner: (var-get contract-owner),
    tokens-per-stx: (var-get tokens-per-stx),
    min-quorum: (var-get min-quorum),
    max-voting-duration: (var-get max-voting-duration) })

(define-read-only (get-mentor (account principal))
  (default-to { bio: "", expertise: "", reputation: u0, active: false }
              (map-get? mentors { account: account })))

(define-read-only (get-mentor-note (app-id uint) (mentor principal))
  (default-to { note: "" } (map-get? mentor-notes { app-id: app-id, mentor: mentor })))

(define-read-only (get-application (app-id uint))
  (map-get? applications { id: app-id }))

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { id: proposal-id }))

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter }))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Notes
;; - Token is intentionally non-transferable to keep governance simple and avoid
;;   complexity not essential to the accelerator flow. Members acquire voting
;;   power via deposits and may optionally burn tokens.
;; - All amounts are in microSTX (uSTX).
;; - Voting windows use burn blocks; ensure clients compute times accordingly.
;; - No traits or cross-contract calls are used; STX transfers are native.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
