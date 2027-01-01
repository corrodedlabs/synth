#lang racket

;; SQLite persistence for the game server: running matches survive
;; restarts and deploys, and completed matches feed a leaderboard.
;;
;; The server is a single process with a single writer, so one SQLite file
;; behind one worker thread is all the database this game needs. Every
;; public function is safe to call before storage-start! (or if SQLite is
;; unavailable): writes become no-ops and reads return empty results, so
;; the game itself never depends on the disk.

(provide storage-start!
         storage-stop!
         storage-answers?
         save-live-match!
         clear-live-match!
         load-live-matches
         load-live-rows
         record-hand!
         record-match!
         leaderboard
         standings
         email->player-id
         email->player-name
         email=?
         bot-email?
         claim-player-id!
         display-player-name
         save-player-name!
         chosen-player-name
         save-report!
         record-search!
         record-abandonment!
         record-session!
         record-match-outcome!
         ops-metrics-json
         ;; the players list
         player-seen!
         list-player!
         player-card
         player-behind
         players-for
         online-counts
         block-player!
         leave-invite!
         block-id!
         left-invites
         forget-left-invite!
         save-push-token!
         forget-push-token!
         take-push-tokens!
         count-invite!
         invite-counts
         ;; reminders
         take-reminders!
         reminder-results
         forget-old-reminders!
         setting
         set-setting!
         ;; for tests
         recent-reports
         recent-searches
         recent-abandonments)

(require db)
(require (only-in file/sha1 bytes->hex-string))
(require racket/random)
(require json)
(require racket/async-channel)
(require racket/date)
(require racket/list)
(require racket/string)
(require (only-in "./names.rkt" clean-player-name))

;; the worker's job channel, or #f when storage is off
(define *jobs* (box #f))
;; the thread that runs them, and closes the file when it's told to stop
(define *worker* (box #f))

(define (storage-running?)
  (and (unbox *jobs*) #t))

;; ---------------------------------------------------------------------
;; identity: emails look like "asha-x7k2p9@game.local" — the trailing id
;; is stable across renames (it lives in the browser), so it anchors a
;; player's history; the slug in front is their latest display name.
;; Anything that doesn't match (test users, odd clients) keeps the whole
;; email as both id and name. Bots are never recorded.

(define (email->player-id email)
  (let ((s (format "~a" email)))
    (match (regexp-match #rx"-([a-z0-9]+)@game\\.local$" s)
      ((list _ id) id)
      (_ s))))

(define (email->player-name email)
  (let ((s (format "~a" email)))
    (match (regexp-match #rx"^(.*)-[a-z0-9]+@game\\.local$" s)
      ((list _ name) name)
      (_ s))))

;; the same email, whether it came as a string or, as tests and bots have it, a
;; symbol
(define (email=? a b)
  (equal? (format "~a" a) (format "~a" b)))

(define (bot-email? email)
  (regexp-match? #rx"^bot-[0-9]+$" (format "~a" email)))

;; Standings scoring constants (server is the sole authority).
(define +hand-win-points+ 2)
(define +match-win-quick-points+ 10)
(define +match-win-classic-points+ 15)
(define +human-opponent-bonus+ 5)
(define +standings-week-seconds+ (* 7 86400))

;; Default/anonymous names, and ones that can't be shown (names.rkt), are tracked
;; privately for the player's own card, never shown as "Player" rows on the board.
(define (unnamed-player? name)
  (string=? "" (clean-player-name (display-player-name name))))

;; Present slugs like "asha" or "two-words" cleanly as "Asha" / "Two words",
;; while keeping mixed-case names intact.
(define (display-player-name name)
  (let ((clean (string-trim (format "~a" (or name "")))))
    (cond
      ((string=? clean "") "Player")
      ((string=? clean (string-downcase clean))
       (let ((spaced (string-replace clean "-" " ")))
         (string-append (string-upcase (substring spaced 0 1))
                        (substring spaced 1))))
      (else clean))))

;; a saved name as others see it: a chosen one is already as its player wrote it
(define (shown-name name chosen?)
  (cond
    (chosen? name)
    (else
     (define clean (clean-player-name (display-player-name name)))
     (if (string=? clean "") "Player" clean))))

;; ---------------------------------------------------------------------
;; worker plumbing: jobs are (cons reply-channel-or-#f proc-of-connection);
;; a dead disk must never take the game down with it

(define (run-job connection job)
  (match job
    ((cons reply proc)
     (let ((result (with-handlers ((exn:fail?
                                    (λ (e)
                                      (displayln (format "storage error: ~a"
                                                         (exn-message e)))
                                      #f)))
                     (proc connection))))
       ;; an async channel: whoever asked may be gone, and waiting for them would
       ;; stop every job after this one
       (when reply (async-channel-put reply result))))))

;; fire-and-forget write
(define (post! proc)
  (let ((jobs (unbox *jobs*)))
    (when jobs (async-channel-put jobs (cons #f proc)))))

;; synchronous read; fallback when storage is off
(define (ask fallback proc)
  (let ((jobs (unbox *jobs*)))
    (cond
      ((not jobs) fallback)
      (else
       (let ((reply (make-async-channel)))
         (async-channel-put jobs (cons reply proc))
         (or (async-channel-get reply) fallback))))))

(define (storage-start! db-path)
  (unless (unbox *jobs*)
    (with-handlers ((exn:fail?
                     (λ (e)
                       (displayln (format "storage disabled (~a)" (exn-message e)))
                       #f)))
      (let ((connection (sqlite3-connect #:database db-path #:mode 'create))
            (jobs (make-async-channel)))
        (query-exec connection "PRAGMA journal_mode=WAL")
        (query-exec connection "PRAGMA busy_timeout=2000")
        (for-each (λ (ddl) (query-exec connection ddl)) +schema+)
        (add-chosen-names! connection)
        (add-standings-totals! connection)
        (backfill-standings-events! connection)
        (set-box! *jobs* jobs)
        (set-box! *worker*
                  (thread (λ ()
                            (let loop ()
                              (let ((job (async-channel-get jobs)))
                                (cond
                                  ((eq? job 'stop) (disconnect connection))
                                  (else (run-job connection job)
                                        (loop))))))))
        (displayln (format "storage ready at ~a" db-path))))))

;; does the database answer? #f when storage is off
(define (storage-answers?)
  (ask #f (λ (c) (= 1 (query-value c "SELECT 1")))))

;; mainly for tests: flush pending writes and release the file
(define (storage-stop!)
  (let ((jobs (unbox *jobs*)))
    (when jobs
      ;; drain marker: everything queued before this ran first
      (ask #f (λ (_) 'drained))
      (async-channel-put jobs 'stop)
      (set-box! *jobs* #f)
      ;; until it's closed the file is locked for whoever reads it next
      (thread-wait (unbox *worker*)))))

(define +schema+
  (list
   "CREATE TABLE IF NOT EXISTS live_matches (
      room TEXT PRIMARY KEY,
      snapshot TEXT NOT NULL,
      updated_at INTEGER NOT NULL)"
   "CREATE TABLE IF NOT EXISTS matches (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      room TEXT NOT NULL,
      started_at INTEGER NOT NULL,
      ended_at INTEGER NOT NULL,
      hands INTEGER NOT NULL,
      winner TEXT NOT NULL,
      evens INTEGER NOT NULL,
      odds INTEGER NOT NULL,
      members TEXT NOT NULL)"
   "CREATE TABLE IF NOT EXISTS players (
      id TEXT PRIMARY KEY,
      name TEXT NOT NULL,
      played INTEGER NOT NULL DEFAULT 0,
      won INTEGER NOT NULL DEFAULT 0,
      updated_at INTEGER NOT NULL)"
   "CREATE TABLE IF NOT EXISTS reports (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      received_at INTEGER NOT NULL,
      body TEXT NOT NULL)"
   ;; one row per Play online search, linked to no one: see record-search!
   "CREATE TABLE IF NOT EXISTS searches (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      started_at INTEGER NOT NULL,
      waited_ms INTEGER NOT NULL,
      humans_found INTEGER NOT NULL,
      outcome TEXT NOT NULL,
      found_ms_left INTEGER)"
   "CREATE TABLE IF NOT EXISTS sessions_daily (
      day TEXT NOT NULL,
      platform TEXT NOT NULL,
      player_id TEXT NOT NULL,
      PRIMARY KEY (day, platform, player_id))"
   "CREATE TABLE IF NOT EXISTS match_events_daily (
      day TEXT NOT NULL,
      platform TEXT NOT NULL,
      completed INTEGER NOT NULL DEFAULT 0,
      abandoned INTEGER NOT NULL DEFAULT 0,
      PRIMARY KEY (day, platform))"
   ;; Latest display name per stable player id. chosen: 1 for one the player gave
   ;; as it is (save-player-name!), 0 for the plain letters in front of an email,
   ;; which is all that older apps send (updated on play or rename).
   "CREATE TABLE IF NOT EXISTS player_names (
      player_id TEXT PRIMARY KEY,
      name TEXT NOT NULL,
      updated_at INTEGER NOT NULL,
      chosen INTEGER NOT NULL DEFAULT 0)"
   ;; The secret that proves a player id is theirs, hashed: see claim-player-id!
   "CREATE TABLE IF NOT EXISTS player_keys (
      player_id TEXT PRIMARY KEY,
      key_hash TEXT NOT NULL,
      created_at INTEGER NOT NULL)"
   ;; Append-only hand and match scoring events for weekly and all-time standings.
   "CREATE TABLE IF NOT EXISTS standings_events (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      player_id TEXT NOT NULL,
      name TEXT NOT NULL,
      at INTEGER NOT NULL,
      kind TEXT NOT NULL,
      won INTEGER NOT NULL,
      points INTEGER NOT NULL,
      humans INTEGER NOT NULL DEFAULT 1)"
   "CREATE INDEX IF NOT EXISTS idx_standings_events_at
      ON standings_events (at)"
   ;; Who may be shown in the players list, from the first time their app asks for
   ;; it. public_id is what others know them by: a player id is never sent out.
   "CREATE TABLE IF NOT EXISTS directory (
      player_id TEXT PRIMARY KEY,
      public_id TEXT NOT NULL UNIQUE,
      listed INTEGER NOT NULL DEFAULT 1,
      seen_at INTEGER NOT NULL)"
   "CREATE TABLE IF NOT EXISTS played_together (
      player_id TEXT NOT NULL,
      other_id TEXT NOT NULL,
      PRIMARY KEY (player_id, other_id)) WITHOUT ROWID"
   "CREATE TABLE IF NOT EXISTS blocks (
      player_id TEXT NOT NULL,
      blocked_id TEXT NOT NULL,
      PRIMARY KEY (player_id, blocked_id)) WITHOUT ROWID"
   ;; an invite that waits for someone who is away: one from each player to each
   "CREATE TABLE IF NOT EXISTS left_invites (
      from_id TEXT NOT NULL,
      to_id TEXT NOT NULL,
      at INTEGER NOT NULL,
      seen INTEGER NOT NULL DEFAULT 0,
      PRIMARY KEY (from_id, to_id)) WITHOUT ROWID"
   ;; where a player's phone takes notifications. utc_offset: minutes, for the
   ;; quiet hours; day and sent: how many invites it has had today; invites and
   ;; reminders: which of the two it takes
   "CREATE TABLE IF NOT EXISTS push_tokens (
      token TEXT PRIMARY KEY,
      player_id TEXT NOT NULL,
      utc_offset INTEGER NOT NULL,
      day INTEGER NOT NULL DEFAULT 0,
      sent INTEGER NOT NULL DEFAULT 0,
      invites INTEGER NOT NULL DEFAULT 1,
      reminders INTEGER NOT NULL DEFAULT 0)"
   ;; who was sent which reminder. back: they were here within a day of it
   "CREATE TABLE IF NOT EXISTS reminders (
      player_id TEXT NOT NULL,
      what TEXT NOT NULL,
      at INTEGER NOT NULL,
      back INTEGER NOT NULL DEFAULT 0)"
   "CREATE INDEX IF NOT EXISTS idx_reminders_player ON reminders (player_id, at)"
   "CREATE TABLE IF NOT EXISTS settings (
      name TEXT PRIMARY KEY,
      value TEXT NOT NULL)"
   ;; how many invites were sent, accepted and so on, linked to no one
   "CREATE TABLE IF NOT EXISTS invites_daily (
      day TEXT NOT NULL,
      what TEXT NOT NULL,
      n INTEGER NOT NULL,
      PRIMARY KEY (day, what)) WITHOUT ROWID"
   ;; anonymous abandonment log: no email, name, player id, or table name
   "CREATE TABLE IF NOT EXISTS match_abandonments (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      at INTEGER NOT NULL,
      platform TEXT NOT NULL,
      mode TEXT NOT NULL,
      target INTEGER NOT NULL,
      humans INTEGER NOT NULL,
      hand_number INTEGER NOT NULL,
      stage TEXT NOT NULL,
      reason TEXT NOT NULL,
      duration_s INTEGER NOT NULL)"
   "CREATE INDEX IF NOT EXISTS idx_match_abandonments_at
      ON match_abandonments (at)"))

;; databases from before players' names had a field of their own
(define (add-chosen-names! c)
  (unless (query-maybe-value c "SELECT 1 FROM pragma_table_info('player_names') WHERE name = 'chosen'")
    (query-exec c "ALTER TABLE player_names ADD COLUMN chosen INTEGER NOT NULL DEFAULT 0")))

;; the name in front of an email, which never replaces a chosen one
(define (upsert-player-name! c id name now)
  (unless (or (string=? id "") (unnamed-player? name))
    (query-exec c
                "INSERT INTO player_names (player_id, name, updated_at)
                 VALUES ($1, $2, $3)
                 ON CONFLICT(player_id) DO UPDATE
                 SET name = $2, updated_at = $3 WHERE chosen = 0"
                id name now)))

;; the name a player gave, already cleaned (names.rkt); "" takes theirs away
(define (save-player-name! id name #:at [now (current-seconds)])
  (post! (λ (c)
           (if (string=? name "")
               (query-exec c "DELETE FROM player_names WHERE player_id = $1" id)
               (query-exec c
                           "INSERT INTO player_names (player_id, name, updated_at, chosen)
                            VALUES ($1, $2, $3, 1)
                            ON CONFLICT(player_id) DO UPDATE
                            SET name = $2, updated_at = $3, chosen = 1"
                           id name now)))))

;; the same back, or #f
(define (chosen-player-name id)
  (ask #f (λ (c)
            (query-maybe-value c "SELECT name FROM player_names WHERE player_id = $1 AND chosen = 1" id))))

;; Running totals of standings_events, so that nobody has to add up the whole
;; history to show the standings: a row per player for all time (day -1) and one
;; per player and UTC day (days since 1970). A trigger keeps them, inside the
;; database, so an event written by an older version of this server counts too.
(define +all-time+ -1)
(define +day-seconds+ 86400)

(define (add-standings-totals! c)
  (unless (table-exists? c "standings_totals")
    (call-with-transaction
     c
     (λ ()
       (query-exec c "CREATE TABLE standings_totals (
                        day INTEGER NOT NULL,
                        player_id TEXT NOT NULL,
                        name TEXT NOT NULL,
                        points INTEGER NOT NULL,
                        played INTEGER NOT NULL,
                        won INTEGER NOT NULL,
                        hands_played INTEGER NOT NULL,
                        hands_won INTEGER NOT NULL,
                        PRIMARY KEY (day, player_id)) WITHOUT ROWID")
       ;; what is already there
       (for ((day (list (number->string +all-time+) (format "at / ~a" +day-seconds+))))
         (query-exec c (format "INSERT INTO standings_totals
                                SELECT ~a, player_id, MAX(name), SUM(points),
                                       SUM(kind = 'match'), SUM(kind = 'match' AND won = 1),
                                       SUM(kind = 'hand'), SUM(kind = 'hand' AND won = 1)
                                FROM standings_events GROUP BY 1, 2"
                               day)))
       ;; and whatever comes
       (define (count-event day)
         (format "INSERT INTO standings_totals
                  VALUES (~a, NEW.player_id, NEW.name, NEW.points,
                          NEW.kind = 'match', NEW.kind = 'match' AND NEW.won = 1,
                          NEW.kind = 'hand', NEW.kind = 'hand' AND NEW.won = 1)
                  ON CONFLICT(day, player_id) DO UPDATE
                  SET name = MAX(name, excluded.name),
                      points = points + excluded.points,
                      played = played + excluded.played,
                      won = won + excluded.won,
                      hands_played = hands_played + excluded.hands_played,
                      hands_won = hands_won + excluded.hands_won;"
                 day))
       (query-exec c (format "CREATE TRIGGER count_standings_event
                              AFTER INSERT ON standings_events BEGIN ~a ~a END"
                             (count-event +all-time+)
                             (count-event (format "NEW.at / ~a" +day-seconds+))))))))

;; every player's totals since a moment (#f: ever), as vectors of id, name,
;; points, matches played, matches won, hands played and hands won. Whole days
;; come from the totals, and only the day the moment falls in is added up.
(define (totals-since c since)
  (define totals "player_id, name, points, played, won, hands_played, hands_won")
  (define-values (rows arguments)
    (cond
      (since
       (define first-whole-day (add1 (quotient since +day-seconds+)))
       (values (format "SELECT player_id, MAX(name) AS name, SUM(points) AS points,
                               SUM(played) AS played, SUM(won) AS won,
                               SUM(hands_played) AS hands_played, SUM(hands_won) AS hands_won
                        FROM (SELECT ~a FROM standings_totals WHERE day >= $1
                              UNION ALL
                              SELECT player_id, name, points,
                                     kind = 'match', kind = 'match' AND won = 1,
                                     kind = 'hand', kind = 'hand' AND won = 1
                              FROM standings_events WHERE at >= $2 AND at < $3)
                        GROUP BY player_id"
                       totals)
               (list first-whole-day since (* first-whole-day +day-seconds+))))
      (else (values (format "SELECT ~a FROM standings_totals WHERE day = $1" totals)
                    (list +all-time+)))))
  (apply query-rows c
         (format "SELECT t.player_id, COALESCE(pn.name, t.name), points, played, won,
                         hands_played, hands_won, COALESCE(pn.chosen, 0) = 1
                  FROM (~a) t LEFT JOIN player_names pn ON pn.player_id = t.player_id"
                 rows)
         arguments))

;; One-time idempotent backfill so existing completed matches carry into
;; standings_events and player_names on upgrade.
(define (backfill-standings-events! c)
  (when (zero? (query-value c "SELECT COUNT(*) FROM standings_events"))
    (call-with-transaction
     c
     (λ ()
       (for ([row (query-rows c "SELECT id, name, updated_at FROM players")])
         (upsert-player-name! c (vector-ref row 0) (vector-ref row 1) (vector-ref row 2)))
       (for ([row (query-rows c "SELECT ended_at, winner, evens, odds, members FROM matches")])
         (let* ((ended-at (vector-ref row 0))
                (winner-s (vector-ref row 1))
                (evens (vector-ref row 2))
                (odds (vector-ref row 3))
                (members-raw (with-handlers ((exn:fail? (λ (_) '())))
                               (read (open-input-string (vector-ref row 4)))))
                (members (if (list? members-raw) members-raw '()))
                (human-count (count (λ (e) (not (bot-email? e))) members))
                (classic? (>= (max evens odds) 6))
                (base (if classic? +match-win-classic-points+ +match-win-quick-points+))
                (bonus (if (>= human-count 2) +human-opponent-bonus+ 0)))
           (for ([email members]
                 [seat (in-naturals)]
                 #:unless (bot-email? email))
             (let* ((id (email->player-id email))
                    (name (email->player-name email))
                    (won? (eq? (even? seat) (string=? winner-s "evens")))
                    (pts (if won? (+ base bonus) 0)))
               (upsert-player-name! c id name ended-at)
               (query-exec c
                           "INSERT INTO standings_events
                            (player_id, name, at, kind, won, points, humans)
                            VALUES ($1, $2, $3, 'match', $4, $5, $6)"
                           id name ended-at (if won? 1 0) pts human-count)))))))))

;; ---------------------------------------------------------------------
;; player keys: everyone at a table sees everyone's email, so an email alone
;; proves nothing. Each app makes a random key on the device and sends it with
;; connect-user. The first key an id arrives with is the id's for good, and
;; only its hash is kept. An id that has never had a key still connects
;; without one: Android apps from before keys send none.

(define +player-key-length+ '(16 . 200)) ; fewest and most characters

(define (player-key? key)
  (and (string? key)
       (<= (car +player-key-length+) (string-length key) (cdr +player-key-length+))))

;; keys are long and random, so a plain hash can't be guessed back
(define (key-hash key)
  (bytes->hex-string (sha256-bytes (string->bytes/utf-8 key))))

;; player id -> key hash, only while storage is off
(define *unsaved-keys* (make-hash))
(define *unsaved-keys-lock* (make-semaphore 1))

;; May whoever holds this key (#f: none sent) play as this email?
;; 'ok, 'refused, or 'unavailable when the keys can't be read just now.
;; allow-unproven? is asked about an id that has no key yet, which would be
;; taken on trust; when it says no, the answer is 'too-many.
(define (claim-player-id! email key #:allow-unproven? (allow-unproven? (λ () #t)))
  (define id (email->player-id email))
  (define sent (and (player-key? key) (key-hash key)))
  (define (decide saved save!)
    (cond
      (saved (if (equal? saved sent) 'ok 'refused))
      ((not (allow-unproven?)) 'too-many)
      (else (when sent (save!)) 'ok)))
  (cond
    ((and key (not sent)) 'refused)
    ((storage-running?)
     (ask 'unavailable
          (λ (c)
            (decide (query-maybe-value
                     c "SELECT key_hash FROM player_keys WHERE player_id = $1" id)
                    (λ ()
                      ;; a full disk must not keep new players out
                      (with-handlers ((exn:fail?
                                       (λ (e)
                                         (displayln (format "player key not saved: ~a"
                                                            (exn-message e))))))
                        (query-exec c "INSERT INTO player_keys (player_id, key_hash, created_at)
                                       VALUES ($1, $2, $3)"
                                    id sent (current-seconds))))))))
    (else
     (call-with-semaphore
      *unsaved-keys-lock*
      (λ ()
        (decide (hash-ref *unsaved-keys* id #f)
                (λ () (hash-set! *unsaved-keys* id sent))))))))

;; ---------------------------------------------------------------------
;; live matches: one row per running match, replaced wholesale at match
;; start and after every hand — restores resume at the top of a hand, so
;; a hand interrupted by a crash is simply re-dealt

(define (save-live-match! room snapshot)
  (let ((room-s (format "~a" room))
        (snapshot-s (format "~s" snapshot))
        (now (current-seconds)))
    (post! (λ (c)
             (query-exec c
                         "INSERT INTO live_matches (room, snapshot, updated_at)
                          VALUES ($1, $2, $3)
                          ON CONFLICT(room) DO UPDATE
                          SET snapshot = $2, updated_at = $3"
                         room-s snapshot-s now)))))

(define (clear-live-match! room)
  (let ((room-s (format "~a" room)))
    (post! (λ (c)
             (query-exec c "DELETE FROM live_matches WHERE room = $1" room-s)))))

;; list of snapshot s-expressions, oldest first
(define (load-live-matches) (map cdr (load-live-rows)))

;; the same as ((saved-at . snapshot) …). A row that can't be read must not keep
;; the others from being restored, now or at any later start, so it goes.
(define (load-live-rows)
  (ask '()
       (λ (c)
         (for*/list ((row (query-rows c "SELECT room, snapshot, updated_at FROM live_matches
                                         ORDER BY updated_at ASC, rowid ASC"))
                     (snapshot (in-value (read-snapshot (vector-ref row 1))))
                     #:when (or snapshot
                                (begin
                                  (displayln "a saved match can't be read: dropped")
                                  (query-exec c "DELETE FROM live_matches WHERE room = $1"
                                              (vector-ref row 0))
                                  #f)))
           (cons (vector-ref row 2) snapshot)))))

;; the alist, or #f for anything else
(define (read-snapshot text)
  (define snapshot
    (with-handlers ((exn:fail? (λ (_) #f)))
      (read (open-input-string text))))
  (and (list? snapshot) (andmap pair? snapshot) (assq 'room snapshot) snapshot))

;; ---------------------------------------------------------------------
;; history: every finished hand and match credits every human seated at the
;; table (bots never earn points). Table Points reward both active hand play
;; (+2/hand won) and match wins (+10 Quick / +15 Classic, +5 human bonus).

(define (record-hand! bid-winner made? member-emails #:at [at (current-seconds)])
  (let* ((human-count (count (λ (e) (not (bot-email? e))) member-emails))
         (humans (for/list ((email member-emails)
                            (seat (in-naturals))
                            #:unless (bot-email? email))
                   (let* ((bidder-team? (eq? (even? seat) (even? bid-winner)))
                          (won? (if bidder-team? made? (not made?))))
                     (list (email->player-id email)
                           (email->player-name email)
                           (if won? 1 0)
                           (if won? +hand-win-points+ 0))))))
    (when (pair? humans)
      (post!
       (λ (c)
         (call-with-transaction
          c
          (λ ()
            (for-each
             (λ (entry)
               (match entry
                 ((list id name won pts)
                  (upsert-player-name! c id name at)
                  (query-exec c
                              "INSERT INTO standings_events
                               (player_id, name, at, kind, won, points, humans)
                               VALUES ($1, $2, $3, 'hand', $4, $5, $6)"
                              id name at won pts human-count))))
             humans))))))))

(define (record-match! room started-at hands winner evens odds member-emails
                       #:target [target 6]
                       #:at [now (current-seconds)])
  (let* ((room-s (format "~a" room))
         (winner-s (format "~a" winner))
         (members-s (format "~s" (map (λ (m) (format "~a" m)) member-emails)))
         (human-count (count (λ (e) (not (bot-email? e))) member-emails))
         (base (if (>= target 6) +match-win-classic-points+ +match-win-quick-points+))
         (bonus (if (>= human-count 2) +human-opponent-bonus+ 0))
         (humans (for/list ((email member-emails)
                            (seat (in-naturals))
                            #:unless (bot-email? email))
                   (let ((won (if (eq? (even? seat) (eq? winner 'evens)) 1 0)))
                     (list (email->player-id email)
                           (email->player-name email)
                           won
                           (if (= won 1) (+ base bonus) 0))))))
    (post!
     (λ (c)
       (call-with-transaction
        c
        (λ ()
          (query-exec c
                      "INSERT INTO matches
                       (room, started_at, ended_at, hands, winner, evens, odds, members)
                       VALUES ($1, $2, $3, $4, $5, $6, $7, $8)"
                      room-s started-at now hands winner-s evens odds members-s)
          (for-each
           (λ (entry)
             (match entry
               ((list id name won pts)
                (upsert-player-name! c id name now)
                (query-exec c
                            "INSERT INTO players (id, name, played, won, updated_at)
                             VALUES ($1, $2, 1, $3, $4)
                             ON CONFLICT(id) DO UPDATE
                             SET name = $2,
                                 played = played + 1,
                                 won = won + $3,
                                 updated_at = $4"
                            id name won now)
                (query-exec c
                            "INSERT INTO standings_events
                             (player_id, name, at, kind, won, points, humans)
                             VALUES ($1, $2, $3, 'match', $4, $5, $6)"
                            id name now won pts human-count))))
           humans)
          (for* ((one humans) (other humans) #:unless (equal? (car one) (car other)))
            (query-exec c "INSERT OR IGNORE INTO played_together VALUES ($1, $2)"
                        (car one) (car other)))))))))

;; ---------------------------------------------------------------------
;; the players list. Everything here goes by player id (email->player-id), but
;; what is sent to an app holds only public ids. Nobody is in the list before
;; their own app has asked for it, without a name, or after they hide.
;;
;; The queries say ?1 and not $1: SQLite counts $1, $2 in the order they appear,
;; whatever their numbers.

(define +listed-days+ 3)       ; away this long: not shown any more, so "2 days ago" is the oldest
(define +players-shown+ 60)
(define +invite-days+ 7)       ; an invite waits this long
(define +invites-a-day+ 10)    ; that one player may leave
(define +pushes-a-day+ 3)      ; that one phone gets
(define +phones+ 5)            ; that one player may have
(define +quiet-from+ 23)       ; no notifications from this hour
(define +quiet-until+ 8)       ; to this one, where the player is

(define (new-public-id) (string-append "p" (bytes->hex-string (crypto-random-bytes 8))))

;; they are here now
(define (player-seen! id #:at [now (current-seconds)])
  (post! (λ (c)
           (query-exec c "INSERT INTO directory (player_id, public_id, seen_at) VALUES (?1, ?2, ?3)
                          ON CONFLICT(player_id) DO UPDATE SET seen_at = MAX(seen_at, ?3)"
                       id (new-public-id) now)
           (query-exec c "UPDATE reminders SET back = 1 WHERE player_id = ?1 AND at <= ?2 AND at > ?3"
                       id now (- now 86400)))))

;; shown to others and open to invites, or neither
(define (list-player! id listed?)
  (post! (λ (c)
           (query-exec c "UPDATE directory SET listed = ?2 WHERE player_id = ?1" id (if listed? 1 0)))))

;; a name as others see it, or #f for someone who has none
(define (listed-name name chosen)
  (and (string? name) (not (unnamed-player? name)) (shown-name name (eqv? chosen 1))))

;; (list public-id name-or-#f listed?), or #f for someone who isn't in it
(define (player-card id)
  (ask #f (λ (c)
            (match (query-maybe-row
                    c "SELECT d.public_id, n.name, n.chosen, d.listed FROM directory d
                       LEFT JOIN player_names n ON n.player_id = d.player_id WHERE d.player_id = ?1" id)
              ((vector public name chosen listed) (list public (listed-name name chosen) (= listed 1)))
              (_ #f)))))

;; the id behind a public id, when this viewer may invite them: listed, and
;; neither has blocked the other
(define (player-behind public-id viewer)
  (ask #f (λ (c)
            (query-maybe-value
             c "SELECT d.player_id FROM directory d
                WHERE d.public_id = ?1 AND d.listed = 1 AND d.player_id <> ?2
                  AND NOT EXISTS (SELECT 1 FROM blocks b
                                  WHERE (b.player_id = ?2 AND b.blocked_id = d.player_id)
                                     OR (b.player_id = d.player_id AND b.blocked_id = ?2))"
             public-id viewer))))

;; Everyone this viewer may see, as (id . fields): the ones who are here first,
;; then those who were here last. here: id -> status, for whoever is connected.
(define (players-for viewer here #:at [now (current-seconds)])
  (define rows
    (ask '()
         (λ (c)
           (query-rows
            c "SELECT d.player_id, d.public_id, n.name, n.chosen, d.seen_at,
                      EXISTS (SELECT 1 FROM played_together t
                              WHERE t.player_id = ?1 AND t.other_id = d.player_id),
                      EXISTS (SELECT 1 FROM left_invites i
                              WHERE i.from_id = ?1 AND i.to_id = d.player_id AND i.at > ?3)
               FROM directory d JOIN player_names n ON n.player_id = d.player_id
               WHERE d.listed = 1 AND d.player_id <> ?1 AND d.seen_at > ?2
                 AND NOT EXISTS (SELECT 1 FROM blocks b
                                 WHERE (b.player_id = ?1 AND b.blocked_id = d.player_id)
                                    OR (b.player_id = d.player_id AND b.blocked_id = ?1))
               ORDER BY d.seen_at DESC"
            viewer (- now (* +listed-days+ 86400)) (- now 86400)))))
  (define shown
    (for*/list ((row rows)
                (name (in-value (listed-name (vector-ref row 2) (vector-ref row 3))))
                #:when name)
      (define id (vector-ref row 0))
      (define status (hash-ref here id 'away))
      (cons id
            `((id . ,(vector-ref row 1))
              (name . ,name)
              (status . ,status)
              (ago . ,(if (eq? status 'away) (max 0 (- now (vector-ref row 4))) 0))
              (together . ,(= 1 (vector-ref row 5)))
              (invited . ,(= 1 (vector-ref row 6)))))))
  (define (rank entry)
    (case (cdr (assq 'status (cdr entry))) ((available) 0) ((away) 2) (else 1)))
  (define sorted (sort shown < #:key rank))
  (take sorted (min +players-shown+ (length sorted))))

;; viewer id -> how many of the people here they may see
(define (online-counts viewers here-ids)
  (define-values (shown blocks)
    (match (ask #f (λ (c)
                     (cons (query-rows c "SELECT d.player_id, n.name, n.chosen FROM directory d
                                          JOIN player_names n ON n.player_id = d.player_id
                                          WHERE d.listed = 1")
                           (query-rows c "SELECT player_id, blocked_id FROM blocks"))))
      ((cons people blocks)
       (values (for/set ((row people) #:when (listed-name (vector-ref row 1) (vector-ref row 2)))
                 (vector-ref row 0))
               (for*/set ((row blocks)
                          (pair (list (cons (vector-ref row 0) (vector-ref row 1))
                                      (cons (vector-ref row 1) (vector-ref row 0)))))
                 pair)))
      (_ (values (set) (set)))))
  (for/hash ((viewer viewers))
    (values viewer
            (for/sum ((id here-ids))
              (if (and (set-member? shown id)
                       (not (equal? id viewer))
                       (not (set-member? blocks (cons viewer id))))
                  1 0)))))

;; neither sees or can invite the other from now on, and what they left is gone
(define (block-player! id public-id)
  (post! (λ (c)
           (define blocked
             (query-maybe-value c "SELECT player_id FROM directory WHERE public_id = ?1" public-id))
           (when blocked (block! c id blocked)))))

;; the same for someone whose player id we know, as at a table
(define (block-id! id blocked) (post! (λ (c) (block! c id blocked))))

(define (block! c id blocked)
  (unless (equal? blocked id)
    (query-exec c "INSERT OR IGNORE INTO blocks VALUES (?1, ?2)" id blocked)
    (query-exec c "DELETE FROM left_invites
                   WHERE (from_id = ?1 AND to_id = ?2) OR (from_id = ?2 AND to_id = ?1)"
                id blocked)))

;; 'left; 'already when one from the last day is still waiting or was seen;
;; 'too-many when this player has left enough today; #f when storage is off
(define (leave-invite! from to #:at [now (current-seconds)])
  (define yesterday (- now 86400))
  (ask #f (λ (c)
            (query-exec c "DELETE FROM left_invites WHERE at < ?1" (- now (* +invite-days+ 86400)))
            (cond
              ((query-maybe-value c "SELECT 1 FROM left_invites
                                     WHERE from_id = ?1 AND to_id = ?2 AND at > ?3"
                                  from to yesterday)
               'already)
              ((>= (query-value c "SELECT COUNT(*) FROM left_invites WHERE from_id = ?1 AND at > ?2"
                                from yesterday)
                   +invites-a-day+)
               'too-many)
              (else
               (query-exec c "INSERT OR REPLACE INTO left_invites (from_id, to_id, at)
                              VALUES (?1, ?2, ?3)"
                           from to now)
               'left)))))

;; the ones waiting for this player that they haven't seen, newest first
(define (left-invites id here #:at [now (current-seconds)])
  (define rows
    (ask '()
         (λ (c)
           (query-rows c "SELECT i.from_id, d.public_id, n.name, n.chosen, i.at
                          FROM left_invites i
                          JOIN directory d ON d.player_id = i.from_id AND d.listed = 1
                          JOIN player_names n ON n.player_id = i.from_id
                          WHERE i.to_id = ?1 AND i.seen = 0 AND i.at > ?2
                          ORDER BY i.at DESC LIMIT 20"
                       id (- now (* +invite-days+ 86400))))))
  (for*/list ((row rows)
              (name (in-value (listed-name (vector-ref row 2) (vector-ref row 3))))
              #:when name)
    `((id . ,(vector-ref row 1))
      (name . ,name)
      (status . ,(hash-ref here (vector-ref row 0) 'away))
      (ago . ,(max 0 (- now (vector-ref row 4)))))))

;; it has been shown. The row stays a while, so that nobody can be asked again by
;; the same player the same day.
(define (forget-left-invite! id from-public-id)
  (post! (λ (c)
           (query-exec c "UPDATE left_invites SET seen = 1 WHERE to_id = ?1 AND from_id =
                            (SELECT player_id FROM directory WHERE public_id = ?2)"
                       id from-public-id))))

;; a phone belongs to whoever played on it last
(define (save-push-token! id token utc-offset #:invites? [invites? #t] #:reminders? [reminders? #f])
  (post! (λ (c)
           (query-exec c "INSERT INTO push_tokens (token, player_id, utc_offset, invites, reminders)
                          VALUES (?1, ?2, ?3, ?4, ?5)
                          ON CONFLICT(token) DO UPDATE
                          SET player_id = ?2, utc_offset = ?3, invites = ?4, reminders = ?5"
                       token id utc-offset (if invites? 1 0) (if reminders? 1 0))
           (query-exec c "DELETE FROM push_tokens WHERE player_id = ?1 AND rowid NOT IN
                            (SELECT rowid FROM push_tokens WHERE player_id = ?1
                             ORDER BY rowid DESC LIMIT ?2)"
                       id +phones+))))

;; id: only when it is theirs; #f: whoever's it is
(define (forget-push-token! token [id #f])
  (post! (λ (c)
           (if id
               (query-exec c "DELETE FROM push_tokens WHERE token = ?1 AND player_id = ?2" token id)
               (query-exec c "DELETE FROM push_tokens WHERE token = ?1" token)))))

;; the phones that may be sent a notification for this player now, and counts it:
;; not at night where they are, and only a few a day
(define (take-push-tokens! id #:at [now (current-seconds)])
  (ask '()
       (λ (c)
         (for*/list ((row (query-rows c "SELECT token, utc_offset, day, sent FROM push_tokens
                                         WHERE player_id = ?1 AND invites = 1" id))
                     (local (in-value (+ now (* 60 (vector-ref row 1)))))
                     (day (in-value (quotient local 86400)))
                     (hour (in-value (quotient (remainder local 86400) 3600)))
                     (sent (in-value (if (= day (vector-ref row 2)) (vector-ref row 3) 0)))
                     #:when (and (<= +quiet-until+ hour) (< hour +quiet-from+)
                                 (< sent +pushes-a-day+)))
           (query-exec c "UPDATE push_tokens SET day = ?2, sent = ?3 WHERE token = ?1"
                       (vector-ref row 0) day (add1 sent))
           (vector-ref row 0)))))

;; --- reminders (reminders.rkt) ---

(define +reminders-from+ 10)     ; the hours they may come, where the player is
(define +reminders-until+ 21)
(define +unanswered+ 3)          ; after so many that didn't bring them back, none

(define (local-time now offset) (+ now (* 60 offset)))
(define (local-hour now offset) (quotient (remainder (local-time now offset) 86400) 3600))
(define (weekday now offset) (modulo (+ 4 (quotient (local-time now offset) 86400)) 7)) ; 0: Sunday

;; the last time it became Friday 18:00 there
(define (weekend-began now offset)
  (define friday (+ (* 86400 (- (quotient (local-time now offset) 86400) (modulo (- (weekday now offset) 5) 7)))
                    (* 18 3600)))
  (- (if (> friday (local-time now offset)) (- friday (* 7 86400)) friday)
     (* 60 offset)))

;; is someone who last played at that time (0: never) in the group?
(define (in-group? group played now offset)
  (define (within? days) (> played (- now (* days 86400))))
  (case group
    ((all) #t)
    ((active-7) (within? 7))
    ((lapsed-7-30) (and (within? 30) (not (within? 7))))
    ((not-this-weekend) (and (within? 30) (< played (weekend-began now offset))))
    ;; the same when Sunday evening has just begun for them: for the one that goes by itself
    ((sunday-evening) (and (= 0 (weekday now offset)) (= 18 (local-hour now offset))
                           (in-group? 'not-this-weekend played now offset)))
    (else #f)))

;; Who in the group gets a reminder now: (values phones counts). phones: their
;; tokens. counts: reason -> players, where 'send is those who get it and the
;; rest are held back. take?: note that they get it, in the same step, so that
;; nobody gets it twice whatever happens next. here: ids of who is in the game.
;; group: a symbol above, or a player's name, who gets it whatever the limits.
(define (take-reminders! group what here #:take? [take? #f] #:at [now (current-seconds)])
  (define (days n) (- now (* n 86400)))
  (define found
    (ask '()
         (λ (c)
           (define rows
             (query-rows
              c "SELECT t.player_id, t.token, t.utc_offset,
                        COALESCE((SELECT MAX(at) FROM standings_events e WHERE e.player_id = t.player_id), 0),
                        (SELECT COUNT(*) FROM reminders r WHERE r.player_id = t.player_id AND r.at > ?1),
                        (SELECT COUNT(*) FROM reminders r WHERE r.player_id = t.player_id AND r.at > ?2),
                        (SELECT COUNT(*) FROM reminders r WHERE r.player_id = t.player_id AND r.at > COALESCE(d.seen_at, 0)),
                        COALESCE(n.name, '')
                 FROM push_tokens t
                 LEFT JOIN directory d ON d.player_id = t.player_id
                 LEFT JOIN player_names n ON n.player_id = t.player_id
                 WHERE t.reminders = 1"
              (days 3) (days 7)))
           (define sorted
             (for/list ((row rows)
                        #:when (if (string? group)
                                   (string=? group (vector-ref row 7))
                                   (in-group? group (vector-ref row 3) now (vector-ref row 2))))
               (match-define (vector id token offset _ in-3 in-7 unanswered _) row)
               (list id token
                     (cond
                       ((string? group) 'send)
                       ((member id here) 'here)
                       ((not (<= +reminders-from+ (local-hour now offset) (sub1 +reminders-until+))) 'night)
                       ((or (> in-3 0) (> in-7 1)) 'recent)
                       ((>= unanswered +unanswered+) 'unanswered)
                       (else 'send)))))
           (when take?
             (for ((id (remove-duplicates (for/list ((entry sorted) #:when (eq? 'send (third entry))) (first entry)))))
               (query-exec c "INSERT INTO reminders (player_id, what, at) VALUES (?1, ?2, ?3)" id what now)))
           sorted)))
  (define counts
    (for/fold ((counts (hasheq))) ((entry (remove-duplicates found #:key first)))
      (hash-update counts (third entry) add1 0)))
  (values (for/list ((entry found) #:when (eq? 'send (third entry))) (second entry))
          counts))

;; kept for 30 days, as the privacy policy says
(define (forget-old-reminders! #:at [now (current-seconds)])
  (post! (λ (c) (query-exec c "DELETE FROM reminders WHERE at < ?1" (- now (* 30 86400))))))

;; the last 30 days, newest first: (list day what sent back)
(define (reminder-results)
  (map vector->list
       (ask '() (λ (c) (query-rows c "SELECT date(at, 'unixepoch'), what, COUNT(*), SUM(back) FROM reminders
                                      GROUP BY 1, 2 ORDER BY 1 DESC, 2")))))

(define (setting name fallback)
  (ask fallback (λ (c) (query-maybe-value c "SELECT value FROM settings WHERE name = ?1" name))))
(define (set-setting! name value)
  (post! (λ (c) (query-exec c "INSERT INTO settings VALUES (?1, ?2)
                               ON CONFLICT(name) DO UPDATE SET value = ?2" name value))))

;; what: sent, accepted, declined, left, pushed
(define (count-invite! what)
  (post! (λ (c)
           (query-exec c "INSERT INTO invites_daily VALUES (date('now'), ?1, 1)
                          ON CONFLICT(day, what) DO UPDATE SET n = n + 1"
                       (format "~a" what)))))

;; today's, as what -> how many
(define (invite-counts)
  (for/hash ((row (ask '() (λ (c) (query-rows c "SELECT what, n FROM invites_daily
                                                 WHERE day = date('now')")))))
    (values (string->symbol (vector-ref row 0)) (vector-ref row 1))))

;; Legacy ((name played won) ...) for older apps (v0.1-v0.4): excludes
;; players without a name and 0-win entries.
(define (leaderboard limit)
  (ask '()
       (λ (c)
         (define named
           (filter (λ (row) (not (unnamed-player? (vector-ref row 0))))
                   (query-rows c
                               "SELECT COALESCE(pn.name, p.name), p.played, p.won, COALESCE(pn.chosen, 0)
                                FROM players p
                                LEFT JOIN player_names pn ON pn.player_id = p.id
                                WHERE p.won > 0
                                ORDER BY p.won DESC, p.played ASC, LOWER(COALESCE(pn.name, p.name)) ASC")))
         (for/list ((row named) (_ (in-range limit)))
           (list (shown-name (vector-ref row 0) (= 1 (vector-ref row 3)))
                 (vector-ref row 1)
                 (vector-ref row 2))))))

(define (empty-standings window-sym display-name named?)
  `((window . ,window-sym)
    (you . ((rank . 0)
            (name . ,display-name)
            (named . ,named?)
            (points . 0)
            (played . 0)
            (won . 0)
            (hands-played . 0)
            (hands-won . 0)))
    (rows . ())))

;; Rich standings for web and Android 0.5+: returns ((window . week|all) (you . alist) (rows . (alist ...))).
;; Server computes ranking, filters unnamed default accounts from the public board,
;; and returns the caller's personal stats even if unranked or outside top N.
;; rename?: save the name in the email as the player's latest. Only for a caller
;; known to be that player.
(define (standings email [window 'week] [limit 20]
                   #:now [now (current-seconds)]
                   #:rename? [rename? #t])
  (let* ((window-sym (if (or (eq? window 'all) (equal? window "all")) 'all 'week))
         (since (and (eq? window-sym 'week) (- now +standings-week-seconds+)))
         (email-s (if (or (string? email) (symbol? email)) (string-trim (format "~a" email)) ""))
         (has-viewer? (and (not (string=? email-s "")) (not (bot-email? email-s))))
         (my-id (and has-viewer? (email->player-id email-s)))
         (my-raw (if has-viewer? (email->player-name email-s) ""))
         (fallback (empty-standings window-sym
                                    (display-player-name my-raw)
                                    (and has-viewer? (not (unnamed-player? my-raw))))))
    (ask fallback
         (λ (c)
           (when (and rename? my-id (not (unnamed-player? my-raw)))
             (upsert-player-name! c my-id my-raw now))
           (define agg (make-hash))
           (for ([row (totals-since c since)])
             (hash-set! agg (vector-ref row 0) (vector->list row)))
           (define (entry-name e) (shown-name (second e) (= 1 (eighth e))))
           (define public-eligible
             (filter (λ (e)
                       (and (> (third e) 0)
                            (not (unnamed-player? (second e)))))
                     (hash-values agg)))
           (define sorted
             (sort public-eligible
                   (λ (a b)
                     (cond
                       ((not (= (third a) (third b))) (> (third a) (third b)))
                       ((not (= (fifth a) (fifth b))) (> (fifth a) (fifth b)))
                       ((not (= (seventh a) (seventh b))) (> (seventh a) (seventh b)))
                       (else (string-ci<? (entry-name a) (entry-name b)))))))
           (define rank-by-id (make-hash))
           (for ([e sorted] [i (in-naturals 1)])
             (hash-set! rank-by-id (first e) i))
           (define top-rows
             (for/list ([e (take sorted (min limit (length sorted)))]
                        [i (in-naturals 1)])
               `((rank . ,i)
                 (name . ,(entry-name e))
                 (points . ,(third e))
                 (played . ,(fourth e))
                 (won . ,(fifth e))
                 (hands-won . ,(seventh e))
                 (is-you . ,(and my-id (string=? (first e) my-id))))))
           ;; (vector name chosen), or #f
           (define my-saved
             (and my-id (query-maybe-row c "SELECT name, chosen FROM player_names WHERE player_id = $1" my-id)))
           (define my-saved-name (and my-saved (vector-ref my-saved 0)))
           (define my-chosen? (and my-saved (= 1 (vector-ref my-saved 1))))
           (define my-entry (and my-id (hash-ref agg my-id #f)))
           (define my-effective-raw
             (cond
               (my-chosen? my-saved-name)
               ((not (unnamed-player? my-raw)) my-raw)
               ((and my-saved-name (not (unnamed-player? my-saved-name))) my-saved-name)
               (my-entry (second my-entry))
               (else my-raw)))
           (define my-named? (and has-viewer? (not (unnamed-player? my-effective-raw))))
           (define my-rank (if my-id (hash-ref rank-by-id my-id 0) 0))
           `((window . ,window-sym)
             (you . ((rank . ,my-rank)
                     (name . ,(shown-name my-effective-raw my-chosen?))
                     (named . ,my-named?)
                     (points . ,(if my-entry (third my-entry) 0))
                     (played . ,(if my-entry (fourth my-entry) 0))
                     (won . ,(if my-entry (fifth my-entry) 0))
                     (hands-played . ,(if my-entry (sixth my-entry) 0))
                     (hands-won . ,(if my-entry (seventh my-entry) 0))))
             (rows . ,top-rows))))))

;; ---------------------------------------------------------------------
;; diagnostics: what the Android app sends so problems on phones we don't
;; have can be fixed (the privacy policy lists what's in one). A report is
;; JSON text, linked to no player. Reports are kept 30 days, and a day holds
;; at most +report-daily-limit+, so a flood can't fill the volume.

(define +report-max-length+ 16384)
(define +report-days+ 30)
(define +report-daily-limit+ 500)

;; #t when queued for storage; #f for something that isn't a report
(define (save-report! body)
  (cond
    ((not (and (string? body)
               (positive? (string-length body))
               (<= (string-length body) +report-max-length+)))
     #f)
    (else
     (let ((now (current-seconds)))
       (post! (λ (c)
                (query-exec c "DELETE FROM reports WHERE received_at < $1"
                            (- now (* +report-days+ 86400)))
                (when (< (query-value c "SELECT COUNT(*) FROM reports
                                         WHERE received_at >= $1"
                                      (- now 86400))
                         +report-daily-limit+)
                  (query-exec c "INSERT INTO reports (received_at, body)
                                 VALUES ($1, $2)"
                              now body))))
       #t))))

;; ((id received-at body) ...), newest first
(define (recent-reports limit)
  (ask '()
       (λ (c)
         (map vector->list
              (query-rows c "SELECT id, received_at, body FROM reports
                             ORDER BY id DESC LIMIT $1"
                          limit)))))

;; ---------------------------------------------------------------------
;; the search log: how Play online searches go, so the wait can be tuned
;; (searches.rkt prints it). A row holds no email, name or player id —
;; only when the search started, how long it waited, how many humans its
;; group had at the end (the searcher included), how it ended, and
;; found-ms-left: the least time left on the clock when another human
;; joined after this searcher (NULL if nobody did), which shows near
;; misses. Rows are kept 30 days.

(define +search-days+ 30)
(define +search-outcomes+
  '(full filled-with-bots bots-now cancelled disconnected))

(define (record-search! started-at waited-ms humans-found outcome
                        (found-ms-left #f))
  (when (memq outcome +search-outcomes+)
    (let ((now (current-seconds))
          (outcome-s (symbol->string outcome))
          (left (or found-ms-left sql-null)))
      (post! (λ (c)
               (query-exec c "DELETE FROM searches WHERE started_at < $1"
                           (- now (* +search-days+ 86400)))
               (query-exec c "INSERT INTO searches
                              (started_at, waited_ms, humans_found, outcome,
                               found_ms_left)
                              VALUES ($1, $2, $3, $4, $5)"
                           started-at waited-ms humans-found outcome-s left))))))

;; ((started-at waited-ms humans-found outcome found-ms-left-or-#f) ...),
;; newest first
(define (recent-searches limit)
  (ask '()
       (λ (c)
         (map (λ (row)
                (match (vector->list row)
                  ((list started waited humans outcome left)
                   (list started waited humans (string->symbol outcome)
                         (if (sql-null? left) #f left)))))
              (query-rows c "SELECT started_at, waited_ms, humans_found,
                                    outcome, found_ms_left
                             FROM searches ORDER BY id DESC LIMIT $1"
                          limit)))))

;; ---------------------------------------------------------------------
;; anonymous match abandonment diagnostics: where and why matches end
;; early (abandonments.rkt prints a per-day summary). No email, name,
;; player id, or room name is stored. Rows are kept 30 days.

(define +abandonment-days+ 30)
(define +abandonment-modes+ '(online private))
(define +abandonment-stages+ '(bidding choosing-trump playing between-hands unknown))
(define +abandonment-reasons+ '(leave disconnect-timeout pause-expired bot-died other))

(define (record-abandonment! platform mode target humans hand-number stage reason duration-s
                             #:at [at (current-seconds)])
  (when (and (memq mode +abandonment-modes+)
             (memq stage +abandonment-stages+)
             (memq reason +abandonment-reasons+))
    (let ((now (current-seconds))
          (plat (normalize-platform platform))
          (mode-s (symbol->string mode))
          (stage-s (symbol->string stage))
          (reason-s (symbol->string reason))
          (dur (max 0 (inexact->exact (round duration-s)))))
      (post! (λ (c)
               (query-exec c "DELETE FROM match_abandonments WHERE at < $1"
                           (- now (* +abandonment-days+ 86400)))
               (query-exec c "INSERT INTO match_abandonments
                              (at, platform, mode, target, humans, hand_number,
                               stage, reason, duration_s)
                              VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9)"
                           at plat mode-s target humans hand-number stage-s reason-s dur))))))

;; ((at platform mode target humans hand-number stage reason duration-s) ...),
;; newest first
(define (recent-abandonments limit)
  (ask '()
       (λ (c)
         (map (λ (row)
                (match (vector->list row)
                  ((list at plat mode target humans hand stage reason dur)
                   (list at plat (string->symbol mode) target humans hand
                         (string->symbol stage) (string->symbol reason) dur))))
              (query-rows c "SELECT at, platform, mode, target, humans,
                                    hand_number, stage, reason, duration_s
                             FROM match_abandonments ORDER BY id DESC LIMIT $1"
                          limit)))))

;; ---------------------------------------------------------------------
;; anonymous platform rollups for Corroded Ops (web vs. android):
;; keyed only by UTC day, platform and the existing random player id —
;; no PII, no cookies, honors app/public/privacy/index.html

(define (normalize-platform p)
  (let ((s (format "~a" p)))
    (cond
      ((equal? s "android") "android")
      ((equal? s "web") "web")
      (else "unknown"))))

(define (utc-day [sec (current-seconds)])
  (let ((d (seconds->date sec #f)))
    (format "~a-~a-~a"
            (date-year d)
            (~a (date-month d) #:min-width 2 #:align 'right #:pad-string "0")
            (~a (date-day d) #:min-width 2 #:align 'right #:pad-string "0"))))

(define (record-session! email platform)
  (unless (bot-email? email)
    (let ((day (utc-day))
          (plat (normalize-platform platform))
          (pid (email->player-id email)))
      (post! (λ (c)
               (query-exec c
                           "INSERT OR IGNORE INTO sessions_daily (day, platform, player_id)
                            VALUES ($1, $2, $3)"
                           day plat pid))))))

;; platforms: list of platform strings for the human seats in the match
;; outcome: 'completed or 'abandoned
(define (record-match-outcome! platforms outcome)
  (let ((day (utc-day))
        (distinct-plats (remove-duplicates (map normalize-platform platforms)))
        (c-inc (if (eq? outcome 'completed) 1 0))
        (a-inc (if (eq? outcome 'abandoned) 1 0)))
    (unless (null? distinct-plats)
      (post! (λ (c)
               (for-each
                (λ (plat)
                  (query-exec c
                              "INSERT INTO match_events_daily (day, platform, completed, abandoned)
                               VALUES ($1, $2, $3, $4)
                               ON CONFLICT(day, platform) DO UPDATE SET
                                 completed = completed + $3,
                                 abandoned = abandoned + $4"
                              day plat c-inc a-inc))
                distinct-plats))))))

(define (safe-parse-json text)
  (with-handlers ((exn:fail? (λ (_) #f)))
    (string->jsexpr text)))

(define (summarize-reports-24h c since-sec)
  (let* ((rows (query-list c "SELECT body FROM reports WHERE received_at >= $1" since-sec))
         (total (length rows))
         (fps-vals '())
         (unsupported 0)
         (legacy 0)
         (gpu-total 0))
    (for-each
     (λ (body)
       (let ((obj (safe-parse-json body)))
         (when (hash? obj)
           (when (or (hash-ref obj 'unsupported #f)
                     (hash-ref obj 'gpu_problem #f)
                     (hash-ref obj 'unsupported_reason #f))
             (set! unsupported (add1 unsupported)))
           (let ((table (hash-ref obj 'table #f)))
             (when (hash? table)
               (let ((fps (hash-ref table 'fps #f)))
                 (when (and (number? fps) (positive? fps))
                   (set! fps-vals (cons fps fps-vals))))
               (let ((path (hash-ref table 'gpu_path #f)))
                 (when (string? path)
                   (set! gpu-total (add1 gpu-total))
                   (when (regexp-match? #rx"1\\.1|legacy|fallback" (string-downcase path))
                     (set! legacy (add1 legacy))))))))))
     rows)
    (values total
            (if (null? fps-vals)
                'null
                (/ (round (* 10.0 (/ (apply + fps-vals) (length fps-vals)))) 10.0))
            unsupported
            (if (zero? gpu-total)
                'null
                (/ (round (* 1000.0 (/ legacy gpu-total))) 10.0)))))

;; the server's memory now, in whole MB: all of the process as Linux counts it
;; (what the machine's limit applies to; null elsewhere), and Racket's own part
(define (megabytes bytes) (quotient bytes 1048576))
(define (process-memory-mb)
  (define status "/proc/self/status")
  (define found
    (and (file-exists? status)
         (regexp-match #px"VmRSS:\\s+(\\d+) kB" (file->string status))))
  (if found (megabytes (* 1024 (string->number (cadr found)))) 'null))
(define (racket-memory-mb) (megabytes (current-memory-use)))

(define (ops-metrics-json live-web live-android live-games uptime-sec)
  (let* ((now (current-seconds))
         (day-today (utc-day now))
         (day-7d (utc-day (- now (* 6 86400))))
         (day-30d (utc-day (- now (* 29 86400))))
         (since-24h (- now 86400))
         (iso-now (parameterize ([date-display-format 'iso-8601])
                    (format "~aZ" (date->string (seconds->date now #f) #t)))))
    (define (platform-stats c plat)
      (define dau (query-value c
                               "SELECT COUNT(DISTINCT player_id) FROM sessions_daily
                                WHERE platform = $1 AND day = $2"
                               plat day-today))
      (define wau (query-value c
                               "SELECT COUNT(DISTINCT player_id) FROM sessions_daily
                                WHERE platform = $1 AND day >= $2"
                               plat day-7d))
      (define mau (query-value c
                               "SELECT COUNT(DISTINCT player_id) FROM sessions_daily
                                WHERE platform = $1 AND day >= $2"
                               plat day-30d))
      (define completed (or (query-value c
                                         "SELECT COALESCE(SUM(completed), 0) FROM match_events_daily
                                          WHERE platform = $1 AND day = $2"
                                         plat day-today)
                            0))
      (define abandoned (or (query-value c
                                         "SELECT COALESCE(SUM(abandoned), 0) FROM match_events_daily
                                          WHERE platform = $1 AND day = $2"
                                         plat day-today)
                            0))
      (values dau wau mau completed abandoned))
    (ask
     (jsexpr->string
      (hasheq 'appId "twenty-eight"
              'generatedAt iso-now
              'windowHours 24
              'health (hasheq 'ok #t 'dbOk #f 'uptimeSec uptime-sec
                              'activeConnections (+ live-web live-android)
                              'liveSessions live-games)
              'byPlatform (hasheq)
              'issues '()
              'custom (hasheq 'liveWeb live-web 'liveAndroid live-android
                              'memoryMb (process-memory-mb)
                              'racketMemoryMb (racket-memory-mb))))
     (λ (c)
       (define-values (w-dau w-wau w-mau w-comp w-aban) (platform-stats c "web"))
       (define-values (a-dau a-wau a-mau a-comp a-aban) (platform-stats c "android"))
       (define-values (reports-24h avg-fps unsupported-24h legacy-pct)
         (summarize-reports-24h c since-24h))
       (define issues
         (if (>= unsupported-24h 1)
             (list (hasheq 'id (format "synth-gpu-unsupported-~a" day-today)
                           'severity (if (>= unsupported-24h 5) "medium" "info")
                           'platform "android"
                           'title (format "~a Android device(s) hit unsupported Vulkan screen" unsupported-24h)
                           'summary (format "~a unsupported-GPU diagnostics reports received in the last 24h (out of ~a total reports)."
                                            unsupported-24h reports-24h)
                           'count unsupported-24h))
             '()))
       (jsexpr->string
        (hasheq
         'appId "twenty-eight"
         'generatedAt iso-now
         'windowHours 24
         'health (hasheq 'ok #t
                         'dbOk #t
                         'uptimeSec uptime-sec
                         'activeConnections (+ live-web live-android)
                         'liveSessions live-games)
         'byPlatform (hasheq
                      'web (hasheq 'dau w-dau
                                   'wau w-wau
                                   'mau w-mau
                                   'coreActions w-comp
                                   'coreActionLabel "matches_completed")
                      'android (hasheq 'dau a-dau
                                       'wau a-wau
                                       'mau a-mau
                                       'coreActions a-comp
                                       'coreActionLabel "matches_completed"
                                       'avgFps avg-fps))
         'issues issues
         'custom (hasheq 'liveWeb live-web
                         'liveAndroid live-android
                         'liveMatches live-games
                         'memoryMb (process-memory-mb)
                         'racketMemoryMb (racket-memory-mb)
                         'reports24h reports-24h
                         'unsupportedGpu24h unsupported-24h
                         'vulkanLegacyPct legacy-pct
                         'abandonedMatchesWeb w-aban
                         'abandonedMatchesAndroid a-aban)))))))

(module+ test
  (require rackunit)

  (define test-db (build-path (find-system-path 'temp-dir)
                              (format "game28-test-~a.db" (current-seconds))))
  (when (file-exists? test-db) (delete-file test-db))

  (test-case "identity extraction"
    (check-equal? (email->player-id "asha-x7k2p9@game.local") "x7k2p9")
    (check-equal? (email->player-name "asha-x7k2p9@game.local") "asha")
    (check-equal? (email->player-name "two-words-ab12cd@game.local") "two-words")
    (check-equal? (email->player-id 'scripted-user) "scripted-user")
    (check-equal? (email->player-name 'scripted-user) "scripted-user"))

  (define key-a (make-string 32 #\a))
  (define key-b (make-string 32 #\b))

  ;; the same rules with storage off and on; ids differ so runs don't meet
  (define (check-player-keys id)
    (define (email slug) (format "~a-~a@game.local" slug id))
    ;; an app from before keys sends none, and may until the id has one
    (check-equal? (claim-player-id! (email "asha") #f) 'ok)
    (check-equal? (claim-player-id! (email "asha") key-a) 'ok "the first key is kept")
    (check-equal? (claim-player-id! (email "asha") key-a) 'ok)
    (check-equal? (claim-player-id! (email "asha") key-b) 'refused)
    (check-equal? (claim-player-id! (email "asha") #f) 'refused)
    ;; the key belongs to the id, whatever name comes with it
    (check-equal? (claim-player-id! (email "birju") key-a) 'ok)
    (check-equal? (claim-player-id! (email "birju") key-b) 'refused)
    ;; things that aren't keys are refused, and never saved
    (for ((junk (list "" "short" 42 '(a) (make-string 201 #\x))))
      (check-equal? (claim-player-id! (format "new-~a9@game.local" id) junk) 'refused))
    (check-equal? (claim-player-id! (format "new-~a9@game.local" id) key-b) 'ok))

  (test-case "player keys hold with storage off"
    (check-player-keys "memkey"))

  (test-case "everything no-ops gracefully before storage starts"
    (check-false (storage-running?))
    (save-live-match! 'a-room '((hand . 1)))
    (clear-live-match! 'a-room)
    (record-match! 'a-room 0 1 'evens 6 0 '(a b c d))
    (check-equal? (load-live-matches) '())
    (check-equal? (leaderboard 10) '())
    (check-equal? (recent-reports 10) '()))

  (storage-start! test-db)

  (test-case "player keys: the first one is the id's, and survives a restart"
    (check-player-keys "dbkey")
    (storage-stop!)
    (storage-start! test-db)
    (check-equal? (claim-player-id! "asha-dbkey@game.local" key-b) 'refused)
    (check-equal? (claim-player-id! "asha-dbkey@game.local" key-a) 'ok))

  (test-case "standings rename a player only for a caller known to be them"
    (define (saved-name)
      (cdr (assq 'name (cdr (assq 'you (standings "player-rename1@game.local"))))))
    (standings "asha-rename1@game.local")
    (check-equal? (saved-name) "Asha")
    (standings "mallory-rename1@game.local" #:rename? #f)
    (check-equal? (saved-name) "Asha"))

  (test-case "live rows round-trip and clear"
    (save-live-match! 'room-a '((room . room-a) (hand . 3) (evens . -2) (odds . 1)))
    (save-live-match! 'room-b '((room . room-b) (hand . 1) (evens . 0) (odds . 0)))
    ;; the second save for the same room replaces the first
    (save-live-match! 'room-a '((room . room-a) (hand . 4) (evens . -2) (odds . 2)))
    (let ((rows (load-live-matches)))
      (check-equal? (length rows) 2)
      (let ((row-a (findf (λ (r) (eq? (cdr (assq 'room r)) 'room-a)) rows)))
        (check-equal? (cdr (assq 'hand row-a)) 4)
        (check-equal? (cdr (assq 'odds row-a)) 2)))
    (clear-live-match! 'room-a)
    (clear-live-match! 'room-b)
    (check-equal? (load-live-matches) '()))

  (test-case "a saved match that can't be read is dropped, and the others stay"
    (save-live-match! 'good '((room . good) (hand . 1)))
    (ask #f (λ (c)
              (for (((room text) '#hash(("cut-short" . "((room . cut") ("no-room" . "((hand . 1))")
                                        ("no-list" . "42"))))
                (query-exec c "INSERT INTO live_matches VALUES ($1, $2, 1)" room text))))
    (check-equal? (load-live-matches) '(((room . good) (hand . 1))))
    (check-equal? (ask #f (λ (c) (query-value c "SELECT COUNT(*) FROM live_matches"))) 1)
    (clear-live-match! 'good))

  (test-case "finished matches build the leaderboard, bots invisible"
    ;; asha (evens, seats 0/2 side) wins twice, badri once; bots never appear
    (record-match! 'r1 100 5 'evens 6 -2
                   '("asha-aaa111@game.local" "badri-bbb222@game.local"
                     "bot-3" "bot-4"))
    (record-match! 'r2 200 4 'evens 6 0
                   '("asha-aaa111@game.local" "bot-5"
                     "bot-6" "badri-bbb222@game.local"))
    (record-match! 'r3 300 7 'odds -4 6
                   '("bot-7" "badri-bbb222@game.local"
                     "asha-aaa111@game.local" "bot-8"))
    ;; unnamed "player" and 0-win players stay off the public leaderboard
    (record-match! 'r0 50 2 'evens 2 0
                   '("player-anon01@game.local" "loser-los001@game.local"
                     "bot-1" "bot-2")
                   #:target 2)
    (let ((rows (leaderboard 10)))
      (check-equal? (length rows) 2)
      ;; asha: won r1 (seat 0, evens won) and r2 (seat 0, evens) = 2 of 3
      (check-equal? (first rows) (list "Asha" 3 2))
      ;; badri: won r3 (seat 1, odds won) = 1 of 3
      (check-equal? (second rows) (list "Badri" 3 1))
      (check-false (findf (λ (r) (regexp-match? #rx"bot" (first r))) rows))))

  (test-case "a name that can't be shown counts as none"
    (define server "server-srv001@game.local")
    (record-match! 'r1 500 1 'evens 2 0 (list server "bot-1" "bot-2" "bot-3") #:target 2)
    (define board (standings server 'all))
    (check-false (cdr (assq 'named (cdr (assq 'you board)))))
    (check-equal? (cdr (assq 'rank (cdr (assq 'you board)))) 0)
    (check-false (findf (λ (row) (member (cdr (assq 'name row)) '("Player" "Server"))) (cdr (assq 'rows board))))
    (check-false (findf (λ (row) (member (car row) '("Player" "Server"))) (leaderboard 50)))
    ;; a name that can be puts them on the board
    (save-player-name! "srv001" "Sera")
    (check-true (cdr (assq 'named (cdr (assq 'you (standings server 'all))))))
    (check-not-false (assoc "Sera" (leaderboard 50))))

  (test-case "a chosen name is shown as written, and the letters in an email don't replace it"
    (define (row-of email)
      (findf (λ (row) (cdr (assq 'is-you row))) (cdr (assq 'rows (standings email 'all)))))
    ;; hidden until now: the email of a name in another script says "player"
    (define meera "player-mee001@game.local")
    (record-match! 'n1 500 1 'evens 2 0 (list meera "bot-1" "bot-2" "bot-3") #:target 2)
    (check-false (row-of meera))
    (save-player-name! "mee001" "മീര")
    (check-equal? (cdr (assq 'name (row-of meera))) "മീര")
    (check-equal? (cdr (assq 'name (cdr (assq 'you (standings meera 'all))))) "മീര")
    (check-true (cdr (assq 'named (cdr (assq 'you (standings meera 'all))))))
    (check-not-false (member (list "മീര" 1 1) (leaderboard 50)))
    (check-equal? (chosen-player-name "mee001") "മീര")
    (save-player-name! "jos001" "jean-josé")
    (record-hand! 0 #t '("jean-jos-jos001@game.local" "bot-1" "bot-2" "bot-3"))
    (standings "jean-jos-jos001@game.local" 'all)
    (check-equal? (cdr (assq 'name (row-of "jean-jos-jos001@game.local"))) "jean-josé")
    (check-false (chosen-player-name "aaa111")))

  (test-case "a rename keeps the history under the latest name"
    (record-match! 'r4 400 3 'evens 6 1
                   '("ashes-aaa111@game.local" "bot-9" "bot-10" "bot-11"))
    (let ((top (first (leaderboard 1))))
      (check-equal? top (list "Ashes" 4 3))))

  (test-case "rich standings: table points, hands, weekly window, and unnamed privacy"
    (let* ((now (current-seconds))
           (old (- now (* 10 86400)))
           (recent (- now 60)))
      ;; Old event (10 days ago): appears in 'all, excluded from 'week
      (record-hand! 0 #t '("kabir-kab001@game.local" "bot-1" "bot-2" "bot-3") #:at old)
      (record-match! 'old-1 old 2 'evens 2 0
                     '("kabir-kab001@game.local" "bot-1" "bot-2" "bot-3")
                     #:target 2 #:at old)
      ;; Recent hand wins for unnamed "player" (still tracked privately in `you`)
      (record-hand! 0 #t '("player-anon02@game.local" "bot-1" "bot-2" "bot-3") #:at recent)
      (record-hand! 0 #t '("player-anon02@game.local" "bot-1" "bot-2" "bot-3") #:at recent)
      (record-hand! 0 #f '("player-anon02@game.local" "bot-1" "bot-2" "bot-3") #:at recent)
      ;; Recent quick match win with another human (10 + 5 = 15 pts)
      (record-match! 'rec-1 recent 3 'evens 2 0
                     '("mira-mir001@game.local" "dev-dev001@game.local" "bot-1" "bot-2")
                     #:target 2 #:at recent)
      ;; Unnamed player sees own 4 pts / 2 hands won, unranked, named=#f, absent from public rows
      (let* ((s (standings "player-anon02@game.local" 'week 20 #:now now))
             (you (cdr (assq 'you s)))
             (rows (cdr (assq 'rows s))))
        (check-equal? (cdr (assq 'window s)) 'week)
        (check-false (cdr (assq 'named you)))
        (check-equal? (cdr (assq 'rank you)) 0)
        (check-equal? (cdr (assq 'points you)) 4)
        (check-equal? (cdr (assq 'hands-played you)) 3)
        (check-equal? (cdr (assq 'hands-won you)) 2)
        (check-false (findf (λ (r) (string-ci=? (cdr (assq 'name r)) "Player")) rows))
        ;; Old kabir event isn't in weekly rows, mira (15 pts) is in weekly rows
        (check-false (findf (λ (r) (string=? (cdr (assq 'name r)) "Kabir")) rows))
        (let ((mira (findf (λ (r) (string=? (cdr (assq 'name r)) "Mira")) rows)))
          (check-not-false mira)
          (check-equal? (cdr (assq 'points mira)) 15)))
      ;; Renaming anon02 to "Zoya" immediately unlocks their public ranking!
      (let* ((s (standings "zoya-anon02@game.local" 'week 20 #:now now))
             (you (cdr (assq 'you s)))
             (rows (cdr (assq 'rows s))))
        (check-true (cdr (assq 'named you)))
        (check-equal? (cdr (assq 'name you)) "Zoya")
        (check-true (> (cdr (assq 'rank you)) 0))
        (let ((zoya (findf (λ (r) (string=? (cdr (assq 'name r)) "Zoya")) rows)))
          (check-not-false zoya)
          (check-true (cdr (assq 'is-you zoya)))
          (check-equal? (cdr (assq 'points zoya)) 4)))
      ;; All-time includes Kabir's 10-day-old match (10 + 2 = 12 pts)
      (let* ((s (standings "kabir-kab001@game.local" 'all 20 #:now now))
             (rows (cdr (assq 'rows s)))
             (kabir (findf (λ (r) (string=? (cdr (assq 'name r)) "Kabir")) rows)))
        (check-equal? (cdr (assq 'window s)) 'all)
        (check-not-false kabir)
        (check-equal? (cdr (assq 'points kabir)) 12)
        (check-true (cdr (assq 'is-you kabir))))))

  ;; the standings as they would be with all the history added up
  (define (added-up c since)
    (query-rows c "SELECT e.player_id, COALESCE(pn.name, MAX(e.name)), SUM(points),
                          SUM(kind = 'match'), SUM(kind = 'match' AND won = 1),
                          SUM(kind = 'hand'), SUM(kind = 'hand' AND won = 1), COALESCE(pn.chosen, 0) = 1
                   FROM standings_events e
                   LEFT JOIN player_names pn ON pn.player_id = e.player_id
                   WHERE at >= $1 GROUP BY e.player_id ORDER BY 1"
                since))
  (define (check-totals now)
    (define (by-id rows) (sort rows string<? #:key (λ (row) (vector-ref row 0))))
    (ask #f (λ (c)
              (check-equal? (by-id (totals-since c #f)) (added-up c 0))
              ;; a week can start at any second of a day
              (for ((since (list (- now +standings-week-seconds+)
                                 (* +day-seconds+ (quotient now +day-seconds+))
                                 (sub1 (* +day-seconds+ (quotient now +day-seconds+)))
                                 (- now 12345) now)))
                (check-equal? (by-id (totals-since c since)) (added-up c since)))
              #t)))

  (test-case "the running totals are what adding up the history gives"
    (define now (current-seconds))
    (for ((_ 300))
      (define at (- now (random (* 12 86400))))
      (define members (for/list ((seat 4))
                        (if (zero? (random 3))
                            "bot-1"
                            (format "~a-tot~a@game.local" (if (zero? (random 4)) "player" "asha")
                                    (random 9)))))
      (record-hand! (random 4) (zero? (random 2)) members #:at at)
      (when (zero? (random 3))
        (record-match! 't at 3 (if (zero? (random 2)) 'evens 'odds) 6 1 members #:at at)))
    (check-true (check-totals now)))

  (test-case "a database from before the totals gets them, whichever version writes to it"
    (define now (current-seconds))
    (ask #f (λ (c)
              (query-exec c "DROP TRIGGER count_standings_event")
              (query-exec c "DROP TABLE standings_totals")))
    (record-hand! 0 #t '("asha-old1@game.local" "bot-1" "bot-2" "bot-3") #:at now)
    (storage-stop!)
    (storage-start! test-db)
    (check-true (check-totals now))
    ;; an older server that comes back for a while only knows the events
    (ask #f (λ (c) (query-exec c "INSERT INTO standings_events
                                  (player_id, name, at, kind, won, points, humans)
                                  VALUES ('old1', 'asha', $1, 'hand', 1, 2, 1)" now)))
    (check-true (check-totals now)))

  (test-case "diagnostics reports: stored newest first, size-checked"
    (check-true (save-report! "{\"report\":1,\"n\":1}"))
    (check-true (save-report! "{\"report\":1,\"n\":2}"))
    (check-false (save-report! ""))
    (check-false (save-report! 42))
    (check-false (save-report! (make-string 16385 #\x)))
    (check-equal? (map caddr (recent-reports 10))
                  '("{\"report\":1,\"n\":2}" "{\"report\":1,\"n\":1}")))

  (test-case "the search log: anonymous rows, newest first, 30 days kept"
    (let ((now (current-seconds)))
      (record-search! (- now 10) 5012 1 'filled-with-bots)
      (record-search! (- now 5) 2400 2 'bots-now 9100)
      (record-search! now 100 1 'not-an-outcome) ; refused
      ;; older than 30 days: swept by the next write
      (record-search! (- now (* 31 86400)) 1000 1 'cancelled)
      (record-search! now 15000 4 'full 2000)
      (check-equal? (recent-searches 10)
                    (list (list now 15000 4 'full 2000)
                          (list (- now 5) 2400 2 'bots-now 9100)
                          (list (- now 10) 5012 1 'filled-with-bots #f)))))

  (test-case "platform sessions, match outcomes, and ops-metrics-json split web vs android"
    (record-session! "asha-aaa111@game.local" "web")
    (record-session! "badri-bbb222@game.local" "web")
    (record-session! "dev-ccc333@game.local" "android")
    (record-session! "bot-1" "web") ; bots ignored
    (record-match-outcome! '("web" "android") 'completed)
    (record-match-outcome! '("web") 'abandoned)
    (save-report! "{\"table\":{\"fps\":58.5,\"gpu_path\":\"vulkan-1.1-fallback\"}}")
    (save-report! "{\"unsupported_reason\":\"missing scalarBlockLayout\"}")
    (let* ((parsed (string->jsexpr (ops-metrics-json 2 1 1 3600)))
           (by-plat (hash-ref parsed 'byPlatform))
           (web (hash-ref by-plat 'web))
           (android (hash-ref by-plat 'android))
           (custom (hash-ref parsed 'custom)))
      (check-equal? (hash-ref parsed 'appId) "twenty-eight")
      (check-equal? (hash-ref web 'dau) 2)
      (check-equal? (hash-ref android 'dau) 1)
      (check-equal? (hash-ref web 'coreActions) 1)
      (check-equal? (hash-ref android 'coreActions) 1)
      (check-equal? (hash-ref android 'avgFps) 58.5)
      (check-equal? (hash-ref custom 'unsupportedGpu24h) 1)
      (check-equal? (hash-ref custom 'abandonedMatchesWeb) 1)
      (check-true (< 0 (hash-ref custom 'racketMemoryMb) 10000))
      (when (file-exists? "/proc/self/status")
        (check-true (<= (hash-ref custom 'racketMemoryMb) (hash-ref custom 'memoryMb))))))

  (test-case "abandonment log: anonymous rows, newest first, 30 days kept"
    (let ((now (current-seconds)))
      (record-abandonment! "android" 'online 2 1 1 'playing 'leave 95 #:at (- now 10))
      (record-abandonment! "web" 'private 6 2 3 'between-hands 'disconnect-timeout 420 #:at (- now 5))
      ;; invalid reason refused
      (record-abandonment! "android" 'online 2 1 1 'playing 'bogus-reason 10 #:at now)
      ;; older than 30 days: swept by the next write
      (record-abandonment! "android" 'online 2 1 1 'bidding 'pause-expired 60
                           #:at (- now (* 31 86400)))
      (record-abandonment! "android" 'online 2 1 2 'bidding 'pause-expired 21600 #:at now)
      (check-equal? (recent-abandonments 10)
                    (list (list now "android" 'online 2 1 2 'bidding 'pause-expired 21600)
                          (list (- now 5) "web" 'private 6 2 3 'between-hands 'disconnect-timeout 420)
                          (list (- now 10) "android" 'online 2 1 1 'playing 'leave 95)))))

  (test-case "the players list: who is in it, in what order, and what it tells"
    (define now (current-seconds))
    (define (public id) (first (player-card id)))
    (define (names viewer here)
      (map (λ (entry) (cdr (assq 'name (cdr entry)))) (players-for viewer here)))
    (for ((id '("dira" "dirb" "dirc" "dird" "dire")) (name '("Ann" "Ben" "Cat" "Dan" "Eve")) (ago (list 0 60 30 90 (+ 60 (* 3 86400)))))
      (save-player-name! id name)
      (player-seen! id #:at (- now ago)))
    (player-seen! "dirx") ; has no name
    (save-player-name! "diry" "Yan") ; never opened the list
    (check-equal? (names "dira" (hash "dird" 'available "dirb" 'in-match)) '("Dan" "Ben" "Cat"))
    (define seen (cdr (assoc "dirc" (players-for "dira" (hash) #:at now))))
    (check-equal? (cdr (assq 'status seen)) 'away)
    (check-equal? (cdr (assq 'ago seen)) 30)
    (check-false (string-contains? (format "~s" (map cdr (players-for "dira" (hash)))) "dir") "no player ids")
    (check-equal? (online-counts '("dira" "dirb") '("dira" "dirb" "dirx" "diry")) (hash "dira" 1 "dirb" 1))
    (check-equal? (player-behind (public "dirb") "dira") "dirb")
    (check-false (player-behind (public "dirb") "dirb") "not yourself")
    (check-false (player-behind "pnobody" "dira"))
    ;; hidden, and back
    (list-player! "dirb" #f)
    (check-equal? (names "dira" (hash)) '("Cat" "Dan"))
    (check-false (player-behind (public "dirb") "dira"))
    (player-seen! "dirb") ; being here doesn't undo it
    (check-equal? (names "dira" (hash)) '("Cat" "Dan"))
    (list-player! "dirb" #t)
    (check-equal? (names "dira" (hash)) '("Ben" "Cat" "Dan"))
    ;; a match makes them acquaintances, bots aside
    (record-match! "t" now 2 'evens 2 0 '("ann-dira@game.local" "ben-dirb@game.local" "bot-1" "bot-2"))
    (check-true (cdr (assq 'together (cdr (assoc "dirb" (players-for "dira" (hash)))))))
    (check-false (cdr (assq 'together (cdr (assoc "dirc" (players-for "dira" (hash)))))))
    ;; blocked: gone for both
    (check-equal? (leave-invite! "dirc" "dira") 'left)
    (block-player! "dira" (public "dirc"))
    (check-equal? (names "dira" (hash)) '("Ben" "Dan"))
    (check-false (member "Ann" (names "dirc" (hash))))
    (check-false (player-behind (public "dira") "dirc"))
    (check-equal? (left-invites "dira" (hash)) '())
    (check-equal? (online-counts '("dirc") '("dira" "dirb")) (hash "dirc" 1)))

  (test-case "invites that wait: one a day to each, a few a day in all, a week at most"
    (define now (current-seconds))
    (define old (- now (* 8 86400)))
    (check-equal? (leave-invite! "dirb" "dira" #:at old) 'left)
    (check-equal? (left-invites "dira" (hash)) '() "too old")
    (check-equal? (leave-invite! "dirb" "dira" #:at (- now 7200)) 'left)
    (check-equal? (leave-invite! "dirb" "dira") 'already)
    (match (left-invites "dira" (hash "dirb" 'available) #:at now)
      ((list invite)
       (check-equal? (cdr (assq 'name invite)) "Ben")
       (check-equal? (cdr (assq 'ago invite)) 7200)
       (check-equal? (cdr (assq 'status invite)) 'available)))
    (forget-left-invite! "dira" (first (player-card "dirb")))
    (check-equal? (left-invites "dira" (hash)) '())
    (check-equal? (leave-invite! "dirb" "dira") 'already "seen, but still today's")
    (check-equal? (for/list ((n 10)) (leave-invite! "dirb" (format "many~a" n)))
                  (append (make-list 9 'left) '(too-many))))

  (test-case "reminders: who is in each group, and who is left alone"
    ;; 1 January 2027 was a Friday
    (define friday 1798761600) ; 00:00 UTC
    (define (at day hour) (+ friday (* 86400 day) (* 3600 hour)))
    (define sunday (at 2 18))
    (define (phones group now #:here (here '()) #:take? (take? #f))
      (define-values (tokens counts) (take-reminders! group "test" here #:take? take? #:at now))
      (values (sort tokens string<?) counts))
    (define (tokens group now #:here (here '()) #:take? (take? #f))
      (let-values (((t _) (phones group now #:here here #:take? take?))) t))
    (define (played! id time)
      (record-hand! 0 #t (list (format "~a-~a@game.local" id id) "bot-1" "bot-2" "bot-3") #:at time))
    (played! "remfri" (at 0 17))  ; just before the weekend
    (played! "remsat" (at 1 12))
    (played! "remold" (at -20 12))
    (for ((id '("remfri" "remsat" "remold" "remnew" "remoff")))
      (player-seen! id #:at (at -20 12))
      (save-push-token! id id 0 #:reminders? (not (equal? id "remoff"))))
    (check-equal? (tokens 'all sunday) '("remfri" "remnew" "remold" "remsat"))
    (check-equal? (tokens 'active-7 sunday) '("remfri" "remsat"))
    (check-equal? (tokens 'lapsed-7-30 sunday) '("remold"))
    (check-equal? (tokens 'not-this-weekend sunday) '("remfri" "remold"))
    (check-equal? (tokens 'sunday-evening sunday) '("remfri" "remold"))
    (check-equal? (tokens 'sunday-evening (sub1 sunday)) '())
    (check-equal? (tokens 'sunday-evening (at 3 18)) '() "Monday")
    (check-equal? (tokens 'nobody-knows sunday) '())
    ;; where they are: 18:00 there is 12:30 UTC
    (for ((id '("remfri" "remold"))) (save-push-token! id id 330 #:reminders? #t))
    (check-equal? (tokens 'sunday-evening (+ (at 2 12) 1800)) '("remold") "17:00 on Friday was their weekend")
    (for ((id '("remfri" "remold"))) (save-push-token! id id 0 #:reminders? #t))
    ;; the hours, and who is here
    (define-values (_ at-night) (phones 'all (at 2 21)))
    (check-equal? at-night (hasheq 'night 4))
    (check-equal? (tokens 'all (at 2 9)) '())
    (check-equal? (tokens 'all sunday #:here '("remfri")) '("remnew" "remold" "remsat"))
    ;; counting takes nothing; taking does, for three days
    (check-equal? (tokens 'sunday-evening sunday #:take? #t) '("remfri" "remold"))
    (define-values (rest counts) (phones 'all (+ sunday 600)))
    (check-equal? rest '("remnew" "remsat"))
    (check-equal? counts (hasheq 'send 2 'recent 2))
    (check-equal? (tokens 'lapsed-7-30 (at 5 17) #:take? #t) '())
    (check-equal? (tokens 'lapsed-7-30 (at 5 19) #:take? #t) '("remold"))
    (check-equal? (tokens 'lapsed-7-30 (at 8 20)) '("remfri" "remsat") "two in a week is the most")
    (check-equal? (tokens 'lapsed-7-30 (at 9 20) #:take? #t) '("remfri" "remold" "remsat"))
    (define-values (none tired) (phones 'lapsed-7-30 (at 9 20 )))
    (check-equal? tired (hasheq 'recent 3))
    (define-values (nobody too-many) (phones 'all (at 20 12)))
    (check-equal? (hash-ref too-many 'unanswered) 1 "three that didn't bring them back")
    (player-seen! "remold" #:at (at 9 21))
    (define-values (back again) (phones 'all (at 20 12)))
    (check-false (hash-ref again 'unanswered #f))
    (check-equal? (apply + (map fourth (reminder-results))) 1 "who came back within a day")
    (forget-old-reminders! #:at (at 33 0))
    (check-equal? (map third (reminder-results)) '(3 1) "30 days")
    ;; by name, whatever the limits
    (save-player-name! "remsat" "Testy")
    (check-equal? (tokens "Testy" (at 2 23)) '("remsat"))
    (check-equal? (setting "x" "off") "off")
    (set-setting! "x" "on")
    (check-equal? (setting "x" "off") "on")
    (check-equal? (take-push-tokens! "remfri" #:at sunday) '("remfri") "invites have their own count")
    (save-push-token! "remfri" "remfri" 0 #:invites? #f #:reminders? #t)
    (check-equal? (take-push-tokens! "remfri" #:at sunday) '())
    (for ((id '("remfri" "remsat" "remold" "remnew" "remoff"))) (forget-push-token! id)))

  (test-case "phones: the last player's, a few notifications a day, none at night"
    (define noon (* 86400 20000)) ; midnight UTC, and noon at +12:00
    (save-push-token! "dira" "phone-1" 720)
    (save-push-token! "dirb" "phone-1" 720)
    (check-equal? (take-push-tokens! "dira" #:at (+ noon 1)) '())
    (check-equal? (for/list ((n 4)) (take-push-tokens! "dirb" #:at (+ noon n)))
                  '(("phone-1") ("phone-1") ("phone-1") ()))
    (check-equal? (take-push-tokens! "dirb" #:at (+ noon 86400)) '("phone-1") "a new day")
    (check-equal? (take-push-tokens! "dirb" #:at (+ noon (* 11 3600))) '() "23:00")
    (check-equal? (take-push-tokens! "dirb" #:at (+ noon 86400 (* 19 3600))) '() "07:00")
    (forget-push-token! "phone-1" "dira")
    (check-equal? (take-push-tokens! "dirb" #:at (+ noon (* 2 86400))) '("phone-1") "not theirs to remove")
    (forget-push-token! "phone-1")
    (check-equal? (take-push-tokens! "dirb" #:at (+ noon (* 3 86400))) '())
    (count-invite! 'sent)
    (count-invite! 'sent)
    (check-equal? (hash-ref (invite-counts) 'sent) 2))

  (test-case "an asker who goes before the answer doesn't stop the jobs after it"
    (let ((asker (thread (λ () (ask #f (λ (_) (sleep 0.2) 'too-late))))))
      (sleep 0.05)
      (kill-thread asker)
      (let ((answer (make-channel)))
        (thread (λ () (channel-put answer (ask #f (λ (_) 'answered)))))
        (check-equal? (sync/timeout 5 answer) 'answered))))

  (storage-stop!)
  (delete-file test-db))
