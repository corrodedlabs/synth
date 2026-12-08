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
         storage-running?
         save-live-match!
         clear-live-match!
         load-live-matches
         record-match!
         leaderboard
         email->player-id
         email->player-name
         save-report!
         recent-reports
         record-search!
         recent-searches
         +search-days+
         record-session!
         record-match-outcome!
         ops-metrics-json)

(require db)
(require json)
(require racket/async-channel)
(require racket/date)
(require racket/list)

;; the worker's job channel, or #f when storage is off
(define *jobs* (box #f))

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

(define (bot-email? email)
  (regexp-match? #rx"^bot-[0-9]+$" (format "~a" email)))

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
       (when reply (channel-put reply result))))))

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
       (let ((reply (make-channel)))
         (async-channel-put jobs (cons reply proc))
         (or (channel-get reply) fallback))))))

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
        (set-box! *jobs* jobs)
        (thread (λ ()
                  (let loop ()
                    (let ((job (async-channel-get jobs)))
                      (cond
                        ((eq? job 'stop) (disconnect connection))
                        (else (run-job connection job)
                              (loop)))))))
        (displayln (format "storage ready at ~a" db-path))))))

;; mainly for tests: flush pending writes and release the file
(define (storage-stop!)
  (let ((jobs (unbox *jobs*)))
    (when jobs
      ;; drain marker: everything queued before this ran first
      (ask #f (λ (_) 'drained))
      (async-channel-put jobs 'stop)
      (set-box! *jobs* #f))))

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
      PRIMARY KEY (day, platform))"))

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
(define (load-live-matches)
  (ask '()
       (λ (c)
         (map (λ (row) (read (open-input-string (vector-ref row 0))))
              (query-rows c "SELECT snapshot FROM live_matches
                             ORDER BY updated_at ASC")))))

;; ---------------------------------------------------------------------
;; history: a finished match credits every human in a FINAL seat (an
;; abandoned seat belongs to its replacement bot, which earns nothing)

(define (record-match! room started-at hands winner evens odds member-emails)
  (let ((room-s (format "~a" room))
        (winner-s (format "~a" winner))
        (members-s (format "~s" (map (λ (m) (format "~a" m)) member-emails)))
        (now (current-seconds))
        (humans (for/list ((email member-emails)
                           (seat (in-naturals))
                           #:unless (bot-email? email))
                  (list (email->player-id email)
                        (email->player-name email)
                        (if (eq? (even? seat) (eq? winner 'evens)) 1 0)))))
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
               ((list id name won)
                (query-exec c
                            "INSERT INTO players (id, name, played, won, updated_at)
                             VALUES ($1, $2, 1, $3, $4)
                             ON CONFLICT(id) DO UPDATE
                             SET name = $2,
                                 played = played + 1,
                                 won = won + $3,
                                 updated_at = $4"
                            id name won now))))
           humans)))))))

;; ((name played won) ...) — most wins first, fewer games breaking ties
(define (leaderboard limit)
  (ask '()
       (λ (c)
         (map (λ (row)
                (list (vector-ref row 0) (vector-ref row 1) (vector-ref row 2)))
              (query-rows c
                          "SELECT name, played, won FROM players
                           ORDER BY won DESC, played ASC, name ASC
                           LIMIT $1"
                          limit)))))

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
              'custom (hasheq 'liveWeb live-web 'liveAndroid live-android)))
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

  (test-case "everything no-ops gracefully before storage starts"
    (check-false (storage-running?))
    (save-live-match! 'a-room '((hand . 1)))
    (clear-live-match! 'a-room)
    (record-match! 'a-room 0 1 'evens 6 0 '(a b c d))
    (check-equal? (load-live-matches) '())
    (check-equal? (leaderboard 10) '())
    (check-equal? (recent-reports 10) '()))

  (storage-start! test-db)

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
    (let ((rows (leaderboard 10)))
      (check-equal? (length rows) 2)
      ;; asha: won r1 (seat 0, evens won) and r2 (seat 0, evens) = 2 of 3
      (check-equal? (first rows) (list "asha" 3 2))
      ;; badri: won r3 (seat 1, odds won) = 1 of 3
      (check-equal? (second rows) (list "badri" 3 1))
      (check-false (findf (λ (r) (regexp-match? #rx"bot" (first r))) rows))))

  (test-case "a rename keeps the history under the latest name"
    (record-match! 'r4 400 3 'evens 6 1
                   '("ashes-aaa111@game.local" "bot-9" "bot-10" "bot-11"))
    (let ((top (first (leaderboard 1))))
      (check-equal? top (list "ashes" 4 3))))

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
      (check-equal? (hash-ref custom 'abandonedMatchesWeb) 1)))

  (storage-stop!)
  (delete-file test-db))
