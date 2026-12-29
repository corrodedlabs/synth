#lang racket

(require rackunit
         rackunit/text-ui
         net/rfc6455
         net/url
         (only-in web-server/http header)
         racket/port
         "./server.rkt"
         (only-in (submod "./server.rkt" user) public-email)
         (submod "./server.rkt" outbox)
         "./client.rkt"
         "./game.rkt"
         "./storage.rkt")

(define *service* #f)

;; off the default port so tests don't collide with a dev server
;; (TEST-PORT lets two checkouts run the suite at once)
(define test-port (or (string->number (or (getenv "TEST-PORT") "")) 18081))

;; a throwaway database per run: matches persist and restore against it
(define test-db (build-path (find-system-path 'temp-dir)
                            (format "game28-itest-~a.db"
                                    (current-inexact-milliseconds))))

(define user1-id 'user1-email)
(define room-name 'my-test-room)

;; --- raw protocol helpers (client.rkt keeps its own private copies) ---

(define (send-msg connection data)
  (ws-send! connection (with-output-to-string (λ () (write data)))))

(define (recv-msg connection)
  (let ((data (ws-recv connection)))
    (cond
      ((eof-object? data) 'connection-closed)
      ((equal? "#<void>" data) #f)
      (else (read (open-input-string data))))))

;; --- scripted match players ---
;;
;; A deterministic human stand-in: bids 16 when opening and passes every
;; raise, picks diamond as trump, always plays the first valid card. Every
;; parsed server message lands in `events` (oldest first) for assertions.
;; Tags in `mute` are recorded but never answered — a player gone AFK.

(struct scripted (email connection events))

;; everyone spawn-scripted ever made, for the "no real ids" test at the end
(define *all-scripted* (box '()))

;; #:smart? plays with the real bot heuristics (and the per-hand memory
;; they need); the default stays rigidly predictable — open at 16, pass
;; every raise, take diamond, first valid card — for the deterministic
;; rotation/arithmetic scenarios.
(define (spawn-scripted email connection
                        #:mute (mute '())
                        #:initial-hand (initial-hand '())
                        #:auto-next? (auto-next? #f)
                        #:smart? (smart? #f))
  (define events (box '()))
  (define hand (box initial-hand))
  (define seen (box '()))
  (define trump (box #f))
  (define chose? (box #f))
  (define exposed? (box #f))
  (define must-trump? (box #f))
  (define (record! message)
    (set-box! events (append (unbox events) (list message))))
  (thread
   (λ ()
     (let loop ()
       (let ((message (recv-msg connection)))
         (cond
           ((eq? message 'connection-closed) (record! 'connection-closed))
           ((not message) (loop))
           (else
            (record! message)
            (when (and (pair? message) (not (memq (car message) mute)))
              (case (car message)
                ((hand)
                 (set-box! hand (append (unbox hand) (caddr message))))
                ((hand-result)
                 ;; a hosting script can keep the match moving by itself
                 (when auto-next?
                   (send-msg connection `(next-hand ,email))))
                ((bid-result)
                 (set-box! seen '())
                 (set-box! exposed? #f)
                 (set-box! must-trump? #f)
                 (unless (unbox chose?) (set-box! trump #f))
                 (set-box! chose? #f))
                ((played)
                 (let ((what (caddr message)))
                   (if (eq? what 'expose-trump)
                       (set-box! exposed? #t)
                       (set-box! seen (cons what (unbox seen))))))
                ((request-bid)
                 (let ((min-bid (cadr message)))
                   (send-msg connection
                             `(put-bid ,email
                                       ,(if smart?
                                            (choose-bid (unbox hand) min-bid)
                                            (if (= min-bid +min-bid+)
                                                +min-bid+
                                                'pass))))))
                ((choose-trump)
                 (let ((suit (if smart?
                                 (choose-trump-suit (unbox hand))
                                 'diamond)))
                   (set-box! trump suit)
                   (set-box! chose? #t)
                   (send-msg connection `(selected-trump ,email ,suit))))
                ((play-card)
                 (let* ((cards-played (cdr (cadr message)))
                        (game-state (cdr (caddr message)))
                        (first-suit (cdr (assoc 'first-suit game-state)))
                        (server-trump (cdr (assoc 'trump-suit game-state)))
                        (choice
                         (if smart?
                             (choose-play (unbox hand) cards-played game-state
                                          #:trump (unbox trump)
                                          #:exposed? (unbox exposed?)
                                          #:seen (unbox seen)
                                          #:must-trump? (unbox must-trump?))
                             (findf (λ (c) (valid-card? c first-suit
                                                        cards-played
                                                        (unbox hand)))
                                    (unbox hand)))))
                   (when server-trump
                     (set-box! trump server-trump)
                     (set-box! exposed? #t))
                   (set-box! must-trump? (eq? choice 'expose-trump))
                   (unless (eq? choice 'expose-trump)
                     (set-box! hand (remove choice (unbox hand))))
                   (send-msg connection `(card-played ,email ,choice))))
                (else (void))))
            (loop)))))))
  (let ((player (scripted email connection events)))
    (set-box! *all-scripted* (cons player (unbox *all-scripted*)))
    player))

;; connects four scripted users and seats them at a new table; returns them
;; in *seat order*, the order of play from the host's left with the host last:
;; (list join3 join2 join1 host). The first to join is the host's partner, so join2 joins first. mute maps email -> muted tags, and
;; hellos email -> (platform version).
(define (seat-scripted-table table-name emails
                             #:mute (mute (hash))
                             #:target (target 6)
                             #:hellos (hellos (hash)))
  (match-let (((list host-email join1 join2 join3) emails))
    (define (fresh email)
      (let ((connection (connect-to-ws)))
        ;; said before connecting, as the apps do
        (when (hash-ref hellos email #f)
          (send-msg connection `(client-hello ,@(hash-ref hellos email)))
          (recv-msg connection))
        (connect-user connection email)
        (cons email connection)))
    (let ((host (fresh host-email)))
      (check-equal? (create-room (cdr host) host-email table-name target)
                    'room-created)
      (let ((joined (map (λ (email)
                           (let ((joiner (fresh email)))
                             ;; consumes the joiner's room-members broadcast;
                             ;; the join is complete server-side by then
                             (join-room (cdr joiner) table-name email)
                             joiner))
                         (list join2 join1 join3))))
        ;; seats: 0 = the last to join … 3 = host
        (map (λ (pair) (spawn-scripted (car pair) (cdr pair)
                                       #:mute (hash-ref mute (car pair) '())))
             (list (caddr joined) (car joined) (cadr joined) host))))))

(define (close-scripted! player)
  (with-handlers ((exn:fail? void))
    (ws-close! (scripted-connection player))))

;; polls a player's event log until extract returns non-#f
(define (await player extract #:timeout (timeout 30) #:label (label 'await))
  (let loop ((waited 0))
    (let ((found (extract (unbox (scripted-events player)))))
      (cond
        (found found)
        ((> waited timeout)
         (error label (format "timed out after ~as; events: ~a"
                              timeout (unbox (scripted-events player)))))
        (else (sleep 0.1) (loop (+ waited 0.1)))))))

(define ((tagged tag) message)
  (and (pair? message) (eq? (car message) tag)))

(define ((events-tagged tag) events)
  (filter (tagged tag) events))

(define (nth-hand-result events n)
  (let ((results ((events-tagged 'hand-result) events)))
    (and (>= (length results) n) (list-ref results (sub1 n)))))

;; (hand-result ((hand . 1) (bidder . 0) …)) → value for key
(define (result-ref result key)
  (cdr (assoc key (cadr result))))

;; reads frames off a raw connection until one satisfies pred
(define (recv-until connection pred #:attempts (attempts 10))
  (let loop ((n attempts))
    (when (zero? n)
      (error 'recv-until "expected frame never arrived"))
    (let ((message (recv-msg connection)))
      (if (and message (pred message))
          message
          (loop (sub1 n))))))

;; an event that gives what thunk returns, however long that takes
(define (thread-result thunk)
  (let ((result (make-channel)))
    (thread (λ () (channel-put result (thunk))))
    result))

;; a server-side connection whose sending is up to the test
(struct fake-connection (send)
  #:methods gen:ws-conn
  ((define (ws-send! c payload
                     #:final-fragment? (_final? #t)
                     #:payload-type (_type 'text)
                     #:flush? (_flush? #t))
     ((fake-connection-send c) payload))))

;; --- Play online helpers ---

;; a connected scripted player, ready to search
(define (online-player email #:mute (mute '()) #:auto-next? (auto-next? #t))
  (let ((connection (connect-to-ws)))
    (connect-user connection email)
    (spawn-scripted email connection #:mute mute #:auto-next? auto-next?)))

;; (search-status ((found . n) (names . (…)) (seconds-left . s))) → value
(define (status-ref status key)
  (cdr (assq key (cadr status))))

(define-test-suite game-tests
  (around
   ;; start server before tests; a short reconnect grace keeps the
   ;; disconnect-abort scenarios fast (production default is much longer)
   (begin (displayln "starting server")
          (putenv "GAME-PORT" (number->string test-port))
          (putenv "RECONNECT-GRACE" "2")
          ;; a seat at a waiting table is given up at once, unless a scenario says
          (putenv "LOBBY-HOLD-SECONDS" "0")
          (storage-start! test-db)
          (set! *service* (start-service test-port))
          (sleep 3))

   ;; test cases
   ;; an installed app states its version; only an old one is turned away
   (test-begin
     (let ((connection (connect-to-ws)))
       (send-msg connection '(client-hello "android" 1))
       (check-equal? (recv-msg connection) '(protocol-ok 1))
       (send-msg connection '(client-hello "android" 0))
       (check-equal? (recv-msg connection) '(update-required 1))
       (send-msg connection '(client-hello "android" "soon"))
       (check-equal? (recv-msg connection) '(update-required 1))
       ;; the socket still works afterwards
       (send-msg connection '(ping))
       (check-equal? (recv-msg connection) 'pong)
       (ws-close! connection)))

   ;; the Android app's diagnostics are stored, and anything else is refused
   (test-begin
     (let ((connection (connect-to-ws)))
       (send-msg connection '(diagnostics "{\"report\":1,\"kind\":\"test\"}"))
       (check-equal? (recv-msg connection) '(done))
       (send-msg connection `(diagnostics ,(make-string 20000 #\x)))
       (check-equal? (recv-msg connection) '(error report-refused))
       (send-msg connection '(diagnostics 42))
       (check-equal? (recv-msg connection) '(error report-refused))
       (send-msg connection '(diagnostics))
       (check-equal? (recv-msg connection) '(error report-refused))
       (ws-close! connection)
       (check-equal? (map caddr (recent-reports 5)) '("{\"report\":1,\"kind\":\"test\"}"))))

   (test-begin
     (let ((connection (connect-to-ws))
           (watcher (connect-to-ws)))
       ;; replies are tagged: (active-rooms <rooms>)
       (check-pred null? (cadr (get-active-rooms connection)))

       (connect-user connection user1-id)
       ;; a connected user on the start screen gets the table list pushed
       ;; whenever it changes — no Refresh clicks needed
       (connect-user watcher 'watcher-email)

       (check-equal? (create-room connection user1-id room-name)
                     'room-created)
       (let ((push (recv-until watcher (tagged 'active-rooms))))
         (check-equal? (length (cadr push)) 1 "creation reaches the watcher"))

       (let ((rooms (cadr (get-active-rooms connection))))
         (check-equal? (length rooms) 1))

       ;; hosting user goes: once their seat is no longer held, the table must
       ;; not outlive them and pollute the room list the later tests assert on
       ;; — and the watcher learns about that live, too
       ;; an invite link asks first, with no user of its own: one seated of four
       (let ((asker (connect-to-ws)))
         (send-msg asker `(room-status ,room-name))
         (check-equal? (recv-until asker (tagged 'room-status)) `(room-status ,room-name open 1 6))
         (send-msg asker '(room-status never-was-a-table))
         (check-equal? (recv-until asker (tagged 'room-status)) '(room-status never-was-a-table gone 0 0))
         (send-msg asker '(room-status))
         (check-equal? (recv-until asker (tagged 'error)) '(error invalid-message))
         (ws-close! asker))
       (ws-close! connection)
       (let ((push (recv-until watcher (λ (m)
                                         (and ((tagged 'active-rooms) m)
                                              (null? (cadr m)))))))
         (check-pred null? (cadr push) "the closed table vanishes live"))
       ;; and once the host has gone, the link says the table was closed
       (send-msg watcher `(room-status ,room-name))
       (check-equal? (recv-until watcher (tagged 'room-status)) `(room-status ,room-name closed 0 0))
       (ws-close! watcher)
       (sleep 0.5)))

   ;; match flow: per-hand game points accumulate and the deal rotates
   (test-begin
     (let* ((players (seat-scripted-table 'match-room
                                          '(match-host match-j1 match-j2 match-j3)))
            (host (last players)))
       ;; a fifth chair does not exist: late joins (stale invite links)
       ;; bounce off the full table instead of wedging the lobby
       (let ((extra (connect-to-ws)))
         (connect-user extra 'match-extra)
         (send-msg extra '(join-room match-room match-extra))
         (check-equal? (recv-until extra (λ (m) (and (pair? m) (eq? (car m) 'error))))
                       '(error room-full))
         (send-msg extra '(room-status match-room))
         (check-equal? (recv-until extra (tagged 'room-status)) '(room-status match-room full 4 6))
         (ws-close! extra)
         (sleep 0.3))

       (send-msg (scripted-connection host) '(start-game match-room))
       ;; once the match is under way, a link to the table says so
       (let* ((asker (connect-to-ws))
              (ask (λ ()
                     (send-msg asker '(room-status match-room))
                     (recv-until asker (tagged 'room-status)))))
         ;; the match thread takes the table a moment after start-game
         (check-equal? (let loop ((tries 20))
                         (let ((reply (ask)))
                           (if (and (eq? (caddr reply) 'full) (> tries 0))
                               (begin (sleep 0.1) (loop (sub1 tries)))
                               reply)))
                       '(room-status match-room playing 4 0))
         (ws-close! asker))

       ;; hand 1: seat 0 opens at 16, everyone passes
       (let ((result (await host (λ (events) (nth-hand-result events 1))
                            #:label 'hand-1)))
         (check-equal? (result-ref result 'hand) 1)
         (check-equal? (result-ref result 'bidder) 0)
         (check-equal? (result-ref result 'bid) 16)
         (check-equal? (result-ref result 'target) +match-target+)
         (let ((made (result-ref result 'made))
               (delta (result-ref result 'delta)))
           (check-equal? delta (if made 1 -1))
           ;; seat 0 is on the evens team; only their score moves
           (check-equal? (result-ref result 'evens) delta)
           (check-equal? (result-ref result 'odds) 0))
         ;; every seat saw the same broadcast
         (check-equal? (await (first players)
                              (λ (events) (nth-hand-result events 1)))
                       result))
       (check-equal? (take ((events-tagged 'bid-placed)
                            (unbox (scripted-events host)))
                           4)
                     '((bid-placed 0 16) (bid-placed 1 pass)
                       (bid-placed 2 pass) (bid-placed 3 pass)))

       ;; emotes: the whitelist broadcasts to every seat, junk and rapid
       ;; repeats are dropped (per-sender cooldown)
       (let ((guest (first players)))
         (send-msg (scripted-connection guest) '(emote match-j3 laugh))
         (send-msg (scripted-connection guest) '(emote match-j3 fire))   ; throttled
         (send-msg (scripted-connection guest) '(emote match-j3 hack!))  ; not a word
         (check-equal? (await host (λ (events) (findf (tagged 'emote-played) events))
                              #:label 'emote-seen)
                       '(emote-played 0 laugh))
         (sleep 0.5)
         (check-equal? (length ((events-tagged 'emote-played)
                                (unbox (scripted-events host))))
                       1
                       "the cooldown swallows the second emote")
         ;; a player can change their mind while the first is still on screen
         (send-msg (scripted-connection guest) '(emote match-j3 wow))
         (sleep 0.3)
         (check-not-false (member '(emote-played 0 wow)
                                  ((events-tagged 'emote-played)
                                   (unbox (scripted-events host))))
                          "half a second on, the next emote goes"))

       ;; a seat whose phone lost its socket and surfaced back on the start
       ;; screen must not get a second life mid-match: opening or joining
       ;; another table under a seated email is refused (the client answers
       ;; the error with a rejoin) — two matches sharing one user struct
       ;; would deal into the same hand and read the same channel
       (let ((seated (caddr players)) ; seat 2 = match-j1
             (onlooker (connect-to-ws)))
         (define (refusals n)
           (await seated
                  (λ (events)
                    (let ((errors ((events-tagged 'error) events)))
                      (and (= (length errors) n) errors)))
                  #:label 'refused-second-life))
         (send-msg (scripted-connection seated) '(make-room match-j1 second-life-room))
         (check-equal? (refusals 1) '((error already-in-match))
                       "make-room is refused while seated in a running match")
         (send-msg (scripted-connection seated) '(join-room match-room match-j1))
         (check-equal? (refusals 2) '((error already-in-match) (error already-in-match))
                       "join-room is refused while seated in a running match")
         (check-pred null?
                     (filter (λ (room)
                               (eq? (cdr (assoc 'name room)) 'second-life-room))
                             (cadr (get-active-rooms onlooker)))
                     "the refused table was never created")
         (ws-close! onlooker)
         (sleep 0.3))

       ;; only the host can advance the match
       (send-msg (scripted-connection host) '(next-hand match-host))

       ;; hand 2: the opener rotates to seat 1 (observed on the wire)
       (let* ((result (await host (λ (events) (nth-hand-result events 2))
                             #:label 'hand-2))
              (evens-after-1 (result-ref
                              (nth-hand-result (unbox (scripted-events host)) 1)
                              'evens))
              (made (result-ref result 'made)))
         (check-equal? (result-ref result 'hand) 2)
         (check-equal? (result-ref result 'bidder) 1)
         (check-equal? (result-ref result 'bid) 16)
         ;; seat 1 is on the odds team: evens carries over, odds moves
         (check-equal? (result-ref result 'evens) evens-after-1)
         (check-equal? (result-ref result 'odds) (if made 1 -1)))
       (check-equal? (list-ref ((events-tagged 'bid-placed)
                                (unbox (scripted-events host)))
                               4)
                     '(bid-placed 1 16))

       ;; the resume row on disk tracks the gate: hand 3 is next, with the
       ;; running scores and every seat
       (let ((result2 (nth-hand-result (unbox (scripted-events host)) 2))
             (rows (load-live-matches)))
         (check-equal? (length rows) 1 "one running match, one resume row")
         (let ((row (first rows)))
           (check-equal? (cdr (assq 'room row)) 'match-room)
           (check-equal? (cdr (assq 'hand row)) 3)
           (check-equal? (cdr (assq 'evens row)) (result-ref result2 'evens))
           (check-equal? (cdr (assq 'odds row)) (result-ref result2 'odds))
           (check-equal? (length (cdr (assq 'members row))) 4)))

       ;; abandon the match (everyone leaves); the abort clears the row
       (for-each close-scripted! players)
       (sleep 4)
       (check-equal? (load-live-matches) '() "abandoned match leaves no row")))

   ;; the host picks the table type: a quick table plays to 2 and says so
   ;; everywhere — the lobby broadcasts, the open-tables list, hand-result,
   ;; and the resume row on disk
   (test-begin
     (let* ((players (seat-scripted-table 'quick-room
                                          '(quick-host quick-j1 quick-j2 quick-j3)
                                          #:target 2))
            (host (last players)))
       (check-pred pair?
                   (await host
                          (λ (events)
                            (findf (λ (m) (and ((tagged 'room-members) m)
                                               (>= (length m) 4)
                                               (equal? (cadddr m) 2)))
                                   events))
                          #:label 'lobby-knows-target))
       (let ((probe (connect-to-ws)))
         (let ((rooms (cadr (get-active-rooms probe))))
           (check-equal? (cdr (assq 'target (first rooms))) 2
                         "the open-tables list shows the table type"))
         (ws-close! probe))
       (send-msg (scripted-connection host) '(start-game quick-room))
       (let ((result (await host (λ (events) (nth-hand-result events 1))
                            #:label 'quick-hand-1)))
         (check-equal? (result-ref result 'target) 2))
       (let ((row (findf (λ (r) (eq? (cdr (assq 'room r)) 'quick-room))
                         (load-live-matches))))
         (check-pred pair? row "the quick match has a resume row")
         (check-equal? (cdr (assq 'target row)) 2
                       "the resume row remembers the table type"))
       (for-each close-scripted! players)
       (sleep 4)))

   ;; a guest dead past their grace at the between-hands gate: the table is
   ;; told who abandoned, and choosing to end the match aborts it
   (test-begin
     (let* ((players (seat-scripted-table 'abort-room
                                          '(abort-host abort-j1 abort-j2 abort-j3)))
            (host (last players))
            (guest (first players)))
       (send-msg (scripted-connection host) '(start-game abort-room))
       (await guest (λ (events) (nth-hand-result events 1)) #:label 'abort-hand-1)
       (close-scripted! guest)
       (check-equal? (await host (λ (events)
                                   (findf (tagged 'seat-abandoned) events))
                            #:label 'guest-abandons)
                     `(seat-abandoned 0 ,(public-email 'abort-j3)))
       (send-msg (scripted-connection host) '(close-game abort-host))
       (check-pred pair?
                   (await host (λ (events)
                                 (findf (tagged 'game-aborted) events))
                          #:label 'game-aborted))
       ;; the table was delisted when the game started and stays gone
       (let ((probe (connect-to-ws)))
         (check-pred null? (cadr (get-active-rooms probe)))
         (ws-close! probe))
       (for-each close-scripted! (remove guest players))
       (sleep 1.5)))

   ;; the HOST dead past grace at the gate — regression for the custodian
   ;; teardown (the match thread is spawned from the host's dispatch) and
   ;; now also for the abandonment flow reaching the guests
   (test-begin
     (let* ((players (seat-scripted-table 'host-abort-room
                                          '(habort-host habort-j1 habort-j2 habort-j3)))
            (host (last players))
            (guest (first players)))
       (send-msg (scripted-connection host) '(start-game host-abort-room))
       (await host (λ (events) (nth-hand-result events 1)) #:label 'habort-hand-1)
       (close-scripted! host)
       (check-equal? (await guest (λ (events)
                                    (findf (tagged 'seat-abandoned) events))
                            #:label 'host-abandons)
                     `(seat-abandoned 3 ,(public-email 'habort-host)))
       (send-msg (scripted-connection guest) '(close-game habort-j3))
       (check-pred pair?
                   (await guest (λ (events)
                                  (findf (tagged 'game-aborted) events))
                          #:label 'host-game-aborted))
       (for-each close-scripted! (remove host players))
       (sleep 1.5)))

   ;; a player who keeps sending an answer that won't do can't keep the table from
   ;; noticing that somebody else has left
   (test-begin
     (let* ((players (seat-scripted-table 'spam-room '(spam-host spam-j1 spam-j2 spam-j3)
                                          #:mute (hash 'spam-j3 '(request-bid))))
            (host (last players))
            (opener (first players)))
       (send-msg (scripted-connection host) '(start-game spam-room))
       (await opener (λ (events) (findf (tagged 'request-bid) events)) #:label 'spam-asked)
       ;; whoever opens the bidding can't pass
       (let ((spam (thread (λ ()
                             (let loop ()
                               (send-msg (scripted-connection opener) '(put-bid spam-j3 pass))
                               (sleep 0.2)
                               (loop))))))
         (sleep 1)
         (send-msg (scripted-connection (caddr players)) '(leave-game spam-j1))
         (check-equal? (await host (λ (events) (findf (tagged 'seat-abandoned) events))
                              #:timeout 5 #:label 'left-despite-spam)
                       `(seat-abandoned 2 ,(public-email 'spam-j1)))
         (kill-thread spam))
       (for-each close-scripted! players)
       (sleep 1.5)))

   ;; the full abandonment arc, while someone ELSE is being waited on: the
   ;; drop is noticed promptly, a bot replaces the seat on request, the
   ;; hand plays out, and a second abandonment answered with close-game
   ;; ends the match for everyone
   (test-begin
     (let* ((players (seat-scripted-table
                      'leave-room
                      '(leave-host leave-j1 leave-j2 leave-j3)
                      ;; seat 0 (the last joiner) goes AFK on the opening
                      ;; bid, parking the game thread on their channel
                      #:mute (hash 'leave-j3 '(request-bid))))
            (host (last players))
            (afk (first players))
            (leaver (caddr players))) ; seat 2, never the active player here
       (send-msg (scripted-connection host) '(start-game leave-room))
       (await afk (λ (events) (findf (tagged 'request-bid) events))
              #:label 'afk-asked)

       ;; an explicit leave skips the grace window entirely
       (send-msg (scripted-connection leaver) '(leave-game leave-j1))
       (check-equal? (await host (λ (events)
                                   (findf (tagged 'seat-abandoned) events))
                            #:timeout 10
                            #:label 'leaver-noticed)
                     `(seat-abandoned 2 ,(public-email 'leave-j1)))

       ;; replace them: the seat becomes a bot, everyone learns the new name
       (send-msg (scripted-connection host) '(replace-with-bot leave-host))
       (let ((replaced (await host (λ (events)
                                     (findf (tagged 'seat-replaced) events))
                              #:label 'seat-replaced)))
         (check-equal? (cadr replaced) 2)
         (check-pred (λ (n) (regexp-match? #rx"^bot-" (format "~a" n)))
                     (caddr replaced))
         (check-equal? (length (cadddr replaced)) 4))

       ;; wake the parked opener — and keep answering on their behalf: the
       ;; replacement bot bids for real, so the auction can come back round
       ;; to the muted seat before it settles
       (send-msg (scripted-connection afk) '(put-bid leave-j3 16))
       (let answer-loop ((answered 1))
         (let* ((events (unbox (scripted-events afk)))
                (asks (length ((events-tagged 'request-bid) events)))
                (settled (findf (tagged 'bid-result) events)))
           (cond
             (settled (void))
             ((> asks answered)
              (send-msg (scripted-connection afk) '(put-bid leave-j3 pass))
              (answer-loop asks))
             (else (sleep 0.2) (answer-loop answered)))))
       (check-pred pair?
                   (await host (λ (events) (nth-hand-result events 1))
                          #:label 'hand-completes-with-bot))

       ;; a second abandonment, answered with close-game, ends the match
       (send-msg (scripted-connection (cadr players)) '(leave-game leave-j2))
       (await host (λ (events)
                     (findf (λ (m) (and ((tagged 'seat-abandoned) m)
                                        (equal? (cadr m) 1)))
                            events))
              #:timeout 10
              #:label 'second-abandonment)
       (send-msg (scripted-connection host) '(close-game leave-host))
       (check-pred pair?
                   (await host (λ (events) (findf (tagged 'game-aborted) events))
                          #:timeout 10
                          #:label 'table-chose-to-end))
       (for-each close-scripted! players)
       (sleep 1.5)))

   ;; a dropped player reconnects mid-hand: the seat survives, the snapshot
   ;; restores their view, the match plays on — and a deliberate leave
   ;; afterwards ignores the grace window entirely
   (test-begin
     (putenv "RECONNECT-GRACE" "30")
     (let* ((players (seat-scripted-table
                      'resume-room
                      '(resume-host resume-j1 resume-j2 resume-j3)
                      ;; park the game on seat 0's opening bid so the drop
                      ;; and the rejoin happen at a known point
                      #:mute (hash 'resume-j3 '(request-bid))))
            (host (last players))
            (afk (first players))
            (dropper (caddr players)) ; seat 2 = resume-j1
            (rejoined #f))
       (send-msg (scripted-connection host) '(start-game resume-room))
       (await afk (λ (events) (findf (tagged 'request-bid) events))
              #:label 'resume-asked)
       (close-scripted! dropper)
       (check-pred pair?
                   (await host (λ (events)
                                 (findf (tagged 'player-disconnected) events))
                          #:label 'drop-noticed))

       ;; reconnect: same email on a fresh socket rebinds the seat
       (let* ((connection (connect-to-ws)))
         (check-equal? (connect-user connection 'resume-j1) 'user-reconnected)
         (send-msg connection '(rejoin resume-j1))
         (let* ((snapshot (recv-until connection (tagged 'game-snapshot)))
                (body (cadr snapshot)))
           (check-equal? (cdr (assoc 'your-seat body)) 2)
           (check-equal? (cdr (assoc 'stage body)) 'bidding)
           (check-equal? (cdr (assoc 'hand-number body)) 1)
           (check-equal? (cdr (assoc 'awaiting body)) 0)
           (check-equal? (cdr (assoc 'request body)) #f)
           (check-equal? (length (cdr (assoc 'your-hand body))) 4)
           (check-equal? (cdr (assoc 'trump body)) #f)
           ;; live again, playing from the restored hand
           (set! rejoined
                 (spawn-scripted 'resume-j1 connection
                                 #:initial-hand (cdr (assoc 'your-hand body))))))
       (check-pred pair?
                   (await host (λ (events)
                                 (findf (tagged 'player-reconnected) events))
                          #:label 'return-noticed))

       ;; wake the parked opener; the hand must now play out normally for
       ;; everyone, the reconnected seat included
       (send-msg (scripted-connection afk) '(put-bid resume-j3 16))
       (check-pred pair?
                   (await host (λ (events) (nth-hand-result events 1))
                          #:label 'resumed-hand-result))
       (check-pred pair?
                   (await rejoined (λ (events) (nth-hand-result events 1))
                          #:label 'rejoiner-sees-result))

       ;; leaving on purpose skips the grace: the table is asked at once,
       ;; and closing ends the match despite the long reconnect window
       (send-msg (scripted-connection host) '(leave-game resume-host))
       (check-pred pair?
                   (await afk (λ (events) (findf (tagged 'seat-abandoned) events))
                          #:timeout 10
                          #:label 'leave-asks-immediately))
       (send-msg (scripted-connection afk) '(close-game resume-j3))
       (check-pred pair?
                   (await afk (λ (events) (findf (tagged 'game-aborted) events))
                          #:timeout 10
                          #:label 'closing-ends-the-match))
       (close-scripted! rejoined)
       (for-each close-scripted! players)
       (sleep 1.5))
     (putenv "RECONNECT-GRACE" "2"))

   ;; knowing a player's email must not be enough to see their cards, act for
   ;; them or take their seat
   (test-begin
     (let* ((victim "victim-seatkey@game.local")
            (key (make-string 32 #\k))
            (owner (connect-to-ws))
            (stranger (connect-to-ws))
            ;; the stranger's reply, past any table list pushed meanwhile
            (reply-to (λ (message)
                        (send-msg stranger message)
                        (recv-until stranger (λ (m) (not ((tagged 'active-rooms) m)))))))
       (check-equal? (connect-user owner victim #:key key) 'user-connected)
       (check-equal? (create-room owner victim 'key-room 2) 'room-created)
       (let ((player (spawn-scripted victim owner #:mute '(request-bid))))
         ;; a connection that never said who it is speaks for nobody
         (check-equal? (reply-to `(rejoin ,victim)) '(error user-not-connected))
         (check-equal? (reply-to '(make-room nobody-here ghost-room))
                       '(error user-not-connected))
         (check-equal? (reply-to '(add-bot-to-room key-room)) '(error not-host))
         ;; nor can it become somebody else, by any name with their id in it
         (check-equal? (connect-user stranger victim) '(error wrong-player-key))
         (check-equal? (connect-user stranger victim #:key (make-string 32 #\z))
                       '(error wrong-player-key))
         (check-equal? (connect-user stranger "other-seatkey@game.local")
                       '(error wrong-player-key))
         (check-equal? (connect-user stranger 'bot-1) '(error wrong-player-key))
         (check-equal? (connect-user stranger '(a list)) '(error invalid-message))
         (check-equal? (reply-to `(rejoin ,victim)) '(error user-not-connected)
                       "a refused connection is still nobody")
         (check-equal? (map (λ (room) (cdr (assq 'host room)))
                            (cadr (get-active-rooms stranger)))
                       (list (public-email victim))
                       "the list of tables still works, without the host's real email")
         (check-equal? (reply-to `(leave-game ,victim)) '(error user-not-connected))

         ;; as a player in their own right, they still act only for themselves
         (check-equal? (connect-user stranger 'mallory) 'user-connected)
         (check-equal? (reply-to '(start-game key-room)) '(error not-host))
         (check-equal? (reply-to '(add-bot-to-room key-room)) '(error not-host))
         (check-equal? (reply-to `(kick-from-room key-room ,victim ,victim))
                       '(error not-your-player))
         (check-equal? (reply-to `(leave-room key-room ,victim)) '(error not-your-player))

         ;; the owner's own messages go through: the match reaches their bid
         (for ((_ 3)) (send-msg owner '(add-bot-to-room key-room)))
         (await player
                (λ (events)
                  (findf (λ (m) (and ((tagged 'room-members) m)
                                     (= (length (caddr m)) 4)))
                         events))
                #:label 'key-room-full)
         (send-msg owner '(start-game key-room))
         (await player (λ (events) (findf (tagged 'request-bid) events))
                #:label 'key-room-bid)
         (for ((message `((rejoin ,victim)
                          (put-bid ,victim pass)
                          (leave-game ,victim)
                          (emote ,victim laugh)
                          (close-game ,victim))))
           (check-equal? (reply-to message) '(error not-your-player)))

         ;; the owner's page reloads: with their key, the seat is still theirs
         ;; and still waiting on the bid nobody else could make
         (let ((reloaded (connect-to-ws)))
           (check-equal? (connect-user reloaded victim) '(error wrong-player-key))
           (check-equal? (connect-user reloaded victim #:key key) 'user-reconnected)
           (send-msg reloaded `(rejoin ,victim))
           (let ((body (cadr (recv-until reloaded (tagged 'game-snapshot)))))
             (check-equal? (cdr (assoc 'your-seat body)) 3)
             (check-equal? (length (cdr (assoc 'your-hand body))) 4)
             (check-equal? (cdr (assoc 'awaiting body)) 3))
           (send-msg reloaded `(leave-game ,victim))
           (recv-until reloaded (tagged 'game-aborted) #:attempts 30)
           (ws-close! reloaded))
         (ws-close! stranger)
         (close-scripted! player)
         (sleep 1))))

   ;; a server restart: a synthetic resume row becomes a running match —
   ;; ghost seats wait inside their grace, a fresh bot fills the bot seat,
   ;; and a returning player rejoins straight into the restored hand with
   ;; the carried score
   (test-begin
     (putenv "RECONNECT-GRACE" "30")
     (save-live-match! 'restore-room
                       '((room . restore-room)
                         (started . 12345)
                         (hand . 3)
                         (evens . -2)
                         (odds . 1)
                         (target . 5)
                         (members . ((rest-j3 . #f) (rest-j2 . #f)
                                     (ignored-bot . #t) (rest-host . #f)))))
     ;; make sure the row is flushed, then restore from it
     (check-equal? (length (load-live-matches)) 1)
     (restore-live-matches!)
     (sleep 0.5)

     ;; the owner of a ghost seat comes back: same email, fresh socket
     (let ((connection (connect-to-ws)))
       (check-equal? (connect-user connection 'rest-host) 'user-reconnected)
       (send-msg connection '(rejoin rest-host))
       (let* ((snapshot (recv-until connection (tagged 'game-snapshot)))
              (body (cadr snapshot)))
         (check-equal? (cdr (assoc 'your-seat body)) 3)
         (check-equal? (cdr (assoc 'hand-number body)) 3)
         (check-equal? (cdr (assoc 'evens body)) -2)
         (check-equal? (cdr (assoc 'odds body)) 1)
         (check-equal? (cdr (assoc 'target body)) 5
                       "the restored match keeps its own table type")
         (check-equal? (cdr (assoc 'stage body)) 'bidding)
         ;; hand 3's first four cards were dealt by the restored thread
         (check-equal? (length (cdr (assoc 'your-hand body))) 4)
         ;; seat 2 is a fresh bot now
         (check-pred (λ (m) (regexp-match? #rx"^bot-" (format "~a" (caddr m))))
                     (cdr (assoc 'members body))))
       ;; the lone returner walks out again: no other live human → the
       ;; restored match closes and its row is gone
       (send-msg connection '(leave-game rest-host))
       (check-equal? (for/or ((_ 45))
                       (sleep 1)
                       (and (null? (load-live-matches)) 'gone))
                     'gone "closed restore leaves no row")
       (ws-close! connection))
     (putenv "RECONNECT-GRACE" "2"))

   ;; MATCH-TARGET=0 ends the match after exactly one hand, whatever the
   ;; cards: a made bid lifts the bidders to the target, a set leaves the
   ;; defenders already on it. (Target 1 would be probabilistic — under
   ;; +1/−1 scoring a team of random players may never climb to +1.)
   (test-begin
     (putenv "MATCH-TARGET" "0")
     (let* ((players (seat-scripted-table 'target-room
                                          '(target-host target-j1 target-j2 target-j3)))
            (host (last players)))
       (send-msg (scripted-connection host) '(start-game target-room))
       (let* ((over (await host (λ (events) (findf (tagged 'match-over) events))
                           #:label 'match-over))
              (body (cadr over))
              (result (nth-hand-result (unbox (scripted-events host)) 1))
              (made (result-ref result 'made)))
         (check-equal? (result-ref result 'target) 0)
         (check-equal? (cdr (assoc 'hands body)) 1)
         (check-equal? (cdr (assoc 'winner body)) (if made 'evens 'odds))
         ;; match-over repeats the totals the final hand-result reported
         (check-equal? (cdr (assoc 'evens body)) (result-ref result 'evens))
         (check-equal? (cdr (assoc 'odds body)) (result-ref result 'odds)))

       ;; the finished match is in the books: the two winners are on both
       ;; the legacy leaderboard and the new standings (with hand + match + human bonus points)
       (sleep 0.5)
       (let ((probe (connect-to-ws)))
         (send-msg probe '(get-leaderboard))
         (let* ((reply (recv-until probe (tagged 'leaderboard)))
                (rows (cadr reply)))
           (check-equal? (length rows) 2 "only the two winning humans appear on legacy leaderboard")
           (for-each (λ (r)
                       (check-equal? (second r) 1 "one match played")
                       (check-equal? (third r) 1 "one match won"))
                     rows))
         ;; someone else asking gets the board, but not this player's figures
         (send-msg probe '(get-standings "target-host" week))
         (let ((you (cdr (assoc 'you (cadr (recv-until probe (tagged 'standings)))))))
           (check-equal? (cdr (assoc 'played you)) 0)
           (check-false (cdr (assoc 'named you))))
         (send-msg (scripted-connection host) '(get-standings "target-host" week))
         (let* ((reply (await host (λ (events) (findf (tagged 'standings) events))
                              #:label 'own-standings))
                (body (cadr reply))
                (you (cdr (assoc 'you body)))
                (rows (cdr (assoc 'rows body)))
                (target-rows (filter (λ (r) (string-prefix? (cdr (assoc 'name r)) "Target ")) rows)))
           (check-equal? (cdr (assoc 'window body)) 'week)
           (check-equal? (length target-rows) 2 "two winning target humans on public standings")
           (check-equal? (cdr (assoc 'points (first target-rows))) 17 "hand(+2) + quick match(+10) + human bonus(+5)")
           (check-equal? (cdr (assoc 'played you)) 1)
           (check-equal? (cdr (assoc 'hands-played you)) 1)
           (check-true (cdr (assoc 'named you))))
         ;; and the table's invite link now says its match is over
         (send-msg probe '(room-status target-room))
         (check-equal? (recv-until probe (tagged 'room-status)) '(room-status target-room finished 0 0))
         (ws-close! probe))
       (for-each close-scripted! players))
     (putenv "MATCH-TARGET" ""))

   ;; a player who never plays still can't hold the table up: when their
   ;; TURN-SECONDS run out the server plays a random legal card for them,
   ;; tells the table, and the hand plays out. A rejoin mid-turn hears how
   ;; long is left.
   (test-begin
     (putenv "MATCH-TARGET" "0")
     (putenv "TURN-SECONDS" "1")
     (let* ((players (seat-scripted-table 'timer-room
                                          '(timer-host timer-j1 timer-j2 timer-j3)
                                          #:mute (hash 'timer-j3 '(play-card))))
            (away (first players)) ; seat 0
            (host (last players)))
       (send-msg (scripted-connection host) '(start-game timer-room))
       ;; the first time the absent player is asked, ask where things stand
       (await away (λ (events) (findf (tagged 'play-card) events)) #:label 'away-asked)
       ;; their app shows the turn: the clock starts again, once (a second is ignored)
       (send-msg (scripted-connection away) '(turn-seen timer-j3))
       (send-msg (scripted-connection away) '(turn-seen timer-j3))
       (send-msg (scripted-connection away) '(rejoin timer-j3))
       (let* ((snapshot (await away (λ (events) (findf (tagged 'game-snapshot) events))
                               #:label 'away-snapshot))
              (left (cdr (assoc 'turn-ends-in (cadr snapshot)))))
         (check-true (and (exact-integer? left) (<= 0 left 1))
                     (format "the snapshot says how long is left: ~a" left)))
       (await host (λ (events) (findf (tagged 'match-over) events))
              #:timeout 60 #:label 'timer-match-over)
       (let* ((events (unbox (scripted-events host)))
              ;; from the first card on: the bids and the trump have longer
              (timers ((events-tagged 'turn-timer)
                       (memf (tagged 'bid-result) events)))
              (timeouts ((events-tagged 'timed-out) events))
              (away-plays (filter (λ (m) (and (equal? (cadr m) 0)
                                              (not (eq? (caddr m) 'expose-trump))))
                                  ((events-tagged 'played) events))))
         (check-true (andmap (λ (m) (equal? (caddr m) 1)) timers)
                     "every turn-timer carries the TURN-SECONDS")
         (check-true (>= (length timers) 32) "a turn-timer for every card played")
         (check-equal? (length (filter (λ (m) (equal? (cadr m) 0)) timers)) 9
                       "the absent seat's eight turns, and one restart when their app showed it")
         (check-equal? (length away-plays) 8 "all eight of the absent player's cards were played")
         (check-true (andmap (λ (m) (equal? (cadr m) 0)) timeouts)
                     "only the absent seat ran out of time")
         (check-equal? (length timeouts) 8 "one timeout per card played for them"))
       (for-each close-scripted! players))
     (putenv "TURN-SECONDS" "")
     (putenv "MATCH-TARGET" ""))

   ;; an app from before the timer (protocol 1, Android 0.2) can't show a card
   ;; played for it, so its player isn't timed; a newer app's player is, and so
   ;; is the website's, even on a page that still says protocol 1
   (test-begin
     (putenv "MATCH-TARGET" "0")
     (putenv "TURN-SECONDS" "1")
     (let* ((players (seat-scripted-table 'old-app-room
                                          '(old-host old-j1 old-j2 old-j3)
                                          #:hellos (hash 'old-j3 '("android" 1)
                                                         'old-j2 '("android" 2)
                                                         'old-j1 '("web" 1))))
            (host (last players)))
       (send-msg (scripted-connection host) '(start-game old-app-room))
       (await host (λ (events) (findf (tagged 'match-over) events))
              #:timeout 60 #:label 'old-app-match-over)
       (let ((timers ((events-tagged 'turn-timer)
                      (memf (tagged 'bid-result) (unbox (scripted-events host))))))
         (check-equal? (filter (λ (m) (equal? (cadr m) 0))
                               ((events-tagged 'turn-timer) (unbox (scripted-events host))))
                       '()
                       "no clock for the 0.2 app's seat")
         (check-equal? (length (filter (λ (m) (equal? (cadr m) 1)) timers)) 8
                       "a clock for the newer app's seat, every turn")
         (check-equal? (length (filter (λ (m) (equal? (cadr m) 2)) timers)) 8
                       "and one for the website's"))
       (for-each close-scripted! players))
     (putenv "TURN-SECONDS" "")
     (putenv "MATCH-TARGET" ""))

   ;; a bot goes to the seat the host tapped, a taken seat adds nobody, and the
   ;; match seats everyone there, turned so the host comes last
   (test-begin
     (let ((connection (connect-to-ws)))
       (connect-user connection 'seat-host)
       (check-equal? (create-room connection 'seat-host 'seat-room) 'room-created)
       (let ((host (spawn-scripted 'seat-host connection #:auto-next? #t #:smart? #t))
             (members-message? (λ (m) (and (pair? m) (eq? (car m) 'room-members)))))
         (define (seats-when-seated count label)
           (list-ref (await host
                            (λ (events)
                              (findf (λ (m) (and (members-message? m)
                                                 (= (length m) 5)
                                                 (= (length (caddr m)) count)))
                                     events))
                            #:label label)
                     4))
         (send-msg connection '(add-bot-to-room seat-room 3))
         (define first-seats (seats-when-seated 2 'bot-in-seat-3))
         (check-equal? (car first-seats) 'seat-host)
         (check-equal? (cadr first-seats) "")
         (define bot (cadddr first-seats))
         (check-not-equal? bot "")
         ;; seat 3 is taken: this one adds nobody, so the next arrives as the third member
         (send-msg connection '(add-bot-to-room seat-room 3))
         (send-msg connection '(add-bot-to-room seat-room 1))
         (define second-seats (seats-when-seated 3 'second-bot))
         (check-not-equal? (cadr second-seats) "")
         (check-equal? (caddr second-seats) "")
         (send-msg connection '(add-bot-to-room seat-room 2))
         (seats-when-seated 4 'third-bot)
         (send-msg connection '(start-game seat-room))
         (define final
           (await host
                  (λ (events)
                    (findf (λ (m) (and (members-message? m) (= (length m) 4))) events))
                  #:label 'final-order))
         (check-equal? (last (caddr final)) 'seat-host)
         (check-equal? (list-ref (caddr final) 2) bot)
         (send-msg connection '(leave-game seat-host)))))


   ;; with hand-strength bidding, a table of bots (plus one bot-brained
   ;; host) makes its bids at a healthy rate — the old always-chase bots
   ;; were set every single hand, so their score could only fall and a
   ;; match could never end
   (test-begin
     (let ((connection (connect-to-ws)))
       (connect-user connection 'botmatch-host)
       (check-equal? (create-room connection 'botmatch-host 'botmatch-room)
                     'room-created)
       (let ((host (spawn-scripted 'botmatch-host connection
                                   #:auto-next? #t #:smart? #t)))
         (for-each (λ (_) (send-msg connection '(add-bot-to-room botmatch-room)))
                   '(1 2 3))
         (await host
                (λ (events)
                  (findf (λ (m) (and (pair? m)
                                     (eq? (car m) 'room-members)
                                     (= (length (caddr m)) 4)))
                         events))
                #:label 'bots-seated)
         (send-msg connection '(start-game botmatch-room))
         (let ((found (await host
                             (λ (events)
                               (let ((results ((events-tagged 'hand-result) events)))
                                 (or (findf (λ (r) (equal? (result-ref r 'made) #t))
                                            results)
                                     (and (>= (length results) 15) 'never-made))))
                             #:timeout 90
                             #:label 'bots-make-a-bid)))
           (check-pred pair? found "a bid is made within fifteen hands"))
         (close-scripted! host)
         ;; the host vanishing tears the match down (suite grace is 2s)
         (sleep 3))))

   ;; --- Play online ---
   ;; short waits keep these fast: alone (or recently) 1 s, a join extends
   ;; to 2 s, never past 4 s (production: 5/10/15/30)
   (begin
     (putenv "SEARCH-WAIT-ALONE" "1")
     (putenv "SEARCH-WAIT-RECENT" "1")
     (putenv "SEARCH-WAIT-JOINED" "2")
     (putenv "SEARCH-WAIT-CAP" "4"))

   ;; a lone searcher gets three bots once the wait runs out; the online
   ;; table is never listed, nobody can join it, and its player can't
   ;; search again from inside it. Leaving as the last human closes it.
   (test-begin
     (let ((solo (online-player 'solo-searcher
                                ;; parks the match on seat 0's opening bid
                                #:mute '(request-bid)))
           (peeker (connect-to-ws)))
       (connect-user peeker 'online-peeker)
       (send-msg (scripted-connection solo) '(find-match solo-searcher))
       (let ((status (await solo (λ (events) (findf (tagged 'search-status) events))
                            #:label 'solo-status)))
         (check-equal? (status-ref status 'found) 1)
         (check-equal? (status-ref status 'names) '("solo-searcher"))
         (check-true (<= 0 (status-ref status 'seconds-left) 1)))
       (let* ((members (await solo (λ (events) (findf (tagged 'room-members) events))
                              #:timeout 5
                              #:label 'solo-seated))
              (name (cadr members)))
         (check-equal? (first (caddr members)) 'solo-searcher)
         (check-true (andmap bot-email? (cdr (caddr members))) "bots fill the rest")
         (check-equal? (cadddr members) 2 "online matches are Quick")
         ;; the search log: anonymous, waited out alone
         (let ((row (car (recent-searches 1))))
           (check-equal? (cddr row) '(1 filled-with-bots #f))
           (check-true (>= (cadr row) 900) "waited the second out"))
         ;; not in the table list, not joinable
         (send-msg peeker '(get-active-rooms))
         (let ((rooms (cadr (recv-until peeker (tagged 'active-rooms)))))
           (check-false (findf (λ (room) (equal? (cdr (assq 'name room)) name))
                               rooms)))
         (send-msg peeker `(join-room ,name online-peeker))
         (check-equal? (recv-until peeker (tagged 'error)) '(error no-such-room))
         ;; already seated: no second search
         (send-msg (scripted-connection solo) '(find-match solo-searcher))
         (check-equal? (await solo (λ (events) (findf (tagged 'error) events))
                              #:label 'already-in-match)
                       '(error already-in-match))
         (send-msg (scripted-connection solo) '(leave-game solo-searcher))
         (check-pred pair? (await solo (λ (events) (findf (tagged 'game-aborted) events))
                                  #:timeout 10
                                  #:label 'solo-left)))
       (close-scripted! solo)
       (ws-close! peeker)
       (sleep 0.5)))

   ;; two searchers sit as partners (seats 0 and 2) against two bots; a
   ;; second find-match is refused while searching. When one walks out, a
   ;; bot takes the seat at once — no seat-abandoned vote online.
   (test-begin
     (let ((a (online-player 'online-a #:mute '(request-bid)))
           (b (online-player 'online-b)))
       (send-msg (scripted-connection a) '(find-match online-a))
       (await a (λ (events) (findf (tagged 'search-status) events)) #:label 'a-searching)
       (send-msg (scripted-connection a) '(find-match online-a))
       (check-equal? (await a (λ (events) (findf (tagged 'error) events))
                            #:label 'already-searching)
                     '(error already-searching))
       (send-msg (scripted-connection b) '(find-match online-b))
       (for-each
        (λ (player)
          (let ((status (await player
                               (λ (events)
                                 (findf (λ (m) (and ((tagged 'search-status) m)
                                                    (= (status-ref m 'found) 2)))
                                        events))
                               #:label 'pair-status)))
            (check-equal? (status-ref status 'names) '("online-a" "online-b"))
            (check-true (<= 1 (status-ref status 'seconds-left) 2)
                        "a join extends the wait")))
        (list a b))
       (let ((members (caddr (await b (λ (events) (findf (tagged 'room-members) events))
                                    #:timeout 6
                                    #:label 'pair-seated))))
         (check-equal? (first members) (public-email 'online-a))
         (check-equal? (third members) 'online-b)
         (check-true (bot-email? (second members)))
         (check-true (bot-email? (fourth members))))
       (let ((rows (recent-searches 2)))
         (check-equal? (map (λ (row) (take (cddr row) 2)) rows)
                       '((2 filled-with-bots) (2 filled-with-bots)))
         ;; only a's row saw someone turn up after them, with time to spare
         (check-equal? (map (λ (row) (and (fifth row) #t)) rows) '(#f #t)))
       ;; the game waits on a (seat 0) to open: a walks out
       (await a (λ (events) (findf (tagged 'request-bid) events)) #:label 'a-asked)
       (send-msg (scripted-connection a) '(leave-game online-a))
       (let ((replaced (await b (λ (events) (findf (tagged 'seat-replaced) events))
                              #:timeout 10
                              #:label 'online-replaced)))
         (check-equal? (cadr replaced) 0)
         (check-true (bot-email? (caddr replaced))))
       (check-false (findf (tagged 'seat-abandoned) (unbox (scripted-events b)))
                    "no vote in an online match")
       ;; the bot plays a's seat: the hand finishes
       (check-pred pair? (await b (λ (events) (nth-hand-result events 1))
                                #:timeout 20
                                #:label 'online-hand-plays-on))
       ;; b is the last human: leaving closes the match. The bots can win a
       ;; Quick match in the meantime, and a match that is over has nothing
       ;; left to close.
       (send-msg (scripted-connection b) '(leave-game online-b))
       (check-pred pair? (await b (λ (events) (or (findf (tagged 'game-aborted) events)
                                                  (findf (tagged 'match-over) events)))
                                #:timeout 20
                                #:label 'last-human-left))
       (close-scripted! a)
       (close-scripted! b)
       (sleep 0.5)))

   ;; four searchers start at once, without bots, seated 0 2 1 3 in the
   ;; order they searched. The waits are long here, so only a full group
   ;; can have started it.
   (test-begin
     (putenv "SEARCH-WAIT-RECENT" "30")
     (putenv "SEARCH-WAIT-JOINED" "30")
     (putenv "SEARCH-WAIT-CAP" "30")
     (let ((players (map (λ (email) (online-player email #:auto-next? #f))
                         '(four-1 four-2 four-3 four-4))))
       (for-each (λ (player)
                   (send-msg (scripted-connection player)
                             `(find-match ,(scripted-email player)))
                   (await player (λ (events) (findf (tagged 'search-status) events))
                          #:label 'four-searching))
                 players)
       (for-each (λ (player)
                   (check-equal? (caddr (await player
                                               (λ (events)
                                                 (findf (tagged 'room-members) events))
                                               #:timeout 3
                                               #:label 'four-seated))
                                 ;; each sees their own email and the others' stand-ins
                                 (map (λ (email)
                                        (if (eq? email (scripted-email player))
                                            email
                                            (public-email email)))
                                      '(four-1 four-3 four-2 four-4))))
                 players)
       (check-equal? (map (λ (row) (take (cddr row) 2)) (recent-searches 4))
                     '((4 full) (4 full) (4 full) (4 full)))
       ;; everyone vanishes: past the grace the match closes itself
       (for-each close-scripted! players)
       (sleep 3.5))
     (putenv "SEARCH-WAIT-RECENT" "1")
     (putenv "SEARCH-WAIT-JOINED" "2")
     (putenv "SEARCH-WAIT-CAP" "4"))

   ;; cancelling leaves the group (the rest are told); a group everyone
   ;; cancelled never starts
   (test-begin
     (let ((a (online-player 'cancel-a))
           (b (online-player 'cancel-b)))
       (send-msg (scripted-connection a) '(find-match cancel-a))
       (await a (λ (events) (findf (tagged 'search-status) events)) #:label 'cancel-a-searching)
       (send-msg (scripted-connection b) '(find-match cancel-b))
       (await a (λ (events) (findf (λ (m) (and ((tagged 'search-status) m)
                                                (= (status-ref m 'found) 2)))
                                   events))
              #:label 'cancel-pair)
       (send-msg (scripted-connection a) '(cancel-search cancel-a))
       (await a (λ (events) (memq 'search-cancelled events)) #:label 'a-cancelled)
       (let ((status (await b (λ (events)
                                (findf (λ (m) (and ((tagged 'search-status) m)
                                                   (= (status-ref m 'found) 1)))
                                       events))
                            #:label 'b-told)))
         (check-equal? (status-ref status 'names) '("cancel-b")))
       (send-msg (scripted-connection b) '(cancel-search cancel-b))
       (await b (λ (events) (memq 'search-cancelled events)) #:label 'b-cancelled)
       (check-equal? (map (λ (row) (take (cddr row) 2)) (recent-searches 2))
                     '((1 cancelled) (2 cancelled)))
       ;; well past the cap: nothing started
       (sleep 4.5)
       (check-false (findf (tagged 'room-members) (unbox (scripted-events a))))
       (check-false (findf (tagged 'room-members) (unbox (scripted-events b))))
       ;; bots now from someone no longer searching does nothing
       (send-msg (scripted-connection b) '(play-bots-now cancel-b))
       (await b (λ (events) (memq 'not-searching events)) #:label 'not-searching)
       (close-scripted! a)
       (close-scripted! b)
       (sleep 0.5)))

   ;; "Play with bots now" starts the group at once, long wait or not
   (test-begin
     (putenv "SEARCH-WAIT-ALONE" "30")
     (putenv "SEARCH-WAIT-RECENT" "30")
     (let ((eager (online-player 'eager-searcher #:mute '(request-bid))))
       (send-msg (scripted-connection eager) '(find-match eager-searcher))
       (let ((status (await eager (λ (events) (findf (tagged 'search-status) events))
                            #:label 'eager-searching)))
         (check-true (> (status-ref status 'seconds-left) 20)))
       (send-msg (scripted-connection eager) '(play-bots-now eager-searcher))
       (let ((members (caddr (await eager (λ (events) (findf (tagged 'room-members) events))
                                    #:timeout 5
                                    #:label 'eager-seated))))
         (check-equal? (first members) 'eager-searcher)
         (check-true (andmap bot-email? (cdr members))))
       (let ((row (car (recent-searches 1))))
         (check-equal? (cddr row) '(1 bots-now #f))
         (check-true (< (cadr row) 5000)))
       (send-msg (scripted-connection eager) '(leave-game eager-searcher))
       (await eager (λ (events) (findf (tagged 'game-aborted) events))
              #:timeout 10 #:label 'eager-left)
       (close-scripted! eager)
       (sleep 0.5))
     (putenv "SEARCH-WAIT-ALONE" "1")
     (putenv "SEARCH-WAIT-RECENT" "1"))

   ;; a searcher whose socket closes drops out of the group
   (test-begin
     (let ((a (online-player 'drop-a))
           (b (online-player 'drop-b)))
       (send-msg (scripted-connection a) '(find-match drop-a))
       (await a (λ (events) (findf (tagged 'search-status) events)) #:label 'drop-a-searching)
       (send-msg (scripted-connection b) '(find-match drop-b))
       (await b (λ (events) (findf (λ (m) (and ((tagged 'search-status) m)
                                                (= (status-ref m 'found) 2)))
                                   events))
              #:label 'drop-pair)
       (close-scripted! a)
       (let ((status (await b (λ (events)
                                (findf (λ (m) (and ((tagged 'search-status) m)
                                                   (= (status-ref m 'found) 1)))
                                       events))
                            #:label 'drop-noticed)))
         (check-equal? (status-ref status 'names) '("drop-b")))
       (check-equal? (take (cddr (car (recent-searches 1))) 2) '(2 disconnected))
       (send-msg (scripted-connection b) '(cancel-search drop-b))
       (await b (λ (events) (memq 'search-cancelled events)) #:label 'drop-b-cancelled)
       (close-scripted! b)
       (sleep 0.5)))

   ;; --- Solo pause / auto-resume, turn-clock pause, expiry, abandonment log & bust rule ---

   ;; A solo-vs-bot match suspends past RECONNECT-GRACE instead of aborting,
   ;; redirects find-match with already-in-match, transparently auto-resumes
   ;; on (rejoin <email>) with carried score and next hand, and logs explicit
   ;; leave in match_abandonments.
   (test-begin
     (putenv "RECONNECT-GRACE" "2")
     (putenv "SOLO-PAUSE-SECONDS" "60")
     (let ((init-conn (connect-to-ws)))
       (connect-user init-conn 'solo-pause-p1)
       (check-equal? (create-room init-conn 'solo-pause-p1 'solo-pause-room 6)
                     'room-created)
       (let ((solo (spawn-scripted 'solo-pause-p1 init-conn)))
         (for-each (λ (_) (send-msg init-conn '(add-bot-to-room solo-pause-room)))
                   '(1 2 3))
         (await solo
                (λ (events)
                  (findf (λ (m) (and (pair? m)
                                     (eq? (car m) 'room-members)
                                     (= (length (caddr m)) 4)))
                         events))
                #:label 'solo-pause-seated)
         (send-msg init-conn '(start-game solo-pause-room))
         (let ((hr (await solo (λ (events) (findf (tagged 'hand-result) events))
                          #:timeout 30 #:label 'solo-pause-hand1)))
           (define evens1 (result-ref hr 'evens))
           (define odds1 (result-ref hr 'odds))
           ;; disconnect while at the between-hands gate (no leave-game)
           (close-scripted! solo)
           ;; wait past the 2s grace so the match suspends and releases its bots
           (sleep 3.5)
           ;; match is paused on disk, not aborted (target=6 cannot end on hand 1)
           (check-true (and (findf (λ (s)
                                     (and (equal? (cdr (assq 'paused s)) #t)
                                          (findf (λ (m) (equal? (car m) 'solo-pause-p1))
                                                 (cdr (assq 'members s)))))
                                   (load-live-matches))
                            #t)
                       "suspended solo match stays in live_matches with paused=#t")
           ;; returning player connects fresh: find-match bounces to rejoin
           (let ((conn (connect-to-ws)))
             (connect-user conn 'solo-pause-p1)
             (send-msg conn '(find-match solo-pause-p1))
             (check-equal? (recv-until conn (tagged 'error))
                           '(error already-in-match))
             (send-msg conn '(rejoin solo-pause-p1))
             (let* ((snap (recv-until conn (tagged 'game-snapshot)))
                    (body (cadr snap)))
               (check-equal? (cdr (assoc 'hand-number body)) 2
                             "resumes at hand 2 after pausing between hands")
               (check-equal? (cdr (assoc 'evens body)) evens1)
               (check-equal? (cdr (assoc 'odds body)) odds1)
               (check-equal? (cdr (assoc 'target body)) 6)
               (check-equal? (cdr (assoc 'stage body)) 'bidding)
               (check-equal? (length (cdr (assoc 'your-hand body))) 4)
               (check-pred pair? (cdr (assoc 'request body))))
             ;; explicit leave aborts immediately and logs abandonment diagnostics
             (send-msg conn '(leave-game solo-pause-p1))
             (recv-until conn (tagged 'game-aborted) #:attempts 30)
             (sleep 0.5)
             (let ((row (car (recent-abandonments 1))))
               (check-equal? (list-ref row 2) 'private)
               (check-equal? (list-ref row 3) 6)
               (check-equal? (list-ref row 4) 1)
               (check-equal? (list-ref row 5) 2)
               (check-equal? (list-ref row 6) 'bidding)
               (check-equal? (list-ref row 7) 'leave))
             (ws-close! conn)))))
     (putenv "SOLO-PAUSE-SECONDS" ""))

   ;; While the sole human in a solo-vs-bot match is disconnected, the turn
   ;; clock pauses so random cards are not auto-played before they reconnect.
   (test-begin
     (putenv "RECONNECT-GRACE" "8")
     (putenv "TURN-SECONDS" "2")
     (putenv "SOLO-PAUSE-SECONDS" "60")
     (let ((solo (online-player 'solo-clock-p1 #:mute '(play-card))))
       (send-msg (scripted-connection solo) '(find-match solo-clock-p1))
       (await solo (λ (events) (findf (tagged 'play-card) events))
              #:timeout 30 #:label 'solo-clock-play-turn)
       ;; drop right on our card turn for 3s (> TURN-SECONDS=2, < GRACE=8)
       (close-scripted! solo)
       (sleep 3)
       (let ((conn (connect-to-ws)))
         (check-equal? (connect-user conn 'solo-clock-p1) 'user-reconnected)
         (send-msg conn '(rejoin solo-clock-p1))
         (let* ((snap (recv-until conn (tagged 'game-snapshot)))
                (body (cadr snap)))
           (check-equal? (cdr (assoc 'stage body)) 'playing)
           (check-equal? (length (cdr (assoc 'your-hand body))) 8
                         "turn clock paused during disconnect: no card auto-played")
           (check-true (> (or (cdr (assoc 'turn-ends-in body)) 0) 0)))
         (send-msg conn '(leave-game solo-clock-p1))
         (recv-until conn (tagged 'game-aborted) #:attempts 30)
         (ws-close! conn)))
     (putenv "TURN-SECONDS" "")
     (putenv "RECONNECT-GRACE" "2")
     (putenv "SOLO-PAUSE-SECONDS" ""))

   ;; A paused solo match that sits untouched past SOLO-PAUSE-SECONDS expires
   ;; cleanly and logs pause-expired in match_abandonments.
   (test-begin
     (putenv "RECONNECT-GRACE" "1")
     (putenv "SOLO-PAUSE-SECONDS" "2")
     (let ((solo (online-player 'solo-exp-p1 #:mute '(request-bid))))
       (send-msg (scripted-connection solo) '(find-match solo-exp-p1))
       (await solo (λ (events) (findf (tagged 'request-bid) events))
              #:timeout 10 #:label 'solo-exp-bid)
       (close-scripted! solo)
       ;; 1s grace to suspend + 2s pause window + 1s sweeper tick
       (sleep 5.5)
       (let ((conn (connect-to-ws)))
         (connect-user conn 'solo-exp-p1)
         (send-msg conn '(rejoin solo-exp-p1))
         (check-equal? (recv-until conn (tagged 'no-running-game))
                       '(no-running-game))
         (ws-close! conn))
       (let ((row (car (recent-abandonments 1))))
         (check-equal? (list-ref row 2) 'online)
         (check-equal? (list-ref row 5) 1)
         (check-equal? (list-ref row 6) 'bidding)
         (check-equal? (list-ref row 7) 'pause-expired)))
     (putenv "RECONNECT-GRACE" "2")
     (putenv "SOLO-PAUSE-SECONDS" ""))

   ;; Symmetric bust rule in a real Quick (+/-2) match: dropping to -target
   ;; ends the match immediately and awards the win to the opposing team.
   (test-begin
     (putenv "RECONNECT-GRACE" "30")
     (let attempt ((tries 5))
       (save-live-match! 'bust-room
                         '((room . bust-room)
                           (online . #t)
                           (started . 12345)
                           (hand . 5)
                           (evens . -1)
                           (odds . 0)
                           (target . 2)
                           (members . ((bust-host . #f) (bot-b1 . #t)
                                       (bot-b2 . #t) (bot-b3 . #t)))))
       (restore-live-matches!)
       (sleep 0.5)
       (let* ((conn (connect-to-ws))
              (_ (connect-user conn 'bust-host))
              (_ (send-msg conn '(rejoin bust-host)))
              (snap (recv-until conn (tagged 'game-snapshot)))
              (body (cadr snap))
              (initial-hand (cdr (assoc 'your-hand body)))
              (req (cdr (assoc 'request body)))
              ;; bid 28 and play naively, so evens (-1) lose 2 and end at -3 (<= -2)
              (player (spawn-scripted 'bust-host conn
                                      #:initial-hand initial-hand
                                      #:smart? #f
                                      #:mute '(request-bid))))
         (unless (and (pair? req) (eq? (car req) 'request-bid))
           (await player (λ (events) (findf (tagged 'request-bid) events))
                  #:timeout 10 #:label 'bust-bid-turn))
         (send-msg conn '(put-bid bust-host 28))
         (let* ((result (await player (λ (events) (nth-hand-result events 1))
                               #:timeout 30 #:label 'bust-hand))
                (lucky? (result-ref result 'made)))
           (cond
             ;; now and then the cards are good enough to make all 28: play again
             (lucky?
              (check-true (> tries 1) "28 was made five times running")
              (send-msg conn '(leave-game bust-host))
              (await player (λ (events) (findf (tagged 'game-aborted) events))
                     #:label 'bust-again))
             (else
              (let ((over (await player (λ (events) (findf (tagged 'match-over) events))
                                 #:timeout 30 #:label 'bust-match-over)))
                (check-equal? (cdr (assoc 'winner (cadr over))) 'odds
                              "evens busting at <= -2 hands the Quick match to odds")
                (check-true (<= (cdr (assoc 'evens (cadr over))) -2)))))
           (close-scripted! player)
           (sleep 0.5)
           (when (and lucky? (> tries 1)) (attempt (sub1 tries))))))
     (putenv "RECONNECT-GRACE" "2"))

   ;; the host kicks a player by the stand-in email they see, and nobody by a real one
   (test-begin
     (let* ((host-conn (connect-to-ws))
            (guest-conn (connect-to-ws))
            (reply (λ (message)
                     (send-msg host-conn message)
                     (recv-until host-conn
                                 (λ (m) (or (symbol? m) ((tagged 'error) m)))))))
       (connect-user host-conn 'kick-host)
       (check-equal? (create-room host-conn 'kick-host 'kick-room) 'room-created)
       (connect-user guest-conn "guest-kickme@game.local")
       (send-msg guest-conn '(join-room kick-room "guest-kickme@game.local"))
       (check-equal? (caddr (recv-until host-conn (tagged 'room-members)))
                     (list (public-email "guest-kickme@game.local") 'kick-host))
       (check-equal? (reply '(kick-from-room kick-room kick-host "guest-kickme@game.local"))
                     '(error not-a-member))
       (check-equal? (reply `(kick-from-room kick-room kick-host
                                             ,(public-email "guest-kickme@game.local")))
                     'user-kicked)
       (check-equal? (recv-until guest-conn (tagged 'removed-from-room))
                     '(removed-from-room kick-room))
       (ws-close! guest-conn)
       (ws-close! host-conn)
       (sleep 0.5)))

   ;; the stand-in: same name, same shape, one per player whatever they're called
   (test-begin
     (let ((mask (public-email "asha-x7k2p9@game.local")))
       (check-regexp-match #px"^asha-[a-z0-9]{6}@game\\.local$" mask)
       (check-not-equal? mask "asha-x7k2p9@game.local")
       (check-equal? (public-email "asha-x7k2p9@game.local") mask)
       (check-equal? (string-replace mask "asha-" "birju-")
                     (public-email "birju-x7k2p9@game.local"))
       (check-equal? (public-email 'bot-7) 'bot-7)))

   ;; trying ids to find a real player's: one address may use only so many that
   ;; nobody has a key for
   (test-begin
     (check-equal? (address-key "203.0.113.9") "203.0.113.9")
     (check-equal? (address-key "2001:db8:1:2:3:4:5:6") "2001:db8:1:2")
     (check-equal? (address-key "2001:db8::1") (address-key "2001:db8::1"))
     (let ((t 1000))
       (for ((i +unproven-ids+))
         (check-true (allow-unproven-id? "a" (format "id~a" i) #:now t)))
       (check-false (allow-unproven-id? "a" "one-more" #:now t))
       (check-true (allow-unproven-id? "a" "id0" #:now t) "one already used is no guess")
       (check-true (allow-unproven-id? "b" "one-more" #:now t) "another address")
       (check-true (allow-unproven-id? #f "one-more" #:now t) "no proxy, no limit")
       (check-true (allow-unproven-id? "a" "one-more" #:now (+ t +unproven-window+ 1)))))

   ;; the same through a socket, with the address as Fly's proxy passes it on
   (test-begin
     (let ((key (make-string 32 #\q)))
       ;; each on a connection of its own; who they said they are, and the answer
       (define (try email #:key (key #f))
         (define connection
           (ws-connect (string->url (format "ws://localhost:~a/test" test-port))
                       #:headers (list (header #"Fly-Client-IP" #"198.51.100.7"))))
         (begin0 (connect-user connection email #:key key)
                 (ws-close! connection)))
       (check-equal? (try "known-known1@game.local" #:key key) 'user-connected)
       (for ((i (sub1 +unproven-ids+)))
         (try (format "guess-g~a@game.local" i)))
       (check-equal? (try "guess-toomany@game.local") '(error too-many-players))
       (check-not-false (memq (try "known-known1@game.local" #:key key)
                              '(user-connected user-reconnected))
                        "a player with their key is never held up")
       (sleep 0.5)))

   ;; a game message with its value missing, or a trump that is no suit, is
   ;; refused and the match goes on waiting for a real one
   (test-begin
     (let* ((players (seat-scripted-table
                      'shape-room '(shape-host shape-j1 shape-j2 shape-j3)
                      #:mute (hash 'shape-j3 '(request-bid choose-trump play-card))))
            (host (last players))
            (opener (first players))
            (conn (scripted-connection opener))
            (asked (λ (tag)
                     (await opener (λ (events) (findf (tagged tag) events)) #:label tag)))
            (refused 0)
            (check-refused
             (λ (message)
               (set! refused (add1 refused))
               (send-msg conn message)
               (check-true
                (await opener
                       (λ (events)
                         (>= (count (λ (m) (equal? m '(error invalid-message))) events)
                             refused))
                       #:timeout 5 #:label message)))))
       (send-msg (scripted-connection host) '(start-game shape-room))
       (asked 'request-bid)
       (check-refused '(put-bid shape-j3))
       (check-refused '(put-bid shape-j3 . 16))
       (send-msg conn '(put-bid shape-j3 16))
       (asked 'choose-trump)
       (check-refused '(selected-trump shape-j3))
       (check-refused '(selected-trump shape-j3 none))
       (send-msg conn '(selected-trump shape-j3 spade))
       (asked 'play-card)
       (check-refused '(card-played shape-j3))
       (let* ((events (unbox (scripted-events opener)))
              (card (car (caddr (findf (tagged 'hand) events)))))
         (send-msg conn `(card-played shape-j3 ,card))
         (check-equal? (await host (λ (events) (findf (tagged 'played) events))
                              #:label 'shape-played)
                       `(played 0 ,card)))
       (check-false (findf (tagged 'game-aborted) (unbox (scripted-events host))))
       (for-each close-scripted! players)
       (sleep 3)))

   ;; someone searching whose app has stopped reading holds nobody else up
   (test-begin
     (putenv "SEARCH-WAIT-ALONE" "20")
     (let* ((phone (make-custodian)) ; the stuck player's
            (stuck (parameterize ((current-custodian phone)) (connect-to-ws)))
            (big-name (make-string 60000 #\x)))
       (connect-user stuck 'stuck-searcher)
       (send-msg stuck '(find-match stuck-searcher))
       ;; answers nobody reads fill the connection until nothing more fits
       (let ((sending (parameterize ((current-custodian phone))
                        (thread (λ ()
                                  (for ((_ 300))
                                    (send-msg stuck `(room-status ,big-name))))))))
         (check-false (sync/timeout 4 sending) "the connection is full"))
       (let ((searcher (sync/timeout 10 (thread-result
                                         (λ () (online-player 'free-searcher))))))
         (check-true (and searcher #t) "others can still connect")
         (send-msg (scripted-connection searcher) '(find-match free-searcher))
         (check-equal? (await searcher (λ (events) (findf (λ (m) (eq? m 'searching)) events))
                              #:timeout 5 #:label 'search-not-held-up)
                       'searching)
         ;; and once the stuck one's connection ends, they leave the group
         (custodian-shutdown-all phone)
         (await searcher
                (λ (events)
                  (let ((statuses ((events-tagged 'search-status) events)))
                    (and (pair? statuses)
                         (= 1 (status-ref (last statuses) 'found)))))
                #:timeout 10 #:label 'stuck-dropped)
         (send-msg (scripted-connection searcher) '(cancel-search free-searcher))
         (sleep 0.5)
         (close-scripted! searcher)))
     (putenv "SEARCH-WAIT-ALONE" "")
     (sleep 0.5))

   ;; messages sent to one connection at the same moment go out one at a time
   (test-begin
     (let* ((writing? #f)
            (mixed? #f)
            (sent '())
            (connection (fake-connection
                         (λ (text)
                           (when writing? (set! mixed? #t))
                           (set! writing? #t)
                           (sleep 0.001)
                           (set! sent (cons text sent))
                           (set! writing? #f)))))
       (open-outbox! connection void)
       (for-each thread-wait
                 (for/list ((i 100))
                   (thread (λ () (send-message! connection i)))))
       (sleep 1)
       (check-equal? (length sent) 100)
       (check-false mixed?)))

   ;; a connection that takes nothing never holds the sender up, and is ended
   ;; once too much is waiting for it
   (test-begin
     (let* ((ended (make-semaphore 0))
            (connection (fake-connection (λ (_) (sync never-evt))))
            (sending (thread (λ ()
                               (for ((_ 12))
                                 (send-message! connection (make-string 100000 #\x)))))))
       (check-pred thread? (sync/timeout 5 sending) "with no queue it does nothing")
       (open-outbox! connection (λ () (semaphore-post ended)))
       (send-message! connection 'small)
       (check-false (sync/timeout 0.2 ended))
       (check-pred thread?
                   (sync/timeout 5 (thread (λ ()
                                             (for ((_ 12))
                                               (send-message! connection
                                                              (make-string 100000 #\x)))))))
       (check-true (and (sync/timeout 5 ended) #t))))

   ;; a connection that fails is noticed like one that closes
   (test-begin
     (let ((host-conn (connect-to-ws))
           (guest-conn (connect-to-ws)))
       (connect-user host-conn 'failing-host)
       (check-equal? (create-room host-conn 'failing-host 'failing-room) 'room-created)
       (connect-user guest-conn 'failing-guest)
       (send-msg guest-conn '(join-room failing-room failing-guest))
       (check-equal? (length (caddr (recv-until host-conn (tagged 'room-members)))) 2)
       ;; text that isn't UTF-8 breaks the server's reading, as a reset does
       (ws-send! guest-conn #"\377" #:payload-type 'text)
       (let ((news (sync/timeout 5 (thread-result
                                    (λ () (recv-until host-conn
                                                      (λ (m) (and ((tagged 'room-members) m)
                                                                  (= (length (caddr m)) 1)))))))))
         (check-true (and news #t) "the host hears that the guest has gone"))
       (ws-close! host-conn)
       (sleep 0.5)))

   ;; and so is one that goes silent until the idle timeout ends it
   (test-begin
     (let* ((silent-port (+ test-port 1000))
            (stop (parameterize ((ws-idle-timeout 1)) (start-service silent-port)))
            (watcher (connect-to-ws)))
       (sleep 1)
       (connect-user watcher 'silent-watcher)
       (let ((silent (ws-connect (string->url (format "ws://localhost:~a/test" silent-port)))))
         (connect-user silent 'silent-host)
         (create-room silent 'silent-host 'silent-room)
         (recv-until watcher (λ (m) (and ((tagged 'active-rooms) m) (pair? (cadr m)))))
         (check-true
          (and (sync/timeout 5 (thread-result
                                (λ () (recv-until watcher
                                                  (λ (m) (and ((tagged 'active-rooms) m)
                                                              (null? (cadr m))))))))
               #t)
          "the table of a player who vanished is closed"))
       (stop)
       (ws-close! watcher)
       (sleep 0.5)))

   ;; --- one seat per player ---

   ;; asking for the table you sit at gives you your seat back, and sitting down
   ;; or searching anywhere else gives up the last place
   (test-begin
     (let ((host (connect-to-ws)) (guest (connect-to-ws)))
       (define (ask connection message pred)
         (send-msg connection message)
         (recv-until connection pred #:attempts 30))
       (define (error-or tag) (λ (m) (or (eq? m tag) ((tagged 'error) m))))
       (define (status name)
         (cddr (ask guest `(room-status ,name) (λ (m) (and ((tagged 'room-status) m)
                                                           (eq? (cadr m) name))))))
       (connect-user host 'one-host)
       (connect-user guest 'one-guest)
       (check-equal? (create-room host 'one-host 'one-room) 'room-created)
       (check-equal? (ask guest '(join-room one-room one-guest) (error-or 'room-joined)) 'room-joined)
       (check-equal? (ask guest '(join-room one-room one-guest) (error-or 'room-joined)) 'room-joined)
       (check-equal? (status 'one-room) '(open 2 6) "joining twice takes one seat")

       ;; the host too, from their own invite, on a new connection
       (let ((second-tab (connect-to-ws)))
         (check-equal? (connect-user second-tab 'one-host) 'user-reconnected)
         (send-msg second-tab '(join-room one-room one-host))
         (check-equal? (caddr (recv-until second-tab (tagged 'room-members)))
                       (list (public-email 'one-guest) 'one-host))
         (check-equal? (recv-until second-tab (error-or 'room-joined)) 'room-joined)
         ;; and opening the table again keeps the guests; the list comes after it
         (send-msg second-tab '(make-room one-host one-room 2))
         (check-equal? (recv-until second-tab (error-or 'room-created)) 'room-created)
         (check-equal? (cadddr (recv-until second-tab (tagged 'room-members))) 2
                       "with the target now asked for")
         (check-equal? (status 'one-room) '(open 2 2))

         ;; a guest who goes to another table leaves this one
         (let ((other (connect-to-ws)))
           (connect-user other 'other-host)
           (create-room other 'other-host 'other-room)
           (check-equal? (ask guest '(join-room other-room one-guest) (error-or 'room-joined))
                         'room-joined)
           (check-equal? (status 'one-room) '(open 1 2))
           (check-equal? (status 'other-room) '(open 2 6))
           ;; searching leaves it, and joining ends the search
           (check-equal? (ask guest '(find-match one-guest) (error-or 'searching)) 'searching)
           (check-equal? (status 'other-room) '(open 1 6))
           (check-equal? (ask guest '(join-room other-room one-guest) (error-or 'room-joined))
                         'room-joined)
           (check-equal? (ask guest '(play-bots-now one-guest)
                              (λ (m) (memq m '(not-searching match-starting))))
                         'not-searching "the search ended when they sat down")
           ;; a host who searches closes their table
           (check-equal? (ask other '(find-match other-host) (error-or 'searching)) 'searching)
           (recv-until guest (tagged 'room-closed) #:attempts 30)
           (check-equal? (status 'other-room) '(closed 0 0))
           (check-equal? (ask other '(make-room other-host third-room) (error-or 'room-created))
                         'room-created)
           (check-equal? (ask other '(play-bots-now other-host)
                              (λ (m) (memq m '(not-searching match-starting))))
                         'not-searching "and one who opens a table is no longer searching")
           (ws-close! other))
         (ws-close! second-tab))
       (ws-close! host)
       (ws-close! guest)
       (sleep 0.5)))

   ;; the same when the messages all come at once
   (test-begin
     (let ((hosts (for/list ((name '(race-h1 race-h2)) (room '(race-1 race-2)))
                    (let ((connection (connect-to-ws)))
                      (connect-user connection name)
                      (create-room connection name room)
                      connection)))
           (player (connect-to-ws)))
       (connect-user player 'racer)
       (for ((round 25))
         (for ((message (shuffle '((join-room race-1 racer) (join-room race-2 racer)
                                   (join-room race-1 racer) (find-match racer)
                                   (make-room racer race-own)))))
           (send-msg player message))
         (sleep 0.05)
         (send-msg player '(get-active-rooms))
         (let* ((rooms (cadr (recv-until player (tagged 'active-rooms) #:attempts 60)))
                (seats (for*/sum ((room rooms) (member (cdr (assq 'members room))))
                         (if (equal? member 'racer) 1 0))))
           (send-msg player '(cancel-search racer))
           (check-true (<= seats 1) (format "round ~a: ~a seats" round seats))))
       (for-each ws-close! (cons player hosts))
       (sleep 0.5)))

   ;; --- away from a waiting table ---

   ;; a host whose connection drops keeps the table: it says so, stays joinable,
   ;; won't start without them, and gives them their seat back
   (test-begin
     (putenv "LOBBY-HOLD-SECONDS" "30")
     (let ((host (connect-to-ws)) (guest (connect-to-ws)))
       (define host-seen (public-email 'away-host))
       (connect-user host 'away-host)
       (connect-user guest 'away-guest)
       (create-room host 'away-host 'away-room)
       (send-msg guest '(join-room away-room away-guest))
       (recv-until guest (λ (m) (eq? m 'room-joined)))
       (ws-close! host)
       (check-equal? (list-ref (recv-until guest (λ (m) (and ((tagged 'room-members) m)
                                                             (= (length m) 6))))
                               5)
                     (list host-seen))
       (check-equal? (recv-until guest (tagged 'player-disconnected))
                     `(player-disconnected ,host-seen 30))
       (send-msg guest '(room-status away-room))
       (check-equal? (recv-until guest (tagged 'room-status)) '(room-status away-room open 2 6))
       ;; connected again, but not back at the table yet; then back
       (let ((again (connect-to-ws)) (third (connect-to-ws)))
         (connect-user third 'away-third)
         (send-msg third '(join-room away-room away-third))
         (check-equal? (cadr (recv-until third (tagged 'player-disconnected))) host-seen
                       "someone who joins now hears who is away")
         (check-equal? (connect-user again 'away-host) 'user-reconnected)
         (send-msg again '(add-bot-to-room away-room))
         (check-equal? (recv-until again (λ (m) (or (eq? m 'bot-added) ((tagged 'room-members) m))))
                       'bot-added "no member list before they ask for their seat")
         (send-msg again '(start-game away-room))
         (check-equal? (recv-until again (tagged 'start-game-failed))
                       '(start-game-failed room-not-ready (away-host)))
         (send-msg again '(join-room away-room away-host))
         (check-equal? (recv-until guest (tagged 'player-reconnected))
                       `(player-reconnected ,host-seen))
         (check-equal? (length (recv-until guest (tagged 'room-members))) 5 "nobody is away now")
         ;; a guest away holds up the start as well, and may be sent off at once
         (ws-close! third)
         (recv-until again (tagged 'player-disconnected) #:attempts 30)
         (send-msg again '(start-game away-room))
         (check-equal? (recv-until again (tagged 'start-game-failed))
                       `(start-game-failed room-not-ready (,(public-email 'away-third))))
         (send-msg again `(kick-from-room away-room away-host ,(public-email 'away-third)))
         (recv-until again (λ (m) (eq? m 'user-kicked)))
         ;; an explicit leave closes the table at once
         (send-msg again '(leave-room away-room away-host))
         (check-equal? (recv-until guest (tagged 'room-closed) #:attempts 20) '(room-closed away-room))
         (ws-close! again))
       (ws-close! guest))
     (putenv "LOBBY-HOLD-SECONDS" "0")
     (sleep 0.5))

   ;; --- the vote on a lost seat ---

   ;; the missing player returns in time: the vote is called off, with the message
   ;; that closes it in every app
   (test-begin
     (let* ((players (seat-scripted-table 'back-room '(back-host back-j1 back-j2 back-j3)
                                          #:mute (hash 'back-j3 '(request-bid))))
            (host (last players))
            (lost (cadr players))
            (seen (public-email 'back-j2)))
       (send-msg (scripted-connection host) '(start-game back-room))
       (await host (λ (events) (findf (tagged 'request-bid) events) #t) #:label 'back-started)
       (await lost (λ (events) (findf (tagged 'hand) events)) #:label 'back-dealt)
       (close-scripted! lost)
       (check-equal? (await host (λ (events) (findf (tagged 'seat-abandoned) events)) #:label 'back-vote)
                     `(seat-abandoned 1 ,seen))
       (let ((again (connect-to-ws)))
         (check-equal? (connect-user again 'back-j2) 'user-reconnected)
         (send-msg again '(rejoin back-j2))
         (check-false (cdr (assq 'vote (cadr (recv-until again (tagged 'game-snapshot)))))
                      "nobody votes on their own seat")
         (let ((closing (await host (λ (events) (findf (tagged 'seat-replaced) events))
                               #:label 'back-cancelled)))
           (check-equal? (take closing 3) `(seat-replaced 1 ,seen)))
         (check-equal? (await host (λ (events) (findf (tagged 'player-reconnected) events)))
                       `(player-reconnected ,seen))
         ;; too late to vote now
         (send-msg (scripted-connection host) '(replace-with-bot back-host))
         (sleep 1.2)
         (send-msg again '(rejoin back-j2))
         (recv-until again (tagged 'game-snapshot))
         ;; leaving on purpose is final, connected or not
         (send-msg again '(leave-game back-j2))
         (await host (λ (events) (= (length ((events-tagged 'seat-abandoned) events)) 2))
                #:label 'back-left)
         (sleep 1.5)
         (send-msg again '(rejoin back-j2))
         (check-equal? (recv-until again (tagged 'no-running-game) #:attempts 30) '(no-running-game))
         (check-equal? (length ((events-tagged 'seat-replaced) (unbox (scripted-events host)))) 1)
         (send-msg (scripted-connection host) '(close-game back-host))
         (await host (λ (events) (findf (tagged 'game-aborted) events)) #:label 'back-closed)
         (ws-close! again))
       (for-each close-scripted! players)
       (sleep 0.5)))

   ;; a voter who drops has their grace, and is asked again; whoever a bot took
   ;; over from is told so
   (test-begin
     (let* ((players (seat-scripted-table 'voter-room '(voter-host voter-j1 voter-j2 voter-j3)
                                          #:mute (hash 'voter-j3 '(request-bid))))
            (host (last players))
            (lost (cadr players)))
       (send-msg (scripted-connection host) '(start-game voter-room))
       (await lost (λ (events) (findf (tagged 'hand) events)) #:label 'voter-dealt)
       (close-scripted! lost)
       (await host (λ (events) (findf (tagged 'seat-abandoned) events)) #:label 'voter-vote)
       ;; every voter is gone at once, for less than their grace
       (for-each close-scripted! (remq lost players))
       (sleep 1.2)
       (let ((again (connect-to-ws)) (late (connect-to-ws)))
         (connect-user again 'voter-host)
         (send-msg again '(rejoin voter-host))
         (check-equal? (cdr (assq 'vote (cadr (recv-until again (tagged 'game-snapshot)))))
                       `((seat . 1) (email . ,(public-email 'voter-j2))))
         (check-equal? (recv-until again (tagged 'seat-abandoned) #:attempts 1)
                       `(seat-abandoned 1 ,(public-email 'voter-j2))
                       "for apps that don't read it off the snapshot, right after it")
         (send-msg again '(replace-with-bot voter-host))
         (check-pred bot-email? (caddr (recv-until again (tagged 'seat-replaced) #:attempts 30)))
         (connect-user late 'voter-j2)
         (send-msg late '(rejoin voter-j2))
         (check-equal? (recv-until late (tagged 'no-running-game)) '(no-running-game replaced))
         (send-msg again '(leave-game voter-host))
         (ws-close! again)
         (ws-close! late))
       (sleep 3)))

   ;; a player who is back only for a moment gets the whole grace again, also when
   ;; the match never noticed they were here
   (test-begin
     (putenv "RECONNECT-GRACE" "4")
     (let* ((players (seat-scripted-table 'flap-room '(flap-host flap-j1 flap-j2 flap-j3)
                                          #:mute (hash 'flap-j3 '(request-bid))))
            (host (last players)))
       (send-msg (scripted-connection host) '(start-game flap-room))
       (await (cadr players) (λ (events) (findf (tagged 'hand) events)) #:label 'flap-dealt)
       (close-scripted! (cadr players))
       (await host (λ (events) (findf (tagged 'player-disconnected) events)) #:label 'flap-gone)
       (sleep 2.5)
       (let ((moment (connect-to-ws)))
         (check-equal? (connect-user moment 'flap-j2) 'user-reconnected)
         (ws-close! moment))
       ;; more than the grace after the first drop, less than that after the second
       (sleep 3)
       (check-false (findf (tagged 'seat-abandoned) (unbox (scripted-events host))))
       (check-equal? (await host (λ (events) (findf (tagged 'seat-abandoned) events)) #:label 'flap-vote)
                     `(seat-abandoned 1 ,(public-email 'flap-j2)))
       (send-msg (scripted-connection host) '(close-game flap-host))
       (await host (λ (events) (findf (tagged 'game-aborted) events)) #:label 'flap-closed)
       (for-each close-scripted! players)
       (sleep 0.5))
     (putenv "RECONNECT-GRACE" "2"))

   ;; whoever walks out is free at once, though the others are still voting: the
   ;; first to leave, and a voter who leaves too. Their seats are voted on in turn.
   (test-begin
     (let* ((players (seat-scripted-table 'free-room '(free-host free-j1 free-j2 free-j3)
                                          #:mute (hash 'free-j3 '(request-bid))))
            (host (last players))
            (voter (third players))
            (lost (cadr players))
            (sent-to (λ (player tag) (length ((events-tagged tag) (unbox (scripted-events player)))))))
       (define (sits-down-elsewhere player room)
         (define email (scripted-email player))
         (sleep 1.5)
         (send-msg (scripted-connection player) `(make-room ,email ,room))
         (check-equal? (await player (λ (events) (or (memq 'room-created events)
                                                     (findf (tagged 'error) events)))
                              #:label room)
                       (memq 'room-created (unbox (scripted-events player)))))
       (send-msg (scripted-connection host) '(start-game free-room))
       (await (first players) (λ (events) (findf (tagged 'request-bid) events)) #:label 'free-started)
       (await lost (λ (events) (findf (tagged 'hand) events)) #:label 'free-dealt)
       (send-msg (scripted-connection lost) '(leave-game free-j2))
       (check-equal? (await host (λ (events) (findf (tagged 'seat-abandoned) events)) #:label 'free-vote)
                     `(seat-abandoned 1 ,(public-email 'free-j2)))
       (sits-down-elsewhere lost 'free-new-1)
       (send-msg (scripted-connection voter) '(leave-game free-j1))
       (sits-down-elsewhere voter 'free-new-2)
       ;; a restart now would not bring them back into the match they left
       (check-equal? (for/or ((row (load-live-matches)))
                       (and (equal? (cdr (assq 'room row)) 'free-room)
                            (map cdr (cdr (assq 'members row)))))
                     '(#f #t #t #f))
       ;; the match and they have nothing to do with each other any more
       (send-msg (scripted-connection voter) '(close-game free-j1))
       (define-values (lost-heard voter-heard)
         (values (length (unbox (scripted-events lost))) (length (unbox (scripted-events voter)))))
       (sleep 1.5)
       (check-equal? (sent-to host 'seat-abandoned) 1)
       (check-equal? (sent-to host 'game-aborted) 0)
       ;; a voter who comes back meanwhile sees the same people as before
       (send-msg (scripted-connection host) '(rejoin free-host))
       (check-equal? (cdr (assq 'members (cadr (await host (λ (events) (findf (tagged 'game-snapshot) events))
                                                      #:label 'free-snapshot))))
                     (list (public-email 'free-j3) (public-email 'free-j2) (public-email 'free-j1) 'free-host))
       (define asked (sent-to host 'seat-abandoned))
       (send-msg (scripted-connection host) '(replace-with-bot free-host))
       (await host (λ (events) (> (length ((events-tagged 'seat-abandoned) events)) asked)) #:label 'free-second-vote)
       (check-equal? (last ((events-tagged 'seat-abandoned) (unbox (scripted-events host))))
                     `(seat-abandoned 2 ,(public-email 'free-j1)))
       (send-msg (scripted-connection host) '(replace-with-bot free-host))
       (await host (λ (events) (= (length ((events-tagged 'seat-replaced) events)) 2)) #:label 'free-bots)
       ;; and the match goes on
       (send-msg (scripted-connection (first players)) '(put-bid free-j3 16))
       (await host (λ (events) (findf (tagged 'bid-placed) events)) #:label 'free-goes-on)
       (for ((player (list lost voter)))
         (for ((tag '(seat-replaced bid-placed turn game-aborted game-snapshot)))
           (check-false (findf (tagged tag) (drop (unbox (scripted-events player))
                                                  (if (eq? player lost) lost-heard voter-heard)))
                        (format "~a to ~a" tag (scripted-email player)))))
       ;; the last two go: with only bots and leavers left, the match closes
       (send-msg (scripted-connection host) '(leave-game free-host))
       (await (first players) (λ (events) (findf (λ (vote) (= (cadr vote) 3))
                                                 ((events-tagged 'seat-abandoned) events)))
              #:label 'free-host-left)
       (send-msg (scripted-connection (first players)) '(leave-game free-j3))
       (await (first players) (λ (events) (findf (tagged 'game-aborted) events)) #:label 'free-closed)
       (for-each close-scripted! players)
       (sleep 0.5)))

   ;; --- time limits outside card play ---

   ;; nobody answers anything: the server opens at 16, passes for the others,
   ;; chooses the longest suit, and tells the bidder what it chose
   (test-begin
     (putenv "BID-SECONDS" "1")
     (putenv "TRUMP-SECONDS" "1")
     (let* ((asked '(request-bid choose-trump play-card))
            (players (seat-scripted-table 'idle-room '(idle-host idle-j1 idle-j2 idle-j3)
                                          #:mute (for/hash ((id '(idle-host idle-j1 idle-j2 idle-j3)))
                                                   (values id asked))
                                          #:hellos (hash 'idle-j3 '("android" 3))))
            (host (last players))
            (bidder (first players)))
       (send-msg (scripted-connection host) '(start-game idle-room))
       (define events
         (takef (await host (λ (events) (and (findf (tagged 'bid-result) events) events))
                       #:label 'idle-bids)
                (negate (tagged 'bid-result))))
       (check-equal? ((events-tagged 'bid-placed) events)
                     '((bid-placed 0 16) (bid-placed 1 pass) (bid-placed 2 pass) (bid-placed 3 pass)))
       (check-equal? ((events-tagged 'timed-out) events)
                     '((timed-out 0) (timed-out 1) (timed-out 2) (timed-out 3) (timed-out 0)))
       (check-equal? ((events-tagged 'turn-timer) events)
                     '((turn-timer 0 1) (turn-timer 1 1) (turn-timer 2 1) (turn-timer 3 1) (turn-timer 0 1)))
       (check-equal? (findf (tagged 'trump-selected) events) '(trump-selected)
                     "the others learn only that it's chosen")
       (let ((heard (unbox (scripted-events bidder))))
         (check-equal? (findf (tagged 'trump-selected) heard)
                       `(trump-selected ,(choose-trump-suit (caddr (findf (tagged 'hand) heard)))))
         (check-false (findf (tagged 'game-snapshot) heard) "protocol 3 reads the suit there"))
       (for ((player players))
         (send-msg (scripted-connection player) `(leave-game ,(scripted-email player))))
       (await host (λ (events) (findf (tagged 'game-aborted) events)) #:label 'idle-over)
       (for-each close-scripted! players))
     (putenv "BID-SECONDS" "")
     ;; a bidder whose app doesn't read the suit there gets a snapshot with it
     (let* ((players (seat-scripted-table 'suit-room '(suit-host suit-j1 suit-j2 suit-j3)
                                          #:mute (hash 'suit-j3 '(choose-trump))))
            (host (last players)))
       (send-msg (scripted-connection host) '(start-game suit-room))
       (let ((snapshot (await (first players)
                              (λ (events) (findf (tagged 'game-snapshot) events)) #:label 'suit-told)))
         (check-not-false (cdr (assq 'trump (cadr snapshot))))
         (check-false (cdr (assq 'request (cadr snapshot)))))
       (check-false (findf (tagged 'game-snapshot) (unbox (scripted-events host))))
       (send-msg (scripted-connection host) '(leave-game suit-host))
       (await (first players) (λ (events) (findf (tagged 'seat-abandoned) events)) #:label 'suit-vote)
       (send-msg (scripted-connection (first players)) '(close-game suit-j3))
       (await (first players) (λ (events) (findf (tagged 'game-aborted) events)) #:label 'suit-over)
       (for-each close-scripted! players))
     (putenv "TRUMP-SECONDS" ""))

   ;; one deadline per turn: a wrong card, over and over, doesn't put it off, and
   ;; nor does anything else a player sends
   (test-begin
     (putenv "TURN-SECONDS" "2")
     (let* ((players (seat-scripted-table 'stall-room '(stall-host stall-j1 stall-j2 stall-j3)
                                          #:mute (hash 'stall-j3 '(play-card))))
            (host (last players))
            (staller (first players)))
       (send-msg (scripted-connection host) '(start-game stall-room))
       (await staller (λ (events) (findf (tagged 'play-card) events)) #:label 'stall-asked)
       (for ((_ 8))
         (send-msg (scripted-connection staller) '(card-played stall-j3 nonsense))
         (sleep 0.4))
       (let ((events (unbox (scripted-events host))))
         (check-not-false (member '(timed-out 0) events) "timed out after 2 s, whatever they sent")
         (define waits
           (map caddr (filter (λ (m) (and ((tagged 'turn-timer) m) (equal? (cadr m) 0)))
                              (takef (memf (tagged 'bid-result) events)
                                     (λ (m) (not (equal? m '(timed-out 0))))))))
         (check-equal? waits (sort waits >) "each time with only what is left"))
       (send-msg (scripted-connection host) '(leave-game stall-host))
       (await staller (λ (events) (findf (tagged 'seat-abandoned) events)) #:label 'stall-vote)
       (send-msg (scripted-connection staller) '(close-game stall-j3))
       (await staller (λ (events) (findf (tagged 'game-aborted) events)) #:label 'stall-over)
       (for-each close-scripted! players))
     (putenv "TURN-SECONDS" ""))

   ;; a host who never deals: the next hand deals itself, and says when. The hands
   ;; each side has won come with every result, the snapshot and the saved match.
   (test-begin
     (putenv "NEXT-HAND-SECONDS" "2")
     (let* ((players (seat-scripted-table 'deal-room '(deal-host deal-j1 deal-j2 deal-j3)))
            (host (last players)))
       (send-msg (scripted-connection host) '(start-game deal-room))
       (let* ((result (await host (λ (events) (nth-hand-result events 1)) #:label 'deal-result))
              (won (if (result-ref result 'made)
                       '((evens . 1) (odds . 0))
                       '((evens . 0) (odds . 1)))))
         (check-equal? (result-ref result 'hands-won) won)
         (send-msg (scripted-connection host) '(rejoin deal-host))
         (let ((body (cadr (await host (λ (events) (findf (tagged 'game-snapshot) events))
                                  #:label 'deal-snapshot))))
           (check-equal? (cdr (assq 'hands-won body)) won)
           (check-true (<= 1 (cdr (assq 'next-hand-in body)) 2))
           (check-false (cdr (assq 'turn-ends-in body))))
         (check-equal? (cdr (assq 'hands-won
                                  (findf (λ (row) (eq? (cdr (assq 'room row)) 'deal-room))
                                         (load-live-matches))))
                       (cons (cdar won) (cdadr won)))
         (await host
                (λ (events)
                  (let ((after (memf (tagged 'hand-result) events)))
                    (and (member '(turn-timer 3 2) after) (findf (tagged 'hand) after))))
                #:timeout 5 #:label 'dealt-by-itself))
       (send-msg (scripted-connection host) '(leave-game deal-host))
       (await (first players) (λ (events) (findf (tagged 'seat-abandoned) events)) #:label 'deal-vote)
       (send-msg (scripted-connection (first players)) '(close-game deal-j3))
       (await (first players) (λ (events) (findf (tagged 'game-aborted) events)) #:label 'deal-over)
       (for-each close-scripted! players))
     (putenv "NEXT-HAND-SECONDS" ""))

   ;; a match saved before hands were counted still restores, without a number
   (test-begin
     ;; matches other scenarios left suspended aren't restored with these two
     (for ((row (load-live-matches))) (clear-live-match! (cdr (assq 'room row))))
     (for ((room '(count-new count-old)) (more '(((hands-won . (2 . 1))) ())))
       (save-live-match! room
                         `((room . ,room) (started . 1) (hand . 4) (evens . 1) (odds . 0) (target . 6)
                           (members . ((,room . #f) (b1 . #t) (b2 . #t) (b3 . #t))) ,@more)))
     (check-equal? (length (load-live-matches)) 2)
     (restore-live-matches!)
     (for ((id '(count-new count-old)) (expected '(((evens . 2) (odds . 1)) #f)))
       (let ((connection (connect-to-ws)))
         (connect-user connection id)
         (send-msg connection `(rejoin ,id))
         (check-equal? (cdr (assq 'hands-won (cadr (recv-until connection (tagged 'game-snapshot)))))
                       expected)
         (send-msg connection `(leave-game ,id))
         (recv-until connection (tagged 'game-aborted) #:attempts 60)
         (ws-close! connection)))
     (sleep 0.5))

   ;; --- a newer connection takes over ---

   ;; the old one alone is told, can no longer act for the player, and takes
   ;; nothing with it when it closes
   (test-begin
     (let ((host (connect-to-ws)) (first-tab (connect-to-ws)) (second-tab (connect-to-ws)))
       (connect-user host 'tab-host)
       (create-room host 'tab-host 'tab-room)
       (connect-user first-tab 'tab-guest)
       (send-msg first-tab '(join-room tab-room tab-guest))
       (recv-until first-tab (λ (m) (eq? m 'room-joined)))
       (check-equal? (connect-user second-tab 'tab-guest) 'user-reconnected
                     "and nothing about it comes first here")
       (send-msg second-tab '(join-room tab-room tab-guest))
       (recv-until second-tab (λ (m) (eq? m 'room-joined)))
       (check-equal? (recv-until first-tab (tagged 'session-replaced)) '(session-replaced))
       (send-msg first-tab '(leave-room tab-room tab-guest))
       (check-equal? (recv-until first-tab (tagged 'error)) '(error user-not-connected))
       (ws-close! first-tab)
       (sleep 0.5)
       (send-msg second-tab '(room-status tab-room))
       (check-equal? (recv-until second-tab (tagged 'room-status)) '(room-status tab-room open 2 6))
       (send-msg host '(add-bot-to-room tab-room))
       (check-equal? (length (recv-until host (λ (m) (and ((tagged 'room-members) m)
                                                         (= (length (caddr m)) 3)))))
                     5 "nobody is away")
       (send-msg second-tab '(leave-room tab-room tab-guest))
       (check-equal? (recv-until second-tab (λ (m) (or (eq? m 'room-left) ((tagged 'error) m))))
                     'room-left)
       (ws-close! second-tab)
       (ws-close! host)
       (sleep 0.5)))

   ;; A connection that only looks at the standings takes nothing over. The
   ;; Android app opens one when it starts, and on a slow link that one can
   ;; arrive when the player is already playing on the next.
   (test-begin
     (let* ((me "asha-late01@game.local")
            (player (online-player me #:mute '(request-bid)))
            (playing (scripted-connection player)))
       (define (heard tag) (filter (tagged tag) (unbox (scripted-events player))))
       ;; what the app sends for the standings, all at once and then gone
       (define (late-standings!)
         (let ((late (connect-to-ws)))
           (send-msg late '(client-hello android 2))
           (send-msg late '(set-name ""))
           (send-msg late `(connect-user ,me "none"))
           (send-msg late `(get-standings ,me week))
           (check-pred pair? (recv-until late (tagged 'standings)))
           (ws-close! late)
           (sleep 0.5)
           (check-equal? (heard 'session-replaced) '())))
       (send-msg playing '(set-name "Asha"))
       (await player (λ (events) (findf (tagged 'name-set) events)) #:label 'late-named)

       ;; waiting at a table
       (send-msg playing `(make-room ,me late-room))
       (await player (λ (events) (memq 'room-created events)) #:label 'late-table)
       (late-standings!)
       (send-msg playing '(add-bot-to-room late-room))
       (await player (λ (events)
                       (findf (λ (m) (and ((tagged 'room-members) m) (= (length (caddr m)) 2)))
                              events))
              #:label 'late-table-goes-on)

       ;; searching
       (putenv "SEARCH-WAIT-ALONE" "30")
       (putenv "SEARCH-WAIT-RECENT" "30")
       (send-msg playing `(find-match ,me))
       (await player (λ (events) (findf (tagged 'search-status) events)) #:label 'late-searching)
       (late-standings!)
       (send-msg playing `(play-bots-now ,me))
       (putenv "SEARCH-WAIT-ALONE" "1")
       (putenv "SEARCH-WAIT-RECENT" "1")

       ;; in a match, with a bid to make
       (await player (λ (events) (findf (tagged 'request-bid) events)) #:label 'late-asked)
       (late-standings!)
       (check-equal? (heard 'player-disconnected) '())
       (send-msg playing `(put-bid ,me 16))
       (await player (λ (events) (findf (tagged 'bid-placed) events)) #:label 'late-bid)
       (check-equal? (remove-duplicates
                      (for*/list ((message (heard 'player-names)) (pair (cadr message))) (cadr pair)))
                     '("Asha") "and the name given there changes nobody here")

       ;; one that comes for the seat gets it
       (let ((here (connect-to-ws)))
         (connect-user here me)
         (send-msg here `(rejoin ,me))
         (check-pred pair? (recv-until here (tagged 'game-snapshot)))
         (await player (λ (events) (findf (tagged 'session-replaced) events)) #:label 'late-taken-over)
         (send-msg playing `(leave-game ,me))
         (check-equal? (await player (λ (events) (findf (tagged 'error) events)) #:label 'late-refused)
                       '(error user-not-connected))
         (send-msg here `(leave-game ,me))
         (recv-until here (tagged 'game-aborted) #:attempts 60)
         (ws-close! here))
       (close-scripted! player)
       (sleep 0.5)))

   ;; no real ids: in every message of every scenario above, the only player's
   ;; email anyone was sent is their own. search-status names are display names.
   (test-begin
     (let* ((players (unbox *all-scripted*))
            (emails (list->set (map (λ (p) (format "~a" (scripted-email p))) players))))
       (define (leaks datum own)
         (cond
           ((and (pair? datum) (eq? (car datum) 'names)) '())
           ((pair? datum) (append (leaks (car datum) own) (leaks (cdr datum) own)))
           ((or (string? datum) (symbol? datum))
            (let ((text (format "~a" datum)))
              (if (and (set-member? emails text) (not (equal? text own)))
                  (list text)
                  '())))
           (else '())))
       (check-true (> (length players) 40))
       (for* ((player players)
              (message (unbox (scripted-events player))))
         (check-equal? (leaks message (format "~a" (scripted-email player))) '()
                       (format "~a was sent ~a" (scripted-email player) message)))))

   ;; stop server after tests, release the throwaway database
   (begin (*service*)
          (storage-stop!)
          (when (file-exists? test-db) (delete-file test-db)))))

(run-tests game-tests)
