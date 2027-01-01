#lang racket

;; How the server holds up as a server: starting again with matches in its
;; database, limits on what a connection may send, its health check and its
;; logs. Run it like tests.rkt: raco test -t server-tests.rkt

(require rackunit
         rackunit/text-ui
         net/rfc6455
         net/url
         net/http-client
         db
         (only-in web-server/http header)
         "./server.rkt"
         (only-in (submod "./server.rkt" user) public-email get-connected-users-email)
         "./client.rkt"
         "./listener.rkt"
         "./push.rkt"
         "./storage.rkt"
         json
         racket/runtime-path)

(define test-port (or (string->number (or (getenv "TEST-PORT") "")) 18081))
(define-runtime-path server-path "server.rkt")
(define test-db (make-temporary-file "game28-stest-~a.db"))

;; everything the server prints goes here too, for the test on logs
(define log (open-output-string))

;; what is in it so far, which it then forgets
(define (get-output-string* port)
  (bytes->string/utf-8 (get-output-bytes port #t)))

(define (send connection message)
  (ws-send! connection (format "~s" message)))

;; a connection that breaks off is closed too
(define (receive connection)
  (define text (with-handlers ((exn:fail? (λ (_) eof))) (ws-recv connection)))
  (if (eof-object? text) 'closed (read (open-input-string text))))

;; the first message that pred accepts, or 'nothing after so many seconds
(define (until connection pred #:seconds (seconds 10))
  (define found (make-channel))
  (define reader
    (thread (λ ()
              (let loop ()
                (define message (receive connection))
                (if (or (eq? message 'closed) (pred message))
                    (channel-put found message)
                    (loop))))))
  (begin0 (or (sync/timeout seconds found) 'nothing)
          (kill-thread reader)))

(define ((tagged . tags) message)
  (and (pair? message) (memq (car message) tags) #t))

(define (answer? message) (or (symbol? message) ((tagged 'error) message)))

(define (ask connection message (pred answer?))
  (send connection message)
  (until connection pred))

;; a player on a connection of their own
(define (join email #:key (key #f))
  (define connection (connect-to-ws))
  (connect-user connection email #:key key)
  connection)

(define (health)
  (define-values (status headers in)
    (http-sendrecv "localhost" "/health" #:port test-port))
  (list (string->number (cadr (string-split (bytes->string/latin-1 status))))
        (port->string in)))

;; the same with a name in any script, as the apps send it: before connect-user
(define (join-as email name #:key (key #f))
  (define connection (connect-to-ws))
  (ask connection `(set-name ,name) (λ (m) (or (eq? m 'invalid-request) ((tagged 'name-set) m))))
  (connect-user connection email #:key key)
  connection)

;; everything that arrives until it has been quiet for a moment, oldest first
(define (heard-by connection)
  (let loop ((heard '()))
    (define message (until connection (λ (_) #t) #:seconds 0.7))
    (if (memq message '(nothing closed)) (reverse heard) (loop (cons message heard)))))

;; the names these messages give a player, in order
(define (names-in messages email #:own? (own? #f))
  (define shown (if own? email (public-email email)))
  (for*/list ((message messages) #:when ((tagged 'player-names) message)
              (entry (cadr message)) #:when (equal? (car entry) shown))
    (cadr entry)))

;; an event with what thunk returns
(define (thread-result thunk)
  (define result (make-channel))
  (thread (λ () (channel-put result (with-handlers ((exn:fail? values)) (thunk)))))
  result)

;; (tag ((name . value) …)) -> the value, or #f
(define (field message name)
  (define fields (and (pair? message) (pair? (cdr message)) (cadr message)))
  (define entry (and (list? fields) (assq name fields)))
  (and entry (cdr entry)))

;; a match as the server saves it while it runs; hand 3 opens at seat 2, and a
;; paused one is at hand 5, where seat 0 opens
(define (save-row! room members #:paused? (paused? #f))
  (save-live-match! room
                    `((room . ,room) (online . #f) (started . ,(- (current-seconds) 60))
                      (hand . ,(if paused? 5 3)) (hands-won . ,(if paused? '(1 . 3) '(0 . 2))) (evens . -2) (odds . 1) (target . 6)
                      (members . ,members) (deck . #f)
                      ,@(if paused?
                            `((paused . #t) (paused-at . ,(current-seconds)) (platform . "web")
                              (stage . bidding) (paused-hand . 5) (humans-at-start . 1))
                            '()))))

;; runs proc while the server's own bots can't connect to it; proc may let them
;; in early by calling its argument
(define (with-no-way-in proc)
  (define (way-in!) (putenv "GAME-PORT" (number->string test-port)))
  (dynamic-wind
   (λ () (putenv "GAME-PORT" "1")) ; nothing listens there
   (λ () (proc way-in!))
   way-in!))

(define-test-suite server-tests
  (around
   (begin
     (putenv "GAME-PORT" (number->string test-port))
     (putenv "RECONNECT-GRACE" "30")
     (putenv "LOBBY-HOLD-SECONDS" "0.2")
     (storage-start! test-db)
     (current-output-port (combine-output (current-output-port) log)))

   (let ((stop (start-service test-port)))

     (test-case "a connection is one player's, under whatever name"
       (define key (make-string 32 #\k))
       (define connection (connect-to-ws))
       (check-equal? (connect-user connection "asha-one1@game.local" #:key key) 'user-connected)
       (check-equal? (connect-user connection "birju-two2@game.local" #:key key)
                     '(error not-your-player))
       (check-equal? (ask connection '(make-room "asha-one1@game.local" "Asha's table"))
                     'room-created)
       ;; the same player, renamed: the table opened under the old name closes
       (check-equal? (connect-user connection "asha-new-one1@game.local" #:key key)
                     'user-connected)
       (check-equal? (ask connection '(room-status "Asha's table") (tagged 'room-status))
                     '(room-status "Asha's table" closed 0 0))
       (check-false (member "asha-one1@game.local" (get-connected-users-email)))
       (check-equal? (ask connection '(make-room "asha-new-one1@game.local" "Asha's table"))
                     'room-created)
       ;; and as the standings screen renames: a name of its own, on any connection
       (check-equal? (cdr (assq 'name (cdr (assq 'you (cadr (ask connection
                                                                 '(get-standings "meera-one1@game.local" week)
                                                                 (tagged 'standings)))))))
                     "Meera")
       (ws-close! connection))

     (test-case "names have a length"
       (define connection (connect-to-ws))
       (check-equal? (connect-user connection (make-string 201 #\a)) '(error invalid-message))
       (check-equal? (connect-user connection 'short) 'user-connected)
       (check-equal? (ask connection `(make-room short ,(make-string 401 #\a)))
                     '(error invalid-message))
       (check-equal? (ask connection `(make-room short (a list))) '(error invalid-message))
       (ws-close! connection))

     (test-case "a message is plain data, and only that"
       (define connection (connect-to-ws))
       (for ((text '("(ping #e1)" "(ping #0=(1))" "(ping #3(1))" "(ping |a|)" "(ping" "ping"
                                  "(\"ping\")" "()" ")")))
         (ws-send! connection text)
         (check-pred (tagged 'error) (until connection answer?) text))
       (for ((text '("(ping)" "(ping 1 \"a \\\" #e1 | b\" #t #f #s(card jack 7 heart 3))")))
         (ws-send! connection text)
         (check-equal? (until connection answer?) 'pong text))
       (ws-close! connection))

     (test-case "the longest diagnostics report fits, and a longer message ends the connection"
       (define connection (connect-to-ws))
       ;; every character escaped: twice as long to send
       (check-equal? (ask connection `(diagnostics ,(make-string 16384 #\")) (tagged 'done 'error))
                     '(done))
       (check-equal? (ask connection `(diagnostics ,(make-string 16384 #\ക)) (tagged 'done 'error))
                     '(done))
       (define sending (thread (λ () (with-handlers ((exn:fail? void))
                                       (send connection `(ping ,(make-string 5000000 #\x)))))))
       (check-equal? (until connection (λ (m) (eq? m 'pong))) 'closed)
       (sync/timeout 5 sending))

     (test-case "a flood of messages is slowed down, and holds nobody else up"
       (define flooder (connect-to-ws))
       (define count (+ +burst+ (* 3 +per-second+)))
       (define start (current-inexact-milliseconds))
       (for ((_ count)) (send flooder '(ping)))
       (define other (connect-to-ws))
       (check-equal? (ask other '(ping)) 'pong)
       (check-true (< (- (current-inexact-milliseconds) start) 2000))
       (for ((_ count)) (check-equal? (receive flooder) 'pong))
       ;; three seconds' worth too many came: the next waits that out
       (check-equal? (ask flooder '(ping)) 'pong)
       (check-true (> (- (current-inexact-milliseconds) start) 2000))
       (ws-close! flooder)
       (ws-close! other))

     (stop))

   ;; --- table names ---

   (test-case "two tables with the same name are kept apart"
     (define stop (start-service test-port))
     (define name "Asha's table")
     (define (open! connection email)
       (send connection `(make-room ,email ,name))
       (define first-answer (until connection (λ (m) (or (answer? m) ((tagged 'table-name) m)))))
       (if (pair? first-answer)
           (list first-answer (until connection answer?))
           first-answer))
     (define (add-bot! connection)
       (check-equal? (ask connection `(add-bot-to-room ,name)) 'bot-added))
     (define (members connection count)
       (cadr (until connection (λ (m) (and ((tagged 'room-members) m) (= count (length (caddr m))))))))
     (define a (join 'asha-a))
     (define b (join 'asha-b))
     (check-equal? (open! a 'asha-a) 'room-created)
     (check-equal? (open! b 'asha-b) '((table-name "Asha's table (2)") room-created))
     (check-equal? (open! a 'asha-a) 'room-created "opening one's own table again keeps its name")

     ;; and so does opening the second one again, which says its name again
     (check-equal? (open! b 'asha-b) '((table-name "Asha's table (2)") room-created))

     ;; the second host's app only knows the name it asked for
     (send b `(add-bot-to-room ,name))
     (check-equal? (members b 2) "Asha's table (2)")
     (check-equal? (until b answer?) 'bot-added)
     (define guest (join 'guest))
     (check-equal? (ask guest `(join-room ,name guest)) 'room-joined)
     (check-equal? (members a 2) name)
     (define other (join 'other-guest))
     (check-equal? (ask other '(join-room "Asha's table (2)" other-guest)) 'room-joined)
     (check-equal? (ask b `(kick-from-room ,name asha-b ,(public-email 'other-guest))) 'user-kicked)
     (check-equal? (ask b `(leave-room ,name asha-a)) '(error not-your-player))
     (check-equal? (ask guest `(add-bot-to-room ,name)) '(error not-host))
     (check-equal? (ask guest `(room-status ,name) (tagged 'room-status))
                   `(room-status ,name open 2 6))

     ;; and both can play at the same time
     (for ((_ 2)) (add-bot! a))
     (for ((_ 2)) (add-bot! b))
     (send a `(start-game ,name))
     (until a (tagged 'hand))
     ;; with the first one playing, the name leads to the table that is open
     (check-equal? (ask other `(room-status ,name) (tagged 'room-status))
                   `(room-status ,name full 4 6))
     (send b `(start-game ,name))
     (check-pred (tagged 'hand) (until b (tagged 'hand 'start-game-failed)))
     (check-equal? (ask other `(room-status ,name) (tagged 'room-status))
                   `(room-status ,name playing 4 0))

     ;; a third table, while both play
     (check-equal? (open! other 'other-guest) '((table-name "Asha's table (3)") room-created))
     (define late (join 'late-guest))
     (check-equal? (ask late `(join-room ,name late-guest)) 'room-joined)
     (check-equal? (ask late `(leave-room ,name late-guest)) 'room-left)
     (for ((c (list a b)) (who '(asha-a asha-b))) (send c `(leave-game ,who)) (until c (tagged 'game-aborted)))
     (for-each ws-close! (list a b guest other late))
     (sleep 0.5)
     (stop))

   ;; --- seats at a waiting table ---

   (test-case "taps on one free seat, all at once, bring one bot"
     (define stop (start-service test-port))
     (define host (join 'tap-host))
     (check-equal? (ask host '(make-room tap-host tap-room)) 'room-created)
     (define before (length (get-connected-users-email)))
     (for ((_ 3)) (send host '(add-bot-to-room tap-room 2)))
     (define (bot-answer? m) (or (answer? m) ((tagged 'seat-taken) m)))
     (define answers (for/list ((_ 3)) (until host bot-answer?)))
     (check-equal? (count (λ (m) (eq? m 'bot-added)) answers) 1)
     (check-equal? (count (tagged 'seat-taken) answers) 2)
     (check-equal? (ask host '(room-status tap-room) (tagged 'room-status))
                   '(room-status tap-room open 2 6))
     (check-equal? (length (get-connected-users-email)) (add1 before) "the spare bots are gone")
     (ws-close! host)
     (sleep 0.5)
     (stop))

   (test-case "the first to come is the host's partner, and the host may choose another"
     (define stop (start-service test-port))
     (define host (join 'pair-host))
     (define guest (join 'pair-guest))
     (define third (join 'pair-third))
     (define (seats count)
       (map (λ (email) (car (regexp-match #rx"^(?:pair-)?[a-z]*" (format "~a" email))))
            (list-ref (until host (λ (m) (and ((tagged 'room-members) m) (= (length m) 5)
                                              (= (length (caddr m)) count))))
                      4)))
     (check-equal? (ask host '(make-room pair-host pair-room)) 'room-created)
     (send host '(add-bot-to-room pair-room))
     (check-equal? (seats 2) '("pair-host" "" "" "bot") "a bot leaves the partner's seat free")
     (check-equal? (ask guest '(join-room pair-room pair-guest)) 'room-joined)
     (check-equal? (seats 3) '("pair-host" "" "pair-guest" "bot"))
     (check-equal? (ask third '(join-room pair-room pair-third)) 'room-joined)
     (check-equal? (seats 4) '("pair-host" "pair-third" "pair-guest" "bot"))

     (define (partner! c who whom) (ask c `(make-partner pair-room ,who ,(public-email whom))))
     (check-equal? (partner! guest 'pair-guest 'pair-third) '(error not-host))
     (check-equal? (partner! guest 'pair-host 'pair-third) '(error not-your-player))
     (check-equal? (ask host '(make-partner pair-room pair-host pair-host)) '(error cannot-partner-host))
     (check-equal? (partner! host 'pair-host 'nobody) '(error not-a-member))
     (send host `(make-partner pair-room pair-host ,(public-email 'pair-third)))
     (check-equal? (seats 4) '("pair-host" "pair-guest" "pair-third" "bot") "the two change places")
     (send host `(make-partner pair-room pair-host ,(public-email 'pair-third)))
     (check-equal? (seats 4) '("pair-host" "pair-guest" "pair-third" "bot") "asking again changes nothing")
     ;; into an empty seat
     (check-equal? (ask third '(leave-room pair-room pair-third)) 'room-left)
     (check-equal? (seats 3) '("pair-host" "pair-guest" "" "bot"))
     (send host `(make-partner pair-room pair-host ,(public-email 'pair-guest)))
     (check-equal? (seats 3) '("pair-host" "" "pair-guest" "bot"))
     (for-each ws-close! (list host guest third))
     (sleep 0.5)
     (stop))

   (test-case "a table that closes takes its seating with it"
     (define stop (start-service test-port))
     (define host (join 'plan-host))
     (define guest (join 'plan-guest))
     (check-equal? (ask host '(make-room plan-host plan-room)) 'room-created)
     (check-equal? (ask guest '(join-room plan-room plan-guest)) 'room-joined)
     (check-equal? (ask host '(leave-room plan-room plan-host)) 'room-left)
     ;; the guest had seat 2; at a table of their own they are the host, at 0
     (check-equal? (ask guest '(make-room plan-guest plan-room)) 'room-created)
     (send guest '(add-bot-to-room plan-room 1))
     (match-define (list _ _ _ _ (list first-seat _ ...))
       (until guest (λ (m) (and ((tagged 'room-members) m) (= (length (caddr m)) 2)
                                (regexp-match? #rx"^bot-" (format "~a" (car (caddr m))))))))
     (check-equal? first-seat 'plan-guest)
     (for-each ws-close! (list host guest))
     (sleep 0.5)
     (stop))

   ;; --- health ---

   (test-case "the health check makes a table, and nobody notices"
     (define stop (start-service test-port))
     (define onlooker (join 'onlooker))
     (define before (get-connected-users-email))
     (get-output-string* log)
     (check-equal? (health) '(200 "ok"))
     ;; a table was made for it, with a bot or two signing in, once for both
     (check-equal? (health) '(200 "ok"))
     (check-equal? (length (regexp-match* #rx"connect-user from" (get-output-string* log))) 2)
     (check-equal? (get-connected-users-email) before)
     (check-equal? (ask onlooker '(get-active-rooms) (tagged 'active-rooms)) '(active-rooms ()))
     (check-equal? (ask onlooker '(ping)) 'pong)
     (stop)
     ;; it says so when tables can't be made, and when they can again
     (health-seconds 0)
     (define stop-again (start-service test-port))
     (check-equal? (car (with-no-way-in (λ (_) (health)))) 503)
     (check-equal? (health) '(200 "ok"))
     (storage-stop!)
     (check-equal? (health) '(503 "the database doesn't answer"))
     (storage-start! test-db)
     (check-equal? (health) '(200 "ok"))
     (ws-close! onlooker)
     (stop-again))

   (test-case "a server that is putting matches back isn't healthy yet"
     (save-row! 'busy-room '((busy-host . #f) (b . #t) (b . #t) (b . #t)))
     (define-values (starting answer)
       (with-no-way-in
        (λ (way-in!)
          (define starting (thread-result (λ () (start-and-restore! test-port))))
          (sleep 0.5)
          (define answer (health))
          (way-in!)
          (values starting answer))))
     (check-equal? (car answer) 503)
     (define stop (sync starting))
     (check-equal? (health) '(200 "ok"))
     (define connection (join 'busy-host))
     (send connection '(leave-game busy-host))
     (until connection (tagged 'game-aborted))
     (ws-close! connection)
     (stop))

   ;; --- logs ---

   (test-case "the logs say who sent what, and nothing that is anyone's own"
     (get-output-string* log)
     (putenv "TURN-SECONDS" "1")
     (define stop (start-service test-port))
     (define key (make-string 32 #\k))
     (define email "asha-secret1@game.local")
     (define connection (join email #:key key))
     (ask connection `(ops-metrics ,(make-string 40 #\t)) (tagged 'ops-metrics 'error))
     (ask connection `(make-room ,email log-room))
     (for ((_ 3)) (ask connection '(add-bot-to-room log-room) (λ (m) (eq? m 'bot-added))))
     (send connection '(start-game log-room))
     (send connection `(rejoin ,email))
     (send connection `(rejoin (,email . 7)))
     (send connection `(put-bid ,email not-a-number))
     (ws-send! connection (format "(ping |~a|)" email))
     (let play ((timeouts 0))
       (match (until connection (tagged 'request-bid 'choose-trump 'timed-out))
         ((cons 'request-bid _) (send connection `(put-bid ,email 28)) (play timeouts))
         ((cons 'choose-trump _) (send connection `(selected-trump ,email heart)) (play timeouts))
         (_ (when (< timeouts 2) (play (add1 timeouts))))))
     (send connection `(leave-game ,email))
     (until connection (tagged 'game-aborted))
     (ws-close! connection)
     (putenv "TURN-SECONDS" "")
     (sleep 1)
     (stop)
     (define lines (string-split (get-output-string* log) "\n"))
     (check-true (> (length lines) 50))
     (for ((secret (list "secret1" key "tttt" "heart" "club" "diamond" "spade" "jack" "#s(" "Sec-WebSocket")))
       (check-equal? (filter (λ (line) (string-contains? line secret)) lines) '() secret))
     (for ((wanted '("connect-user from nobody yet" "make-room from player" "selected-trump from player"
                     "sending request-bid to player" "ran out of time")))
       (check-true (ormap (λ (line) (string-contains? line wanted)) lines) wanted)))

   ;; --- starting again ---
   ;; the rows below are what a stopped server leaves in its database

   (test-case "a player who comes back at once finds their match"
     ;; several matches, so that putting them back takes a while; theirs is last
     (save-row! 'back-room '((back-j1 . #f) (b . #t) (b . #t) (back-host . #f)))
     (for ((i 5))
       (save-row! (format "other-~a" i) `((,(format "other-~a" i) . #f) (b . #t) (b . #t) (b . #t))))
     (define coming
       (thread-result
        (λ ()
          (define connection (let dial ()
                               (with-handlers ((exn:fail? (λ (_) (sleep 0.005) (dial))))
                                 (connect-to-ws))))
          (send connection '(connect-user back-host "x"))
          (send connection '(rejoin back-host))
          (send connection '(room-status back-room))
          (define snapshot (until connection (tagged 'game-snapshot 'no-running-game 'error)))
          (list snapshot connection))))
     (define stop (start-and-restore! test-port))
     (match-define (list snapshot connection) (sync coming))
     (check-equal? (field snapshot 'room) 'back-room)
     (check-equal? (field snapshot 'hand-number) 3)
     (check-equal? (field snapshot 'evens) -2)
     (check-equal? (field snapshot 'hands-won) '((evens . 0) (odds . 2)))
     (check-equal? (until connection (tagged 'room-status)) '(room-status back-room playing 4 0))
     ;; and the table reaches them: the other player leaves, and a vote is on
     (define other (join 'back-j1))
     (send other '(leave-game back-j1))
     (check-pred (tagged 'seat-abandoned) (until connection (tagged 'seat-abandoned)))
     (send connection '(close-game back-host))
     (until connection (tagged 'game-aborted))
     (check-equal? (length (load-live-matches)) 5)
     (for ((i 5))
       (define email (format "other-~a" i))
       (define connection (join email))
       (check-equal? (field (ask connection `(rejoin ,email) (tagged 'game-snapshot 'no-running-game))
                            'room)
                     email)
       (send connection `(leave-game ,email))
       (until connection (tagged 'game-aborted))
       (ws-close! connection))
     (check-equal? (load-live-matches) '())
     (ws-close! connection)
     (ws-close! other)
     (stop))

   (test-case "a bot that is refused at first is tried again"
     (save-row! 'late-room '((late-host . #f) (b . #t) (b . #t) (b . #t)))
     (define stop
       (with-no-way-in
        (λ (way-in!)
          (thread (λ () (sleep 0.5) (way-in!)))
          (start-and-restore! test-port))))
     (define connection (join 'late-host))
     (check-equal? (field (ask connection '(rejoin late-host) (tagged 'game-snapshot 'no-running-game))
                          'room)
                   'late-room)
     (send connection '(leave-game late-host))
     (until connection (tagged 'game-aborted))
     (ws-close! connection)
     (stop))

   (test-case "a match that can't be restored is closed, and leaves nothing behind"
     (save-row! 'lost-room '((lost-j1 . #f) (b . #t) (b . #t) (lost-host . #f)))
     (save-live-match! 'odd-room '((room . odd-room) (hand . 1) (members . (1 2 3))))
     (define before (length (get-connected-users-email)))
     (define stop
       (with-no-way-in (λ (_) (start-and-restore! test-port))))
     (check-equal? (load-live-matches) '())
     (check-equal? (length (get-connected-users-email)) before)
     (define connection (join 'lost-host))
     (check-equal? (ask connection '(rejoin lost-host) (tagged 'game-snapshot 'no-running-game))
                   '(no-running-game))
     (check-equal? (ask connection '(room-status lost-room) (tagged 'room-status))
                   '(room-status lost-room finished 0 0))
     (check-equal? (ask connection '(make-room lost-host next-room)) 'room-created)
     (ws-close! connection)
     (stop))

   (test-case "players aren't kept waiting for ever"
     ;; a port that takes the bots' connections and never answers them
     (define mute (tcp-listen 0 5 #f "localhost"))
     (define-values (_a mute-port _b _c) (tcp-addresses mute #t))
     (save-row! 'mute-room '((mute-host . #f) (b . #t) (b . #t) (b . #t)))
     (putenv "GAME-PORT" (number->string mute-port))
     (define starting (thread-result (λ () (start-and-restore! test-port #:hold-seconds 1))))
     (sync/timeout 10 mute) ; a bot has called there
     (putenv "GAME-PORT" (number->string test-port))
     (define start (current-inexact-milliseconds))
     (define connection (join 'mute-host))
     (check-true (< 200 (- (current-inexact-milliseconds) start) 2000))
     (define stop (sync starting))
     (check-equal? (load-live-matches) '())
     (ws-close! connection)
     (tcp-close mute)
     (stop))

   (let ((stop (start-service test-port)))

     (test-case "someone already here is taken into the match as they are"
       (save-row! 'here-room '((here-host . #f) (b . #t) (b . #t) (b . #t)))
       (define connection (join 'here-host))
       (restore-live-matches!)
       (check-pred (tagged 'request-bid) (until connection (tagged 'request-bid)))
       (send connection '(leave-game here-host))
       (until connection (tagged 'game-aborted))
       (ws-close! connection))

     (test-case "of two matches of one player the newer one is restored"
       (save-row! 'old-room '((two-host . #f) (b . #t) (b . #t) (b . #t)))
       (sleep 1.1)
       (save-row! 'new-room '((two-host . #f) (b . #t) (b . #t) (b . #t)))
       (restore-live-matches!)
       (define connection (join 'two-host))
       (check-equal? (field (ask connection '(rejoin two-host) (tagged 'game-snapshot 'no-running-game))
                            'room)
                     'new-room)
       (check-equal? (length (load-live-matches)) 1)
       (send connection '(leave-game two-host))
       (until connection (tagged 'game-aborted))
       (ws-close! connection))

     (test-case "a match lost long ago stays lost"
       (save-row! 'ancient-room '((ancient-host . #f) (b . #t) (b . #t) (b . #t)))
       (load-live-matches) ; the row is written
       (define db (sqlite3-connect #:database test-db))
       (query-exec db "UPDATE live_matches SET updated_at = updated_at - 7 * 3600")
       (disconnect db)
       (restore-live-matches!)
       (check-equal? (load-live-matches) '())
       (define connection (join 'ancient-host))
       (check-equal? (ask connection '(rejoin ancient-host) (tagged 'game-snapshot 'no-running-game))
                     '(no-running-game))
       (ws-close! connection))

     ;; --- waking a paused match ---

     (test-case "a paused match whose bots can't come is still there for the next try"
       (save-row! 'wake-room '((wake-host . #f) (b . #t) (b . #t) (b . #t)) #:paused? #t)
       (restore-live-matches!)
       (define connection (join 'wake-host))
       (with-no-way-in
        (λ (_)
          ;; the connection ends, so the app comes back and asks again
          (send connection '(rejoin wake-host))
          (check-equal? (until connection (tagged 'no-running-game 'game-snapshot)) 'closed)))
       (define again (join 'wake-host))
       (check-equal? (ask again '(find-match wake-host)) '(error already-in-match))
       (define snapshot (ask again '(rejoin wake-host) (tagged 'game-snapshot 'no-running-game)))
       (check-equal? (field snapshot 'room) 'wake-room)
       (check-equal? (field snapshot 'hands-won) '((evens . 1) (odds . 3)))
       ;; and it isn't silent: the match can be heard
       (send again '(put-bid wake-host 16))
       (check-pred (tagged 'bid-placed) (until again (tagged 'bid-placed)))
       (send again '(leave-game wake-host))
       (until again (tagged 'game-aborted))
       (ws-close! again))

     (test-case "a paused match keeps its hands won when the database is gone"
       (save-row! 'kept-room '((kept-host . #f) (b . #t) (b . #t) (b . #t)) #:paused? #t)
       (restore-live-matches!)
       (storage-stop!)
       (define connection (join 'kept-host))
       (define snapshot (ask connection '(rejoin kept-host) (tagged 'game-snapshot 'no-running-game)))
       (storage-start! test-db)
       (check-equal? (field snapshot 'hands-won) '((evens . 1) (odds . 3)))
       (send connection '(leave-game kept-host))
       (until connection (tagged 'game-aborted))
       (ws-close! connection))

     (test-case "a page that reloads while its match wakes up gets it too"
       (save-row! 'reload-room '((reload-host . #f) (b . #t) (b . #t) (b . #t)) #:paused? #t)
       (restore-live-matches!)
       (define first-page (join 'reload-host))
       (send first-page '(rejoin reload-host))
       (ws-close! first-page)
       (define second-page (join 'reload-host))
       (check-equal? (field (ask second-page '(rejoin reload-host)
                                 (tagged 'game-snapshot 'no-running-game))
                            'room)
                     'reload-room)
       (send second-page '(put-bid reload-host 16))
       (check-pred (tagged 'bid-placed) (until second-page (tagged 'bid-placed)))
       (send second-page '(leave-game reload-host))
       (until second-page (tagged 'game-aborted))
       (ws-close! second-page))

     ;; --- Play online, when messages meet at a bad moment ---

     (test-case "a search that is asked for again as the match starts finds the match"
       (putenv "SEARCH-WAIT-ALONE" "30")
       (putenv "SEARCH-WAIT-RECENT" "30")
       (define connection (join 'again-player))
       (check-equal? (ask connection '(find-match again-player)) 'searching)
       ;; the clock runs out, but its thread has only just got the search lock
       ;; when the second message comes
       (define (inside name) (eval name (module->namespace server-path)))
       (call-with-semaphore
        (inside '*search-lock*)
        (λ ()
          (send connection '(find-match again-player))
          (sleep 0.5)
          ((inside 'launch-group!) (inside '*group*) #f)))
       (check-equal? (until connection answer?) '(error already-in-match))
       (check-false (inside '*group*) "nobody searches while they play")
       (send connection '(leave-game again-player))
       (until connection (tagged 'game-aborted))
       (ws-close! connection))

     (test-case "a cancel that comes after the group has formed doesn't call the match off"
       (define connection (join 'late-canceller))
       (define asked-again (begin (ask connection '(find-match late-canceller))
                                  (send connection '(find-match late-canceller))
                                  (until connection (tagged 'search-status 'error))))
       (check-pred (tagged 'search-status) asked-again "whoever asks again hears how it stands")
       (until connection answer?)
       (with-no-way-in
        (λ (way-in!)
          (define (word? m) (memq m '(match-starting not-searching search-cancelled)))
          (check-equal? (ask connection '(play-bots-now late-canceller) word?) 'match-starting)
          ;; the apps take search-cancelled to mean that no table is coming
          (check-equal? (ask connection '(cancel-search late-canceller) word?) 'not-searching)))
       (check-pred (tagged 'room-members) (until connection (tagged 'room-members)))
       (send connection '(leave-game late-canceller))
       (until connection (tagged 'game-aborted))
       (check-equal? (ask connection '(cancel-search late-canceller)) 'search-cancelled)
       (ws-close! connection))

     (test-case "whoever leaves an online match is free at once, and leaving twice costs nothing"
       (define leaver (join 'twice-leaver))
       (define other (join 'twice-other))
       (ask leaver '(find-match twice-leaver))
       (ask other '(find-match twice-other))
       (ask other '(play-bots-now twice-other))
       (until leaver (tagged 'request-bid))
       ;; back on the way out: there is no match to come back to
       (send leaver '(leave-game twice-leaver))
       (until leaver (tagged 'leaving))
       (check-equal? (ask leaver '(rejoin twice-leaver) (tagged 'no-running-game 'game-snapshot))
                     '(no-running-game))
       (with-no-way-in
        (λ (way-in!)
          (sleep 1.2) ; the bot for their seat is on its way
          (send leaver '(leave-game twice-leaver))
          (check-equal? (until leaver (λ (m) (or (eq? m 'not-in-a-game) ((tagged 'leaving) m))))
                        'not-in-a-game)
          (check-equal? (ask leaver '(find-match twice-leaver)) 'searching)))
       (check-pred (tagged 'seat-replaced) (until other (tagged 'seat-replaced 'game-aborted)))
       ;; and they keep their seat in the next match
       (ask leaver '(play-bots-now twice-leaver))
       (until leaver (tagged 'request-bid))
       (sleep 2)
       (check-pred (tagged 'game-snapshot)
                   (ask leaver '(rejoin twice-leaver) (tagged 'no-running-game 'game-snapshot)))
       (for ((c (list leaver other)) (who '(twice-leaver twice-other)))
         (send c `(leave-game ,who))
         (until c (tagged 'game-aborted))
         (ws-close! c))
       (putenv "SEARCH-WAIT-ALONE" "")
       (putenv "SEARCH-WAIT-RECENT" ""))

     ;; --- names ---

     (test-case "a name is shown as its player wrote it, and a rename keeps the seat"
       (define-values (meera jose ravi)
         (values (join-as "player-nam1@game.local" "മീര")
                 (join-as "jos-nam2@game.local" "  Jose\u0301 ")
                 (join "ravi-nam3@game.local")))
       (check-equal? (ask meera '(make-room "player-nam1@game.local" "മീര's table #n1")) 'room-created)
       (define-values (jose-heard ravi-heard)
         (apply values
                (for/list ((guest (list jose ravi)) (email '("jos-nam2@game.local" "ravi-nam3@game.local")))
                  (send guest `(join-room "മീര's table #n1" ,email))
                  (heard-by guest))))
       (define heard (heard-by meera))
       (check-equal? (names-in heard "jos-nam2@game.local") '("José"))
       ;; an app that gives no name goes by its email's
       (check-equal? (names-in heard "ravi-nam3@game.local") '("Ravi"))
       (check-equal? (names-in heard "player-nam1@game.local" #:own? #t) '("മീര"))
       ;; before the first message that needs it
       (check-true (< (index-where heard (tagged 'player-names))
                      (index-where heard (λ (m) (and ((tagged 'room-members) m)
                                                     (string-contains? (format "~s" m) "jos-"))))))
       (check-equal? (names-in jose-heard "player-nam1@game.local") '("മീര"))
       ;; an app that never sent set-name hears of none
       (check-not-false (findf (tagged 'room-members) ravi-heard))
       (check-false (findf (tagged 'player-names 'name-set) ravi-heard))
       ;; a rename: the name and nothing else
       (check-equal? (ask jose '(set-name "जोसे") (tagged 'name-set)) '(name-set "जोसे"))
       (define after (heard-by meera))
       (check-equal? (names-in after "jos-nam2@game.local") '("जोसे"))
       (check-equal? (length after) 1)
       (check-equal? (heard-by ravi) '())
       (for-each ws-close! (list meera jose ravi)))

     (test-case "names are made fit to show, and arrive with every character as itself"
       (define connection (join-as "player-fit1@game.local" "x"))
       (define family "👨‍👩‍👧‍👦")
       (for ((typed (list "അരുണ്‍" "ക്ഷേമ" "अनिल" "न्‍यू" "محمد علی" "می‌خواهم" "José" family "\U1FAE9"
                          "a \"b\" \\u0041"
                          "\u202Eevil\u2066 \u0007name" "" "   " "bot-7" "Server" "ＢＯＴ 3"
                          (string-append "a" (make-string 10000 #\u0302))
                          (make-string 5000 #\ക) (string-append* (make-list 30 family))))
             (shown (list "അരുണ്‍" "ക്ഷേമ" "अनिल" "न्‍यू" "محمد علی" "می‌خواهم" "José" family "\U1FAE9"
                          "a \"b\" \\u0041"
                          "evil name" "" "" "" "" "" #f
                          (make-string 20 #\ക) (string-append* (make-list 20 family)))))
         (send connection `(set-name ,typed))
         (define text
           (sync/timeout 5 (thread-result
                            (λ ()
                              (let loop ()
                                (define text (ws-recv connection))
                                (if (string-prefix? text "(name-set ") text (loop)))))))
         (define answer (cadr (read (open-input-string text))))
         (cond
           (shown
            (check-equal? answer shown)
            (check-equal? text (format "(name-set \"~a\")"
                                       (string-replace (string-replace shown "\\" "\\\\") "\"" "\\\""))))
           (else (check-true (<= 1 (string-length answer) 5)))))
       (for ((message '((set-name) (set-name asha) (set-name 7) (set-name ("a")))))
         (check-equal? (ask connection message) '(error invalid-message)))
       (ws-close! connection))

     (test-case "a rename during a match, and coming back under a new name, keep the player"
       (save-row! 'name-room '(("asha-ren1@game.local" . #f) (b . #t) ("birju-ren2@game.local" . #f) (b . #t)))
       (restore-live-matches!)
       (define key (make-string 32 #\r))
       (define asha (join-as "asha-ren1@game.local" "Asha" #:key key))
       (define birju (join-as "birju-ren2@game.local" "Birju"))
       (ask asha '(rejoin "asha-ren1@game.local") (tagged 'game-snapshot))
       (define before (field (ask birju '(rejoin "birju-ren2@game.local") (tagged 'game-snapshot)) 'members))
       (heard-by birju)
       (check-equal? (ask asha '(set-name "ആശ") (tagged 'name-set)) '(name-set "ആശ"))
       (check-equal? (names-in (heard-by birju) "asha-ren1@game.local") '("ആശ"))
       ;; her app starts again: the letters in front of the email follow her name
       (ws-close! asha)
       (define again (join-as "player-ren1@game.local" "ആശ" #:key key))
       (define snapshot (ask again '(rejoin "player-ren1@game.local") (tagged 'game-snapshot 'no-running-game)))
       (check-equal? (field snapshot 'room) 'name-room)
       (check-equal? (list-ref (field snapshot 'members) (field snapshot 'your-seat)) "player-ren1@game.local")
       ;; also when her app says again who she is
       (check-equal? (connect-user again "player-ren1@game.local" #:key key) 'user-reconnected)
       (check-equal? (field (ask again '(rejoin "player-ren1@game.local") (tagged 'game-snapshot 'error)) 'members)
                     (field snapshot 'members))
       ;; to the others she is who she was
       (check-equal? (field (ask birju '(rejoin "birju-ren2@game.local") (tagged 'game-snapshot)) 'members)
                     before)
       ;; and she can act
       (check-equal? (ask again '(turn-seen "player-ren1@game.local") (λ (m) (or (equal? m '(done)) (answer? m))))
                     '(done))
       (check-equal? (ask again '(turn-seen "asha-ren2@game.local")) '(error not-your-player))
       (send again '(leave-game "player-ren1@game.local"))
       (until again (tagged 'game-aborted) #:seconds 3)
       (send birju '(leave-game "birju-ren2@game.local"))
       (until birju (tagged 'game-aborted) #:seconds 3)
       (for-each ws-close! (list again birju)))

     (test-case "names survive a restart, for players who aren't back yet too"
       (ws-close! (join-as "player-res1@game.local" "മീര"))
       (storage-stop!)
       (storage-start! test-db)
       ;; a row as every version has written it
       (save-row! 'restart-room '(("player-res1@game.local" . #f) (b . #t) ("dev-res2@game.local" . #f) (b . #t)))
       (restore-live-matches!)
       (define dev (join-as "dev-res2@game.local" "Dev"))
       (send dev '(rejoin "dev-res2@game.local"))
       (check-equal? (names-in (heard-by dev) "player-res1@game.local") '("മീര"))
       (send dev '(leave-game "dev-res2@game.local"))
       (until dev (tagged 'game-aborted) #:seconds 3)
       (ws-close! dev))

     (test-case "a paused match is its player's under a new name too"
       (save-row! 'renamed-pause '(("asha-pau1@game.local" . #f) (b . #t) (b . #t) (b . #t)) #:paused? #t)
       (restore-live-matches!)
       (define asha (join-as "player-pau1@game.local" "ആശ"))
       (check-equal? (ask asha '(find-match "player-pau1@game.local")) '(error already-in-match))
       (check-equal? (field (ask asha '(rejoin "player-pau1@game.local") (tagged 'game-snapshot 'no-running-game))
                            'room)
                     'renamed-pause)
       (send asha '(leave-game "player-pau1@game.local"))
       (until asha (tagged 'game-aborted))
       (ws-close! asha))

     (test-case "a name in any script shows in the standings"
       (define meera (join-as "player-sta1@game.local" "മീര"))
       (record-match! 'st 500 1 'evens 2 0 '("player-sta1@game.local" "bot-1" "bot-2" "bot-3") #:target 2)
       (define board (ask meera '(get-standings "player-sta1@game.local" week) (tagged 'standings)))
       (define mine (findf (λ (row) (cdr (assq 'is-you row))) (field board 'rows)))
       (check-equal? (and mine (cdr (assq 'name mine))) "മീര")
       (check-equal? (cdr (assq 'name (field board 'you))) "മീര")
       (ws-close! meera))

     (test-case "the search tells names too, and only a connection's own player is renamed"
       (define key (make-string 32 #\s))
       (define one (join-as "player-sea1@game.local" "അരുണ്‍" #:key key))
       (define two (join-as "player-sea2@game.local" "محمد"))
       (send one '(find-match "player-sea1@game.local"))
       (send two '(find-match "player-sea2@game.local"))
       (check-equal? (names-in (heard-by two) "player-sea1@game.local") '("അരുണ്‍"))
       ;; another phone or tab of the same player takes over
       (define one-again (join-as "player-sea1@game.local" "Arun" #:key key))
       (check-equal? (ask one-again '(find-match "player-sea1@game.local")) '(error already-searching))
       (check-equal? (ask one '(set-name "Gone") (tagged 'error 'name-set)) '(error user-not-connected))
       (check-equal? (names-in (heard-by two) "player-sea1@game.local") '("Arun"))
       (send one-again '(cancel-search "player-sea1@game.local"))
       (send two '(cancel-search "player-sea2@game.local"))
       (for-each ws-close! (list one one-again two)))

     (test-case "a table's name in any script, and a link that spells it another way"
       (define host (join-as "jos-tab1@game.local" "José"))
       (define guest (join "asha-tab2@game.local"))
       (send host '(make-room "jos-tab1@game.local" "\u202EJose\u0301's  table #t1"))
       (check-equal? (until host (tagged 'table-name)) '(table-name "José's table #t1"))
       (for ((link '("José's table #t1" "Jose\u0301's table #t1" "\u202EJose\u0301's  table #t1")))
         (check-equal? (ask guest `(room-status ,link) (tagged 'room-status)) `(room-status ,link open 1 6)))
       (check-equal? (ask guest '(join-room "Jose\u0301's table #t1" "asha-tab2@game.local")) 'room-joined)
       (check-equal? (ask guest '(make-room "asha-tab2@game.local" "\u202E \u200D")) '(error invalid-message))
       (for-each ws-close! (list host guest)))

     (test-case "who is here, inviting them, and what waits for those who aren't"
       (define phones (make-channel)) ; what goes to Firebase: (list title data)
       (putenv "INVITE-SECONDS" "2")
       (putenv "INVITE-AGAIN-SECONDS" "0")
       (define ann (join-as "ann-pla1@game.local" "Ann"))
       (define ben (join-as "ben-pla2@game.local" "Ben"))
       (define cat (join-as "cat-pla3@game.local" "Cat"))
       (define old-app (join-as "old-pla4@game.local" "Oldie"))
       (define (count-of c n) (until c (λ (m) (equal? m `(players-online ,n)))))
       (define (people c)
         (for/hash ((p (field (ask c '(get-players) (tagged 'players)) 'players)))
           (values (cdr (assq 'name p)) p)))
       (define (public c name) (cdr (assq 'id (hash-ref (people c) name))))
       (define (status c name) (cdr (assq 'status (hash-ref (people c) name))))
       (define (invite c name) (last (ask c `(invite-player ,(public c name)) (tagged 'invite-result))))

       (define nobody (connect-to-ws))
       (check-equal? (ask nobody '(get-players)) '(error user-not-connected))
       (ws-close! nobody)
       (check-equal? (ask ann '(watch-players yes)) '(error invalid-message))

       (send ann '(watch-players #t))
       (check-equal? (count-of ann 0) '(players-online 0))
       (send ben '(watch-players #t))
       (check-equal? (count-of ann 1) '(players-online 1))
       (send cat '(watch-players #t))
       (check-equal? (count-of ann 2) '(players-online 2))
       (check-equal? (sort (hash-keys (people ann)) string<?) '("Ben" "Cat") "not the old app's player")
       (check-false (string-contains? (format "~s" (people ann)) "pla") "nobody's id")

       ;; a table first, then an invite, and a yes
       (check-equal? (invite ann "Ben") 'no-table)
       (check-equal? (ask ann '(make-room "ann-pla1@game.local" "Ann's table #p1" 2)) 'room-created)
       (check-equal? (status ben "Ann") 'available "alone at her table")
       (check-equal? (invite ann "Ben") 'sent)
       (define invited (until ben (tagged 'invited)))
       (check-equal? (map (λ (name) (field invited name)) '(name table seated target seconds))
                     '("Ann" "Ann's table #p1" 1 2 2))
       (check-equal? (ask ben '(join-room "Ann's table #p1" "ben-pla2@game.local")) 'room-joined)
       (check-equal? (last (until ann (tagged 'invite-answer))) 'accepted)
       (check-equal? (status cat "Ann") 'at-table)
       (check-false (hash-has-key? (people ann) "Ben") "he shows at her table, so not on the list too")
       (check-equal? (ask cat '(make-room "cat-pla3@game.local" "Cat's table #p2")) 'room-created)
       (check-equal? (invite cat "Ann") 'busy)

       ;; a no, which also stops the same one from asking again; and no answer
       (check-equal? (invite ann "Cat") 'sent)
       (define number (field (until cat (tagged 'invited)) 'invite))
       (send ben `(decline-invite ,number)) ; not Ben's to answer
       (send cat `(decline-invite ,number))
       (check-equal? (last (until ann (tagged 'invite-answer))) 'declined)
       (check-equal? (invite ann "Cat") 'wait)
       (check-equal? (invite ben "Cat") 'sent "a guest may invite too")
       (define unanswered (field (until cat (tagged 'invited)) 'invite))
       (check-equal? (until cat (tagged 'invite-over)) `(invite-over ,unanswered))
       (check-equal? (last (until ben (tagged 'invite-answer))) 'no-answer)
       ;; the table goes while the invite is up
       (check-equal? (invite ben "Cat") 'sent)
       (check-equal? (ask ann '(leave-room "Ann's table #p1" "ann-pla1@game.local")) 'room-left)
       (check-equal? (car (until cat (tagged 'invite-over))) 'invite-over)

       ;; someone who left is away, and is left an invite: on their phone, and in
       ;; the game when they open it
       (define key
         (let ((out (open-output-string)))
           (parameterize ((current-output-port out) (current-error-port (open-output-nowhere)))
             (system* (find-executable-path "openssl") "genpkey" "-algorithm" "RSA"))
           (get-output-string out)))
       (putenv "FCM_SERVICE_ACCOUNT"
               (jsexpr->string (hasheq 'project_id "p" 'client_email "e" 'private_key key)))
       (set-post! (λ (url headers body)
                    (cond
                      ((regexp-match? #rx"oauth2" url) (values 200 #"{\"access_token\": \"t\"}"))
                      (else
                       (define message (hash-ref (bytes->jsexpr body) 'message))
                       (thread (λ () (channel-put phones (list (hash-ref message 'token)
                                                               (hash-ref (hash-ref message 'notification) 'title)
                                                               (hash-ref message 'data)))))
                       (values 200 #"{}")))))
       ;; the hour there is noon, whatever it is here
       (define hour (quotient (remainder (current-seconds) 86400) 3600))
       (check-equal? (ask ben `(push-token "bens-phone" ,(* 60 (- 12 hour)) #t #f) (tagged 'done)) '(done))
       (ws-close! ben)
       (check-equal? (count-of ann 1) '(players-online 1))
       (check-equal? (status ann "Ben") 'away)
       (check-equal? (ask ann '(make-room "ann-pla1@game.local" "Ann's table #p3" 2)) 'room-created)
       (check-equal? (invite ann "Ben") 'away)
       (define (leave c name) (last (ask c `(leave-invite ,(public c name)) (tagged 'invite-result))))
       (check-equal? (leave ann "Ben") 'left)
       (check-equal? (sync/timeout 10 phones)
                     (list "bens-phone" "Ann wants to play 28" (hasheq 'kind "invite" 'table "Ann's table #p3")))
       (check-equal? (leave ann "Ben") 'already)
       (define ben-again (join-as "ben-pla2@game.local" "Ben"))
       (send ben-again '(watch-players #t))
       (define left (cadr (until ben-again (tagged 'left-invites))))
       (check-equal? (map (λ (i) (cdr (assq 'name i))) left) '("Ann"))
       (send ben-again `(seen-left-invite ,(cdr (assq 'id (car left)))))
       (send ben-again '(watch-players #f)) ; to the back, and to the front
       (send ben-again '(watch-players #t))
       (check-equal? (until ben-again (tagged 'left-invites) #:seconds 1.5) 'nothing "shown once")

       ;; hidden from everyone, and blocked for one
       (check-equal? (ask cat '(list-me #f) (tagged 'listed)) '(listed #f))
       (check-equal? (hash-keys (people ann)) '("Ben"))
       (check-equal? (invite cat "Ann") 'hidden)
       (check-equal? (ask cat '(list-me #t) (tagged 'listed)) '(listed #t))
       (define ann-to-ben (public ben-again "Ann"))
       (check-equal? (ask ben-again `(block-player ,ann-to-ben) (tagged 'player-blocked))
                     `(player-blocked ,ann-to-ben))
       (check-equal? (hash-keys (people ann)) '("Cat"))
       (check-equal? (hash-keys (people ben-again)) '("Cat"))
       (check-equal? (last (ask ben-again `(invite-player ,ann-to-ben) (tagged 'invite-result))) 'gone)

       ;; somebody at one's own table is blocked by the address they have there
       (check-equal? (hash-keys (people cat)) '("Ann" "Ben"))
       (check-equal? (ask cat '(leave-room "Cat's table #p2" "cat-pla3@game.local")) 'room-left)
       (check-equal? (ask cat '(join-room "Ann's table #p3" "cat-pla3@game.local")) 'room-joined)
       (define cat-there (public-email "cat-pla3@game.local"))
       (check-equal? (ask ann `(block-player ,cat-there) (tagged 'player-blocked)) `(player-blocked ,cat-there))
       (check-equal? (hash-keys (people cat)) '("Ben"))

       (define counts (invite-counts))
       (check-equal? (map (λ (what) (hash-ref counts what 0)) '(sent accepted declined left pushed)) '(4 1 1 1 1))
       (putenv "FCM_SERVICE_ACCOUNT" "")
       (set-post! #f)
       (for-each ws-close! (list ann ben-again cat old-app)))

     (test-case "names stay out of the logs"
       (define logged (get-output-string log))
       (for ((name '("bens-phone" "Ann" "Ben" "മീര" "ആശ" "José" "Asha" "asha-" "जोसे" "محمد" "Arun" "table #")))
         (check-false (string-contains? logged name) name)))

     (stop))

   (begin (storage-stop!)
          (delete-file test-db))))

(exit (run-tests server-tests))
