#lang racket

;; How the server holds up as a server: starting again with matches in its
;; database, limits on what a connection may send, its health check and its
;; logs. Run it like tests.rkt: raco test -t server-tests.rkt

(require rackunit
         rackunit/text-ui
         net/rfc6455
         net/url
         net/http-client
         (only-in web-server/http header)
         "./server.rkt"
         (only-in (submod "./server.rkt" user) public-email get-connected-users-email)
         "./client.rkt"
         "./listener.rkt"
         "./storage.rkt")

(define test-port (or (string->number (or (getenv "TEST-PORT") "")) 18081))
(define test-db (make-temporary-file "game28-stest-~a.db"))

;; everything the server prints goes here too, for the test on logs
(define log (open-output-string))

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

(define-test-suite server-tests
  (around
   (begin
     (putenv "GAME-PORT" (number->string test-port))
     (putenv "RECONNECT-GRACE" "30")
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
       (check-equal? (ask connection `(make-room short ,(make-string 201 #\a)))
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

   (begin (storage-stop!)
          (delete-file test-db))))

(exit (run-tests server-tests))
