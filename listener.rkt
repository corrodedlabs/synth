#lang racket/base

;; The door of the server: takes WebSocket connections, and answers the health
;; check at /health. A connection may send only so much, so that nobody can use
;; up the machine's memory or keep it busy.
;;
;; The rfc6455 package reads a frame of any length into memory and has no
;; setting for it, so the limits sit in front of it, on the port it reads from.
;; This uses two modules inside the package, which is why the Dockerfile and CI
;; pin its version.

(require racket/async-channel
         net/url
         web-server/web-server
         web-server/dispatchers/dispatch
         web-server/http
         web-server/http/response
         web-server/private/connection-manager
         (only-in net/rfc6455/rfc6455/dispatcher make-rfc6455-dispatcher))

(provide listen!
         unlimited-rate!
         +message-limit+
         +burst+
         +per-second+
         ;; for tests
         limited-port)

;; The most bytes in one message. The longest one an app sends is a diagnostics
;; report: 16384 characters (storage.rkt), written with its quotes escaped.
(define +message-limit+ (* 64 1024))

;; A connection may send +burst+ messages at once, and +per-second+ over time;
;; past that it is read more slowly. A player sends a few a second at the very
;; most, by tapping emotes as fast as the app allows.
(define +burst+ 200)
(define +per-second+ 20)

;; web-socket connection -> the box that says whether its rate is limited
(define *rate-limited* (make-weak-hasheq))

;; for the server's own bots, which answer as fast as they are asked
(define (unlimited-rate! connection)
  (define limited? (hash-ref *rate-limited* connection #f))
  (when limited? (set-box! limited? #f)))

;; Starts serving, and returns once the port is open: the procedure it returns
;; stops it. handler: (connection state) -> any, on the connection's own thread.
;; health: () -> #f when all is well, or what is wrong.
(define (listen! handler #:port port #:health health)
  (define opened (make-async-channel))
  (define stop
    (serve #:port port
           #:confirmation-channel opened
           #:dispatch
           (λ (connection request)
             (cond
               ((equal? (map path/param-path (url-path (request-uri request)))
                        '("health"))
                (answer-health connection request health))
               (else (open-web-socket connection request handler))))))
  (define result (async-channel-get opened))
  (when (exn? result) (raise result))
  stop)

(define (answer-health connection request health)
  (define problem (health))
  (answer connection request
          (if problem 503 200) (if problem #"Unhealthy" #"OK") (or problem "ok")))

(define (answer connection request code message body)
  (output-response/method
   connection
   (response/full code message (current-seconds) #"text/plain; charset=utf-8" '()
                  (list (string->bytes/utf-8 body)))
   (request-method request)))

(define (open-web-socket connection request handler)
  (define limited? (box #t))
  (define guarded
    (make-connection (connection-id connection)
                     (connection-timer connection)
                     (limited-port (connection-i-port connection) limited?)
                     (connection-o-port connection)
                     (connection-custodian connection)
                     (connection-close? connection)))
  (with-handlers ((exn:dispatcher?
                   (λ (_) (answer connection request
                                  400 #"Bad WebSocket request" ""))))
    ((make-rfc6455-dispatcher
      (λ (web-socket state)
        (hash-set! *rate-limited* web-socket limited?)
        (handler web-socket state)))
     guarded request)))

;; The same port, for a reader of WebSocket frames: it follows where each frame
;; begins and how long it says it is, raises an error for a message over the
;; limit before any of it is read, and waits when frames come too fast.
(define (limited-port in (limited? (box #t))
                      #:message-limit (message-limit +message-limit+)
                      #:burst (burst +burst+)
                      #:per-second (per-second +per-second+))
  (define header (make-bytes 14)) ; the longest a header can be
  (define header-read 0)
  (define payload-left 0)         ; of the frame being read
  (define message-size 0)         ; so far, over the frames it came in
  (define allowance burst)        ; frames that may still come at once
  (define counted-at (current-inexact-milliseconds))

  ;; bytes in the header, from what has been read of it
  (define (header-length)
    (cond
      ((< header-read 2) 2)
      (else
       (define second-byte (bytes-ref header 1))
       (+ 2
          (case (bitwise-and second-byte 127) ((126) 2) ((127) 8) (else 0))
          (if (bitwise-bit-set? second-byte 7) 4 0)))))

  (define (payload-length)
    (define short (bitwise-and (bytes-ref header 1) 127))
    (case short
      ((126) (integer-bytes->integer header #f #t 2 4))
      ((127) (integer-bytes->integer header #f #t 2 10))
      (else short)))

  (define (frame-begins!)
    (define first-byte (bytes-ref header 0))
    (define control? (bitwise-bit-set? first-byte 3)) ; close, ping or pong
    (set! payload-left (payload-length))
    (set! allowance (sub1 allowance))
    (cond
      (control? (when (> payload-left 125) (too-long)))
      (else
       (set! message-size (+ message-size payload-left))
       (when (> message-size message-limit) (too-long))
       (when (bitwise-bit-set? first-byte 7) (set! message-size 0)))))

  (define (too-long)
    (raise (exn:fail "a message over the limit" (current-continuation-marks))))

  (define (follow! bytes count)
    (let loop ((at 0))
      (when (< at count)
        (cond
          ((positive? payload-left)
           (define skipped (min payload-left (- count at)))
           (set! payload-left (- payload-left skipped))
           (loop (+ at skipped)))
          (else
           (bytes-set! header header-read (bytes-ref bytes at))
           (set! header-read (add1 header-read))
           (when (= header-read (header-length))
             (set! header-read 0)
             (frame-begins!))
           (loop (add1 at)))))))

  ;; #f, or the time (current-inexact-milliseconds) to read on from
  (define (resume-at)
    (define now (current-inexact-milliseconds))
    (set! allowance (min burst (+ allowance (* per-second (/ (- now counted-at) 1000)))))
    (set! counted-at now)
    (and (unbox limited?)
         (negative? allowance)
         (+ now (* 1000 (/ (- allowance) per-second)))))

  (define (nothing-yet evt) (wrap-evt evt (λ (_) 0)))

  (make-input-port
   'web-socket
   (λ (bytes)
     (define later (resume-at))
     (cond
       (later (nothing-yet (alarm-evt later)))
       (else
        (define count (read-bytes-avail!* bytes in))
        (cond
          ((eof-object? count) count)
          ((zero? count) (nothing-yet in))
          (else (follow! bytes count)
                count)))))
   #f
   (λ () (close-input-port in))))

(module+ test
  (require rackunit
           racket/port)

  (define (frame opcode payload #:final? (final? #t))
    (define size (bytes-length payload))
    (bytes-append (bytes (bitwise-ior (if final? 128 0) opcode))
                  (cond ((< size 126) (bytes (bitwise-ior 128 size)))
                        ((< size 65536) (bytes-append (bytes (bitwise-ior 128 126))
                                                      (integer->integer-bytes size 2 #f #t)))
                        (else (bytes-append (bytes (bitwise-ior 128 127))
                                            (integer->integer-bytes size 8 #f #t))))
                  #"mask"
                  payload))
  (define (through bytes . options)
    (port->bytes (apply limited-port (open-input-bytes bytes) options)))
  (define (text size) (frame 1 (make-bytes size 120)))
  (define too-long? #rx"over the limit")

  (test-case "messages up to the limit pass untouched, however they are cut up"
    (define sent (bytes-append (text 0) (text 125) (text 126) (text +message-limit+)
                               (frame 9 #"ping") (text 7)))
    (check-equal? (through sent) sent)
    (define-values (in out) (make-pipe))
    (define slow (limited-port in))
    (thread (λ () (for ((byte sent)) (write-byte byte out)) (close-output-port out)))
    (check-equal? (port->bytes slow) sent))

  (test-case "a message over the limit is refused before it is read"
    (check-exn too-long? (λ () (through (text (add1 +message-limit+)))))
    ;; the length alone is enough: none of these bytes has come
    (check-exn too-long?
               (λ () (through (bytes-append (bytes 129 255)
                                            (integer->integer-bytes (expt 2 40) 8 #f #t)
                                            #"mask")))))

  (test-case "nor may it come in pieces, or as a ping"
    (define half (make-bytes (add1 (quotient +message-limit+ 2)) 120))
    (check-exn too-long? (λ () (through (bytes-append (frame 1 half #:final? #f)
                                                      (frame 9 #"")
                                                      (frame 0 half)))))
    (check-exn too-long? (λ () (through (frame 9 (make-bytes 126))))))

  (test-case "too many too fast are read more slowly, and all arrive"
    (define sent (apply bytes-append (for/list ((_ 30)) (text 3))))
    (define (seconds-for limited?)
      (define start (current-inexact-milliseconds))
      (define-values (in out) (make-pipe))
      (define port (limited-port in limited? #:burst 10 #:per-second 20))
      (thread (λ ()
                (for ((n 30)) (write-bytes (text 3) out) (sleep 0.001))
                (close-output-port out)))
      (check-equal? (port->bytes port) sent)
      (/ (- (current-inexact-milliseconds) start) 1000))
    (check-true (> (seconds-for (box #t)) 0.7))
    (check-true (< (seconds-for (box #f)) 0.5))))
