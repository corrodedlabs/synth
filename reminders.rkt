#lang racket/base

;; Reminders to many players at once: "No 28 this weekend?". Who gets one, and
;; who is left alone, is decided in storage.rkt (take-reminders!); push.rkt
;; sends them. There is no way to any of this from the internet: it listens on
;; a port of its own, which fly.toml doesn't make public, and notify.sh reaches
;; it through fly's private network.

(require json
         net/url
         racket/async-channel
         racket/list
         racket/match
         racket/string
         web-server/web-server
         web-server/http
         web-server/http/response
         "./push.rkt"
         "./storage.rkt")

(provide start-reminders!
         weekend-round!
         answer-owner)

(define +weekend-title+ "No 28 this weekend?")
(define +weekend-body+ "There's still time for a hand or two.")
(define +round-seconds+ 300)

(define +groups+ '(all active-7 lapsed-7-30 not-this-weekend))

(define (send! group title body here #:at (now (current-seconds)))
  (define-values (phones counts) (take-reminders! group title here #:take? #t #:at now))
  (for ((token phones))
    (remind! token title body #:gone (λ () (forget-push-token! token))))
  counts)

(define (weekend-on?) (equal? "on" (setting "weekend-reminder" "off")))

;; The one that goes by itself, on Sunday evening where each player is. Off
;; until the owner turns it on.
(define (weekend-round! here #:at (now (current-seconds)))
  (when (and (push-on?) (weekend-on?))
    (define sent (hash-ref (send! 'sunday-evening +weekend-title+ +weekend-body+ here #:at now) 'send 0))
    (when (positive? sent) (displayln (format "weekend reminder: ~a players" sent)))))

;; port: where the owner's requests come in, or #f. here: () -> the ids of the
;; players who are in the game.
(define (start-reminders! port here)
  (thread
   (λ ()
     (let loop ()
       (with-handlers ((exn:fail? (λ (_) (displayln "the weekend reminder failed"))))
         (forget-old-reminders!)
         (weekend-round! (here)))
       (sleep +round-seconds+)
       (loop))))
  (when port
    (define opened (make-async-channel))
    (serve #:port port
           #:confirmation-channel opened
           #:dispatch
           (λ (connection request)
             (output-response/method connection (owner-response request here) (request-method request))))
    (define result (async-channel-get opened))
    (when (exn? result) (raise result))))

(define (owner-response request here)
  (define-values (code answer)
    (with-handlers ((exn:fail? (λ (_) (values 400 (hasheq 'error "that isn't a request")))))
      ;; a web page can't send this type to another address without asking, so none can use the way notify.sh opens
      (match (headers-assq* #"content-type" (request-headers/raw request))
        ((header _ #"application/json")
         (define asked (bytes->jsexpr (or (request-post-data/raw request) #"")))
         (values 200 (answer-owner asked (here))))
        (_ (values 415 (hasheq 'error "send JSON"))))))
  (response/full code #"OK" (current-seconds) #"application/json" '() (list (jsexpr->bytes answer) #"\n")))

(define (answer-owner asked here #:at (now (current-seconds)))
  (define (text name most)
    (define value (string-trim (hash-ref asked name "")))
    (and (<= 1 (string-length value) most) value))
  (define (problem words) (hasheq 'error words))
  (match (hash-ref asked 'do #f)
    ((and what (or "count" "send"))
     (define to (hash-ref asked 'to ""))
     (define group
       (match to
         ((pregexp #px"^name:(.+)$" (list _ name)) name)
         (_ (findf (λ (g) (equal? (symbol->string g) to)) +groups+))))
     (define title (text 'title 50))
     (define body (text 'body 150))
     (define-values (_ counts) (if group (take-reminders! group "" here #:at now) (values '() (hasheq))))
     (cond
       ((not group) (problem (format "no such group. There are: ~a, name:<a player's name>"
                                     (string-join (map symbol->string +groups+) ", "))))
       ((not (and title body)) (problem "a title of up to 50 characters, and a body of up to 150"))
       ((and (string? group) (> (hash-ref counts 'send 0) 1)) (problem "more than one player goes by that name"))
       ((equal? what "count") (hasheq 'would-get-it (hash-ref counts 'send 0) 'held-back (hash-remove counts 'send)))
       ((not (push-on?)) (problem "notifications are off: the server has no FCM_SERVICE_ACCOUNT"))
       (else
        (define sent (send! group title body here #:at now))
        (hasheq 'sent (hash-ref sent 'send 0) 'held-back (hash-remove sent 'send)))))
    ("weekend-on" (set-setting! "weekend-reminder" "on") (hasheq 'weekend "on"))
    ("weekend-off" (set-setting! "weekend-reminder" "off") (hasheq 'weekend "off"))
    ("stop"
     (set-setting! "weekend-reminder" "off")
     (hasheq 'weekend "off" 'not-sent (drop-reminders!)))
    ("results"
     (hasheq 'weekend (if (weekend-on?) "on" "off")
             'last-30-days (for/list ((row (reminder-results)))
                             (match-define (list day title sent back) row)
                             (hasheq 'day day 'title title 'sent sent 'opened-within-a-day back))))
    (_ (problem "do: count, send, weekend-on, weekend-off, stop or results"))))

(module+ test
  (require rackunit racket/file racket/port racket/system)
  (define (ask . fields) (answer-owner (apply hasheq fields) '() #:at noon))
  (define noon (+ 1798761600 (* 2 86400) (* 18 3600))) ; a Sunday, 18:00 UTC
  (define calls (make-async-channel))
  (putenv "FCM_SERVICE_ACCOUNT" "")
  (storage-start! (make-temporary-file "reminders-~a.db"))
  (for ((id '("ann1" "ben2")) (name '("Ann" "Ben")))
    (save-player-name! id name)
    (save-push-token! id (string-append id "-phone") 0 #:reminders? #t))
  (record-hand! 0 #t '("ann-ann1@game.local" "bot-1" "bot-2" "bot-3") #:at (- noon (* 5 86400)))

  (test-case "counting sends nothing, and a mistake says what is wrong"
    (check-equal? (hash-ref (ask 'do "count" 'to "all" 'title "t" 'body "b") 'would-get-it) 2)
    (check-equal? (hash-ref (ask 'do "count" 'to "all" 'title "t" 'body "b") 'would-get-it) 2)
    (for ((wrong (list (ask 'do "send" 'to "everybody" 'title "t" 'body "b")
                       (ask 'do "send" 'to "all" 'title "" 'body "b")
                       (ask 'do "send" 'to "all" 'title (make-string 51 #\x) 'body "b")
                       (ask 'do "send" 'to "all" 'title "t" 'body "b") ; no key
                       (ask 'do "dance"))))
      (check-true (hash-has-key? wrong 'error))))

  (test-case "the weekend one: off at first, once to each, and only who hasn't played"
    (define key (let ((out (open-output-string)))
                  (parameterize ((current-output-port out) (current-error-port (open-output-nowhere)))
                    (system* (find-executable-path "openssl") "genpkey" "-algorithm" "RSA"))
                  (get-output-string out)))
    (putenv "FCM_SERVICE_ACCOUNT" (jsexpr->string (hasheq 'project_id "p" 'client_email "e" 'private_key key)))
    (set-post! (λ (url headers body)
                 (if (regexp-match? #rx"oauth2" url)
                     (values 200 #"{\"access_token\": \"t\"}")
                     (let ((message (hash-ref (bytes->jsexpr body) 'message)))
                       (async-channel-put calls (list (hash-ref message 'token)
                                                      (hash-ref (hash-ref (hash-ref message 'android) 'notification) 'channel_id)))
                       (values 200 #"{}")))))
    (weekend-round! '() #:at noon)
    (check-equal? (ask 'do "weekend-on") (hasheq 'weekend "on"))
    (weekend-round! '() #:at noon)
    (weekend-round! '() #:at (+ noon 300))
    (check-equal? (sync/timeout 10 calls) '("ann1-phone" "reminders"))
    (check-false (sync/timeout 0.5 calls))
    (check-equal? (hash-ref (ask 'do "send" 'to "all" 'title "Game night" 'body "9 pm") 'sent) 1)
    (check-equal? (car (sync/timeout 10 calls)) "ben2-phone")
    (check-equal? (hash-ref (ask 'do "send" 'to "name:Ann" 'title "t" 'body "b") 'sent) 1)
    (check-equal? (car (sync/timeout 10 calls)) "ann1-phone")
    (check-equal? (hash-ref (ask 'do "stop") 'weekend) "off")
    (check-equal? (length (hash-ref (ask 'do "results") 'last-30-days)) 3))

  (test-case "the way in takes JSON only"
    (define port 18097)
    (start-reminders! port (λ () '()))
    (define (post type)
      (define in (post-impure-port (string->url (format "http://127.0.0.1:~a/" port))
                                   #"{\"do\": \"results\"}" (list (string-append "Content-Type: " type))))
      (begin0 (read-line in) (close-input-port in)))
    (check-regexp-match #rx" 200 " (post "application/json"))
    (check-regexp-match #rx" 415 " (post "text/plain")))
  (set-post! #f))
