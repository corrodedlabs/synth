#lang racket/base

;; Notifications to phones, through Firebase Cloud Messaging. Off until the
;; server has FCM_SERVICE_ACCOUNT: the text of the key file that the Firebase
;; console makes (Project settings, Service accounts). It is a secret.
;;
;; One thread sends them, one after the other, so nobody who asks for one waits.

(require json
         net/base64
         net/http-client
         net/url
         net/uri-codec
         racket/async-channel
         racket/file
         racket/match
         racket/port
         racket/string
         racket/system)

(provide push-on?
         push!
         remind!
         drop-reminders!
         ;; for tests
         set-post!
         sign-in-text)

;; the key file's fields, or #f. Read again each time, so that tests can set it.
(define (account)
  (define text (getenv "FCM_SERVICE_ACCOUNT"))
  (define fields
    (and text (with-handlers ((exn:fail? (λ (_) #f))) (string->jsexpr text))))
  (and (hash? fields)
       (for/and ((name '(project_id client_email private_key)))
         (string? (hash-ref fields name #f)))
       fields))

(define (push-on?) (and (account) #t))

;; --- signing in: a request signed with the key, for a token that lasts an hour

(define (base64url bytes)
  (string-trim (string-replace (string-replace (bytes->string/latin-1 (base64-encode bytes #"")) "+" "-")
                               "/" "_")
               "=" #:left? #f #:repeat? #t))

;; Racket has no RSA signing of its own. The key goes through a file only this
;; user can read, which is gone at once.
(define (rsa-sign text private-key)
  (define openssl (or (find-executable-path "openssl") (error "openssl isn't installed")))
  (define key-file (make-temporary-file "push-~a"))
  (dynamic-wind
   void
   (λ ()
     (file-or-directory-permissions key-file #o600)
     (call-with-output-file key-file #:exists 'truncate (λ (out) (write-string private-key out)))
     (define out (open-output-bytes))
     (define signed?
       (parameterize ((current-output-port out)
                      (current-error-port (open-output-nowhere))
                      (current-input-port (open-input-string text)))
         (system* openssl "dgst" "-sha256" "-sign" key-file)))
     (unless signed? (error "the key can't sign"))
     (get-output-bytes out))
   (λ () (delete-file key-file))))

(define +sign-in-url+ "https://oauth2.googleapis.com/token")

(define (sign-in-text fields now)
  (define (part js) (base64url (jsexpr->bytes js)))
  (define text
    (string-append (part (hasheq 'alg "RS256" 'typ "JWT"))
                   "."
                   (part (hasheq 'iss (hash-ref fields 'client_email)
                                 'scope "https://www.googleapis.com/auth/firebase.messaging"
                                 'aud +sign-in-url+
                                 'iat now
                                 'exp (+ now 3600)))))
  (string-append text "." (base64url (rsa-sign text (hash-ref fields 'private_key)))))

(define *token* #f) ; (list token until account); only the sending thread uses it

(define (access-token fields)
  (define now (current-seconds))
  (match *token*
    ((list token until (== fields)) #:when (< now until) token)
    (_
     (define-values (status answer)
       (*post* +sign-in-url+ '("Content-Type: application/x-www-form-urlencoded")
               (string->bytes/utf-8
                (alist->form-urlencoded
                 `((grant_type . "urn:ietf:params:oauth:grant-type:jwt-bearer")
                   (assertion . ,(sign-in-text fields now)))))))
     (unless (= status 200) (error (format "signing in was refused (~a)" status)))
     (define token (hash-ref (bytes->jsexpr answer) 'access_token))
     (set! *token* (list token (+ now 3000) fields))
     token)))

;; --- sending

;; (url headers body) -> status and body
(define (post-for-real address headers body)
  (define u (string->url address))
  (define-values (status _ in)
    (http-sendrecv (url-host u) (url->string (struct-copy url u (scheme #f) (host #f)))
                   #:ssl? #t #:method "POST" #:headers headers #:data body))
  (define answer (port->bytes in))
  (close-input-port in)
  (values (string->number (cadr (string-split (bytes->string/latin-1 status)))) answer))

(define *post* post-for-real)
(define (set-post! post)
  (set! *token* #f)
  (set! *post* (or post post-for-real)))

(define +patience+ 20)     ; seconds for one notification
(define +most-waiting+ 200) ; past this new ones are dropped

(define waiting (make-async-channel +most-waiting+))
;; the thread belongs to the program, not to the connection that asks first
(define home (current-custodian))
(define *sender* #f)
(define sender-lock (make-semaphore 1))

(struct job (token title body data gone reminder?))

;; reminders go to many at once, so they wait here, and every invite goes first
(define later (make-async-channel))

;; Returns at once. data: symbol -> string, for the app that opens. gone: called
;; when the phone doesn't take notifications from this app any more.
(define (push! token title body #:data (data (hasheq)) #:gone (gone void))
  (when (push-on?)
    (start-sender!)
    ;; an async channel that is full would make its sender wait
    (unless (sync/timeout 0 (async-channel-put-evt waiting (job token title body data gone #f)))
      (displayln "too many notifications waiting: one dropped"))
    (void)))

;; The same for a reminder (reminders.rkt), which waits its turn.
(define (remind! token title body #:gone (gone void))
  (when (push-on?)
    (start-sender!)
    (async-channel-put later (job token title body (hasheq 'kind "reminder") gone #t))))

;; those that haven't gone yet never will; how many
(define (drop-reminders!)
  (let loop ((n 0))
    (if (async-channel-try-get later) (loop (add1 n)) n)))

(define (start-sender!)
  (call-with-semaphore
   sender-lock
   (λ ()
     (unless (and *sender* (thread-running? *sender*))
       (set! *sender* (parameterize ((current-custodian home)) (thread send-all)))))))

(define (send-all)
  (define next (or (async-channel-try-get waiting) (sync waiting later)))
  ;; never what was in it, nor whose it was
  (define (problem text) (displayln (format "notification not sent: ~a" text)))
  (define sending
    (thread (λ ()
              (with-handlers ((exn:fail? (λ (e) (problem (car (string-split (exn-message e) "\n" #:trim? #f))))))
                (send-one next problem)))))
  (unless (sync/timeout +patience+ sending)
    (kill-thread sending)
    (problem "no answer"))
  (send-all))

(define (send-one next problem)
  (define fields (account))
  (when fields
    (define-values (status answer)
      (*post* (format "https://fcm.googleapis.com/v1/projects/~a/messages:send" (hash-ref fields 'project_id))
              (list "Content-Type: application/json"
                    (string-append "Authorization: Bearer " (access-token fields)))
              (jsexpr->bytes
               (hasheq 'message
                       (hasheq 'token (job-token next)
                               'notification (hasheq 'title (job-title next) 'body (job-body next))
                               'data (job-data next)
                               ;; the channels are the app's (InvitePush.kt). Later than the ttl it's no use
                               'android (if (job-reminder? next)
                                            (hasheq 'priority "NORMAL"
                                                    'ttl "7200s"
                                                    'notification (hasheq 'channel_id "reminders"))
                                            (hasheq 'priority "HIGH"
                                                    'ttl "21600s"
                                                    'notification (hasheq 'channel_id "invites"))))))))
    (cond
      ((= status 200) (void))
      ;; the app was removed, or the token replaced
      ((and (= status 404) (regexp-match? #rx"UNREGISTERED" answer)) ((job-gone next)))
      (else
       (when (= status 401) (set! *token* #f))
       (problem (format "the answer was ~a" status))))))

(module+ test
  (require rackunit)

  (define (openssl . arguments)
    (parameterize ((current-error-port (open-output-nowhere)))
      (apply system* (find-executable-path "openssl") arguments)))
  (define folder (make-temporary-file "push-test-~a" 'directory))
  (define private-file (build-path folder "private.pem"))
  (define public-file (build-path folder "public.pem"))
  (check-true (openssl "genpkey" "-algorithm" "RSA" "-pkeyopt" "rsa_keygen_bits:2048" "-out" private-file))
  (check-true (openssl "pkey" "-in" private-file "-pubout" "-out" public-file))
  (define fields
    (hasheq 'project_id "test-project" 'client_email "push@test-project.example"
            'private_key (file->string private-file)))

  (define (from-base64url text)
    (base64-decode (string->bytes/latin-1 (string-replace (string-replace text "-" "+") "_" "/"))))

  (test-case "off without a key, or with something that isn't one"
    (putenv "FCM_SERVICE_ACCOUNT" "")
    (check-false (push-on?))
    (putenv "FCM_SERVICE_ACCOUNT" "{\"project_id\": 3}")
    (check-false (push-on?))
    (check-equal? (push! "phone" "a" "b") (void)))

  (test-case "the request to sign in is one Google can check"
    (match-define (list header claims signature) (string-split (sign-in-text fields 1000) "."))
    (check-equal? (hash-ref (bytes->jsexpr (from-base64url header)) 'alg) "RS256")
    (check-equal? (hash-ref (bytes->jsexpr (from-base64url claims)) 'exp) 4600)
    (define signature-file (build-path folder "signature"))
    (define text-file (build-path folder "text"))
    (display-to-file (from-base64url signature) signature-file)
    (display-to-file (string-append header "." claims) text-file)
    (check-true (parameterize ((current-output-port (open-output-nowhere)))
                  (openssl "dgst" "-sha256" "-verify" public-file "-signature" signature-file text-file))))

  (test-case "signs in once, sends each, and hears that a phone has gone"
    (define calls (make-async-channel))
    (define gone (make-async-channel))
    (putenv "FCM_SERVICE_ACCOUNT" (jsexpr->string fields))
    (set-post! (λ (url headers body)
                 (async-channel-put calls (list url headers body))
                 (cond
                   ((regexp-match? #rx"oauth2" url) (values 200 #"{\"access_token\": \"let-me-in\"}"))
                   ((regexp-match? #rx"old-phone" body)
                    (values 404 #"{\"error\": {\"details\": [{\"errorCode\": \"UNREGISTERED\"}]}}"))
                   ((regexp-match? #rx"broken" body) (error "the line is down"))
                   (else (values 200 #"{}")))))
    (push! "broken" "t" "b")
    (push! "phone" "Rohan" "wants to play" #:data (hasheq 'kind "invite") #:gone (λ () (async-channel-put gone 'phone)))
    (push! "old-phone" "t" "b" #:gone (λ () (async-channel-put gone 'old-phone)))
    (define (next) (or (sync/timeout 10 calls) (error "no call")))
    (check-regexp-match #rx"oauth2" (car (next)))
    (check-true (regexp-match? #rx"broken" (caddr (next))))
    (define sent (next))
    (check-equal? (car sent) "https://fcm.googleapis.com/v1/projects/test-project/messages:send")
    (check-not-false (member "Authorization: Bearer let-me-in" (cadr sent)))
    (define message (hash-ref (bytes->jsexpr (caddr sent)) 'message))
    (check-equal? (hash-ref message 'token) "phone")
    (check-equal? (hash-ref (hash-ref message 'notification) 'title) "Rohan")
    (check-equal? (hash-ref (hash-ref message 'data) 'kind) "invite")
    (check-equal? (sync/timeout 10 gone) 'old-phone)
    (check-false (sync/timeout 0 gone)))

  (delete-directory/files folder))
