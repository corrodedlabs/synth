#lang racket

(require net/rfc6455)

(require racket/async-channel)
(require racket/cmdline)
(require (only-in web-server/http headers-assq* header-value))

(provide start-service
         start-and-restore!
         health-seconds
         restore-live-matches!
         ;; for tests
         address-key
         allow-unproven-id?
         +unproven-ids+
         +unproven-window+)

(define port 8081)
(define idle-timeout #f)
(command-line #:once-each
              ["--timeout" SECONDS "Set per-connection idle timeout"
                           (set! idle-timeout (string->number SECONDS))]
              ["--port" PORT "Set service port"
                        (set! port (string->number PORT))
                        ;; bots in client.rkt dial back into this server
                        (putenv "GAME-PORT" PORT)])

(define *server-started-at* (current-seconds))
(define *connection-platforms* (make-hasheq))

(define (remember-connection-platform! connection platform)
  (define name (format "~a" platform))
  (when (member name '("web" "android"))
    (hash-set! *connection-platforms* connection name)))

(define (connection-platform connection)
  (hash-ref *connection-platforms* connection "unknown"))

;; the protocol version a connection's client-hello announced, if any
(define *connection-protocols* (make-hasheq))

(define (connection-protocol connection)
  (hash-ref *connection-protocols* connection #f))

;; the player each connection has shown it may play as (connect-user), as a
;; string. A message that names a player is only taken from their own
;; connection.
(define *connection-players* (make-hasheq))

(define (connection-player connection)
  (hash-ref *connection-players* connection #f))

;; Where a connection comes from, as Fly's proxy reports it (it replaces any
;; value a caller sends), or #f when there is no proxy: local runs and tests.
;; An IPv6 caller holds a whole /64, so that part stands for them.
(define (connection-address connection)
  (define header (headers-assq* #"Fly-Client-IP" (ws-conn-headers connection)))
  (and header (address-key (bytes->string/latin-1 (header-value header)))))

(define (address-key address)
  (define groups (string-split address ":" #:trim? #f))
  (if (> (length groups) 2)
      (string-join (take (append groups (make-list 4 "")) 4) ":")
      address))

;; An id nobody has proven yet (new, or from an app that sends no key) is taken
;; on trust, so trying many could hit on a real player's. One address gets this
;; many different ones per window: plenty for people sharing a network.
(define +unproven-ids+ 60)
(define +unproven-window+ 600) ; seconds
(define *unproven-ids* (make-hash)) ; address -> (id -> when it was first used)
(define *unproven-lock* (make-semaphore 1))

(define (allow-unproven-id? address id #:now (now (current-seconds)))
  (or (not address)
      (call-with-semaphore
       *unproven-lock*
       (λ ()
         (for* (((_ ids) (in-hash *unproven-ids*))
                (old (for/list (((i at) (in-hash ids))
                                #:when (> (- now at) +unproven-window+))
                       i)))
           (hash-remove! ids old))
         (for ((a (hash-keys *unproven-ids*))
               #:when (hash-empty? (hash-ref *unproven-ids* a)))
           (hash-remove! *unproven-ids* a))
         (let ((ids (hash-ref! *unproven-ids* address make-hash)))
           (cond
             ((hash-has-key? ids id) #t)
             ((>= (hash-count ids) +unproven-ids+) #f)
             (else (hash-set! ids id now) #t)))))))

;; Everything a message sets off runs under *game-custodian*, never under its
;; connection's: that one is shut down the moment the connection ends, and a
;; thread killed while it holds a lock (or an equal-based hash table) leaves it
;; locked for everyone until a restart.
(define (detached thunk)
  (parameterize ((current-custodian *game-custodian*))
    (thread thunk)))

;; seconds a closing connection gets to say goodbye, and its last messages get
;; to finish, before cleaning up goes ahead without them
(define +goodbye-seconds+ 2)
(define +last-answers-seconds+ 10)

;; Reads one connection's messages until it ends. However that happens (closed,
;; reset, silent past the idle timeout, which kills this thread, or its queue
;; giving up on it), the detached thread below cleans up after it.
(define (connection-handler c state)
  (define own-custodian (current-custodian))
  (define reader (current-thread))
  (define finished (make-semaphore 0))
  (define answers (box '())) ; threads still answering a message
  (define (answer m)
    (send-as-seen! c (connection-player c) (dispatch c m)))
  (open-outbox! c (λ () (semaphore-post finished)))
  (detached
   (λ ()
     (sync finished (thread-dead-evt reader))
     (unless (bot-email? (connection-player c)) ; many, and never news
       (displayln (format "connection closed: ~a" (log-name (connection-player c)))))
     ;; a peer that has stopped reading would hold the goodbye up for good
     (let ((goodbye (thread (λ () (ws-close! c)))))
       (sync/timeout +goodbye-seconds+ goodbye)
       (kill-thread goodbye))
     (custodian-shutdown-all own-custodian)
     ;; what it asked for before it went still counts, and must not land after
     ;; the cleaning up: that would seat a player who has gone
     (let ((deadline (alarm-evt (+ (now-ms) (* 1000 +last-answers-seconds+)))))
       (for ((answering (unbox answers)))
         (sync deadline answering)))
     (close-outbox! c)
     (handle-disconnect c)))
  (with-handlers ((exn:fail? (λ (e)
                               (displayln (format "connection failed: ~a"
                                                  (error-text e))))))
    (let loop ()
      (define m (sync (ws-recv-evt c #:payload-type 'text)))
      ;; eof means the peer is gone
      (unless (eof-object? m)
        (define answering (detached (λ () (answer m))))
        (set-box! answers (cons answering
                                (filter (negate thread-dead?) (unbox answers))))
        ;; who is speaking must be settled before the next message, which
        ;; is refused on a connection that has no player yet
        (when (regexp-match? #rx"^\\((client-hello|connect-user|set-name) " m)
          (thread-wait answering))
        (loop))))
  (semaphore-post finished)
  ;; the detached thread ends this one, with the rest of the connection
  (sync never-evt))

;; Small things every part below needs

(module basics racket/base
  (provide env-number
           now-ms
           seconds-until
           remember-for-a-day!
           remembered-lately?)

  ;; A setting from the environment, or the default when it's missing or isn't a
  ;; number; any number is taken as it is, 0 and less included. Read again on
  ;; every use, so that tests can change it while the server runs.
  ;; docs/agents/commands.md lists them all.
  (define (env-number name default)
    (or (string->number (or (getenv name) "")) default))

  (define (now-ms) (current-inexact-milliseconds))

  ;; whole seconds until a time in now-ms, 0 once it's past
  (define (seconds-until ms)
    (max 0 (inexact->exact (ceiling (/ (- ms (now-ms)) 1000)))))

  ;; key -> (cons value when), without the entries over a day old
  (define +day-seconds+ (* 24 60 60))

  (define (remembered-lately? entry)
    (< (- (current-seconds) (cdr entry)) +day-seconds+))

  (define (remember-for-a-day! table key value)
    (for (((old entry) (in-hash (hash-copy table))))
      (unless (remembered-lately? entry) (hash-remove! table old)))
    (hash-set! table key (cons value (current-seconds)))))

;; Outgoing messages

(module outbox racket
  (provide open-outbox!
           close-outbox!
           end-connection!
           send-message!)

  (require net/rfc6455)
  (require racket/async-channel)

  ;; Each connection's messages wait in a queue that one thread writes out. So
  ;; two threads never write to one connection at once, which would mix their
  ;; frames, and nobody who sends (a match, or the search under its lock) can
  ;; be held up by a player whose connection has stalled.
  ;; queue => async channel of the texts to send
  ;; waiting => box: characters in the queue
  ;; give-up => ends the connection
  (struct outbox (queue waiting give-up))

  ;; far more than a playing client ever has waiting; past this it isn't reading
  (define +outbox-limit+ 1000000)

  (define *outboxes* (make-weak-hasheq)) ; connection -> outbox

  ;; The writing thread belongs to the connection and dies with it, even in the
  ;; middle of a write that would never finish.
  (define (open-outbox! connection give-up)
    (define out (outbox (make-async-channel) (box 0) give-up))
    (hash-set! *outboxes* connection out)
    (thread
     (λ ()
       (with-handlers ((exn:fail? (λ (e)
                                    (displayln (format "send failed: ~a" (exn-message e)))
                                    (give-up))))
         (let loop ()
           (define text (async-channel-get (outbox-queue out)))
           (ws-send! connection text)
           (add-waiting! out (- (string-length text)))
           (loop)))))
    (void))

  (define (close-outbox! connection)
    (hash-remove! *outboxes* connection))

  ;; ends the connection from this side, as if the player's end had gone
  (define (end-connection! connection)
    (define out (hash-ref *outboxes* connection #f))
    (when out ((outbox-give-up out))))

  ;; adds to the count and returns the new one; many threads send at once
  (define (add-waiting! out characters)
    (define waiting (outbox-waiting out))
    (let retry ()
      (define now (unbox waiting))
      (define then (+ now characters))
      (if (box-cas! waiting now then) then (retry))))

  ;; As (write message), but with every character as itself: write spells some
  ;; that names need, like the joiners in Malayalam and Hindi and newer emoji, as
  ;; \u200D, which the apps don't read.
  (define (message-text message)
    (regexp-replace*
     #px"\\\\(?:u([0-9A-Fa-f]{1,4})|U([0-9A-Fa-f]{1,8})|.)"
     (with-output-to-string (λ () (write message)))
     (λ (all short long)
       (define code (or short long))
       (if code (string (integer->char (string->number code 16))) all))))

  ;; Never waits and never fails; to a connection that has ended it does nothing.
  (define (send-message! connection message)
    (define out (hash-ref *outboxes* connection #f))
    (when out
      (define text (message-text message))
      (cond
        ((<= (add-waiting! out (string-length text)) +outbox-limit+)
         (async-channel-put (outbox-queue out) text))
        (else
         (displayln "a connection has stopped reading: ending it")
         (end-connection! connection))))))

;; Users

(module user racket
  (provide connect-new-user
           get-connected-users-email
           user
           user-connection
           user-email
           user-hand
           set-user-hand!
           user-comm
           get-user-by-email
           remove-user
           forget-if-gone!
           connection-replaced?
           users-with-connection
           public-email
           public-slug
           log-name
           log-table
           message-type
           error-text
           email-for
           datum-for
           send-as-seen!
           tell-names!
           name-player!
           rename-user!
           find-user-by-id
           call-player!
           in-own-words
           bot-key
           bot-user?
           release-user
           create-bot-user
           convert-to-bot!
           make-ghost-user
           step-out!
           set-user-platform!
           user-platform
           set-user-protocol!
           user-protocol
           turn-timed?)

  (require net/rfc6455)
  (require racket/async-channel)
  (require racket/random)
  (require (only-in file/sha1 bytes->hex-string))
  (require (only-in "./storage.rkt" email->player-id email->player-name email=? bot-email?
                    display-player-name chosen-player-name save-player-name!))
  (require "./names.rkt")
  (require (submod ".." outbox))
  (require "./client.rkt")

  ;; represents a connected user — one struct per identity, shared by the
  ;; room and any running match, so rebinding the connection in place is
  ;; visible everywhere at once
  ;; connection => websocket; rebound when the same email reconnects
  ;; email => stable identity (the client persists it across refreshes);
  ;;   mutable only so an abandoned seat can be converted into a bot
  ;; hand => cards the player currently holds (reset every hand)
  ;; comm => async channel for game messages (puts never block the listener)
  (struct user ([connection #:mutable] [email #:mutable] [hand #:mutable] comm pic-url))

  ;; Keyed by the email as it came, a string or a symbol, like *gone-since*,
  ;; *leavers* and *last-emote*; most other tables take it as a string. The apps
  ;; always send strings. Look up with the email in the user struct, as an equal
  ;; one of the other kind (email=?) finds nothing.
  (define *connected-users* (make-hash))

  ;; email (a string) -> what their app said it runs on. This and *user-protocols*
  ;; keep their entry when the player goes, so they grow by one small entry a
  ;; player until the next restart; every connection sets them again.
  (define *user-platforms* (make-hash))

  (define (set-user-platform! email platform)
    (unless (equal? (format "~a" platform) "unknown")
      (hash-set! *user-platforms* (format "~a" email) (format "~a" platform))))

  (define (user-platform email)
    (hash-ref *user-platforms* (format "~a" email) "unknown"))

  ;; the protocol version the player's app or website announced, or #f for one
  ;; that didn't say: bots, and apps from before client-hello
  (define *user-protocols* (make-hash))

  (define (set-user-protocol! email version)
    (if version
        (hash-set! *user-protocols* (format "~a" email) version)
        (hash-remove! *user-protocols* (format "~a" email))))

  (define (user-protocol email)
    (hash-ref *user-protocols* (format "~a" email) #f))

  ;; Android apps before protocol 2 (0.2 and older) can't show that the server
  ;; played a card for them, and would go on offering the turn, so their
  ;; players aren't timed. Everyone else is, the website whatever version it
  ;; says: pages that say 1 can show it too.
  (define TIMER-PROTOCOL 2)

  (define (turn-timed? email)
    (let ((version (user-protocol email)))
      (not (and (equal? (user-platform email) "android")
                version
                (< version TIMER-PROTOCOL)))))

  ;; first contact creates the user; the same email connecting again (a
  ;; refreshed page, a dropped link re-established) rebinds the existing
  ;; seat to the new socket — hand, channel, and any running match survive
  ;; The connection it had until now, when still open (another tab, another
  ;; phone), is told (session-replaced) and may no longer speak for the player.
  (define (connect-new-user connection email pic-url)
    (with-users-lock
     (λ ()
       (hash-remove! *replaced-connections* connection)
       (let ((existing (get-user-by-email email)))
         (cond
           (existing
            (let ((old (user-connection existing)))
              (set-user-connection! existing connection)
              (unless (or (eq? old connection) (bot-email? email))
                (hash-set! *replaced-connections* old (email->player-id email))
                (unless (ws-conn-closed? old)
                  (send-message! old '(session-replaced)))))
            'user-reconnected)
           (else
            (hash-set! *connected-users* email
                       (user connection email '() (make-async-channel) pic-url))
            'user-connected))))))

  ;; Who a connection belongs to changes under this lock, so that a player who
  ;; comes back at the very moment they are given up on is one or the other.
  (define *users-lock* (make-semaphore 1))
  (define (with-users-lock thunk) (call-with-semaphore *users-lock* thunk))

  ;; connection -> the id of the player it spoke for until a newer one took over
  (define *replaced-connections* (make-weak-hasheq))

  (define (connection-replaced? connection player)
    (equal? (hash-ref *replaced-connections* connection #f) (email->player-id player)))

  ;; forgets a player whose connection has ended, unless they are back on another
  (define (forget-if-gone! u)
    (with-users-lock
     (λ ()
       (when (and (eq? (get-user-by-email (user-email u)) u)
                  (ws-conn-closed? (user-connection u)))
         (remove-user (user-email u))))))

  (define (get-user-by-email email)
    (hash-ref *connected-users* email #f))

  (define get-connected-users-email
    (λ () (hash-keys *connected-users*)))

  (define (remove-user email)
    (hash-remove! *names* (email->player-id email))
    (when (hash-has-key? *stepped-out* (email->player-id email))
      (hash-remove! *stepped-out* (email->player-id email))
      (hash-remove! *user-platforms* (format "~a" email)))
    (hash-remove! *called* (format "~a" email))
    (hash-remove! *connected-users* email))

  ;; A player is the id in their email; the name in front may change.
  (define (find-user-by-id id)
    (for/first ((u (hash-values *connected-users*))
                #:when (and (not (bot-user? u))
                            (equal? (email->player-id (user-email u)) id)))
      u))

  (define (rename-user! u email)
    (with-users-lock
     (λ ()
       (hash-remove! *connected-users* (user-email u))
       (hash-remove! *called* (format "~a" (user-email u)))
       (set-user-email! u email)
       (hash-set! *connected-users* email u))))

  ;; Someone with a seat keeps the email they sat down with, or the table would
  ;; take them for somebody else. When they come back with another name in front,
  ;; their app goes on seeing the email it uses.
  ;; email (a string) -> (cons email what their app calls them)
  (define *called* (make-hash))

  (define (call-player! email called)
    (if (email=? email called)
        (hash-remove! *called* (format "~a" email))
        (hash-set! *called* (format "~a" email) (cons email called))))

  ;; the player's message with the email they have here. These two are about the
  ;; name in front of it, so they stay as they are.
  (define (in-own-words player message)
    (match (and player (hash-ref *called* player #f))
      ((cons email called)
       #:when (and (list? message) (not (memq (car message) '(connect-user get-standings))))
       (for/list ((part message))
         (if (and (or (string? part) (symbol? part)) (email=? part called))
             email
             part)))
      (_ message)))

  ;; all users registered over a given websocket connection
  (define (users-with-connection connection)
    (filter (λ (u) (eq? (user-connection u) connection))
            (hash-values *connected-users*)))

  (define (bot-user? u)
    (bot-email? (user-email u)))

  ;; Knowing a player's email is halfway to being them, above all in apps that
  ;; send no key, so only its owner is ever sent it. Everyone else gets a
  ;; stand-in that looks the same (the name in front, six characters behind, for
  ;; the avatar colour) and is good for nothing but naming whom to kick. The
  ;; secret is new on every start: a stand-in only has to last as long as a table.
  (define mask-secret (crypto-random-bytes 32))
  (define +mask-digits+ "0123456789abcdefghijklmnopqrstuvwxyz")

  ;; the id a seat has after its player stepped out -> the player's own, so that
  ;; the others go on seeing the same person there (step-out!)
  (define *stepped-out* (make-hash))

  (define (masked-id id)
    (define digest
      (sha256-bytes (bytes-append mask-secret
                                  (string->bytes/utf-8 (hash-ref *stepped-out* id id)))))
    (list->string
     (for/list ((byte (in-bytes digest 0 6)))
       (string-ref +mask-digits+ (remainder byte (string-length +mask-digits+))))))

  ;; the name in front of an email, as apps that aren't told names show it
  (define (public-slug email)
    (define slug (tidy-text (email->player-name email)))
    (if (reserved-name? slug) "player" slug))

  (define (public-email email)
    (if (bot-email? email)
        email
        (format "~a-~a@game.local"
                (public-slug email)
                (masked-id (email->player-id email)))))

  ;; how the logs name a player: enough to follow them through a match, but
  ;; nothing that says who they are or lets anybody be them
  (define (log-name email)
    (cond
      ((not email) "nobody yet")
      ((bot-email? email) (format "~a" email))
      (else (format "player ~a" (masked-id (email->player-id email))))))

  ;; how the logs name a table: the apps put the host's name in its own
  (define (log-table name)
    (define text (format "~a" name))
    (if (regexp-match? #px"^online-[0-9-]+$" text)
        text
        (format "table ~a" (masked-id text))))

  ;; What the server logs of a message is who sent it (log-name) and its type.
  ;; The rest stays out: cards, the trump, ids, players' keys and the ops token
  ;; must never reach the logs.
  (define +type-length+ 40)

  (define (message-type message)
    (define type (format "~a" (if (pair? message) (car message) message)))
    (if (> (string-length type) +type-length+)
        (string-append (substring type 0 +type-length+) "…")
        type))

  ;; An error's own words without the values in them, which may be cards or ids:
  ;; Racket puts those on the lines after the first, and match on the first.
  (define (error-text e)
    (define line (car (regexp-match #rx"^[^\n]*" (exn-message e))))
    (regexp-replace* #px"(player )?\\S*@game[.]local"
                     (regexp-replace #rx"(no matching clause) for .*" line "\\1")
                     "a player"))

  ;; an email as this viewer (an email, or #f for a stranger) may see it;
  ;; "" is an empty seat
  (define (email-for viewer email)
    (cond
      ((equal? email "") email)
      ((and viewer (email=? viewer email))
       (cdr (hash-ref *called* (format "~a" email) (cons email email))))
      (else (public-email email))))

  ;; a message as this viewer may see it. Every message that names players must
  ;; be listed here; the "no real ids" test in tests.rkt watches for one that isn't.
  ;; note is called with every email in it.
  (define (datum-for viewer datum (note void))
    (define (show email)
      (note email)
      (email-for viewer email))
    (define (show-fields alist)
      (for/list ((field alist))
        (case (car field)
          ((host) (cons 'host (show (cdr field))))
          ((members) (cons 'members (map show (cdr field))))
          ((vote) (cons 'vote (and (cdr field) (show-fields (cdr field)))))
          ((email) (cons 'email (show (cdr field))))
          (else field))))
    (match datum
      ((list 'active-rooms rooms) (list 'active-rooms (map show-fields rooms)))
      ((list 'room-members name members target)
       (list 'room-members name (map show members) target))
      ((list 'room-members name members target seats)
       (list 'room-members name (map show members) target (map show seats)))
      ((list 'room-members name members target seats away)
       (list 'room-members name (map show members) target (map show seats) (map show away)))
      ((list 'start-game-failed reason away)
       (list 'start-game-failed reason (map show away)))
      ((list (and tag (or 'game-snapshot 'search-status)) fields)
       (list tag (show-fields fields)))
      ((list 'player-disconnected email grace)
       (list 'player-disconnected (show email) grace))
      ((list 'player-reconnected email) (list 'player-reconnected (show email)))
      ((list 'seat-abandoned seat email) (list 'seat-abandoned seat (show email)))
      ((list 'seat-replaced seat email members)
       (list 'seat-replaced seat (show email) (map show members)))
      (_ datum)))

  ;; --- names ---
  ;;
  ;; What players call themselves (names.rkt) travels apart from their emails. An
  ;; app that sends set-name can read player-names, and is sent the name of
  ;; everyone in a message just before that message, once, and again when it
  ;; changes. Other apps are never sent any, and read the letters in the emails.

  (define *names* (make-hash)) ; player id -> the name they gave

  ;; "" when they have none. Someone who has gone keeps the name they had, for
  ;; an app that knows it: before.
  (define (player-name email before)
    (hash-ref *names* (email->player-id email)
              (λ () (or before
                        (clean-player-name (display-player-name (email->player-name email)))))))

  ;; connection -> what its app has been told; changed only under the lock, which
  ;; also keeps a name ahead of the message that needs it
  ;; viewer => the player whose app it is; names => email (a string) -> name
  (struct told (viewer names))
  (define *told* (make-weak-hasheq))
  (define *told-lock* (make-semaphore 1))
  (define +told-limit+ 1000)

  ;; from now on this connection is told names
  (define (tell-names! connection viewer)
    (call-with-semaphore
     *told-lock*
     (λ ()
       (define so-far (hash-ref *told* connection #f))
       (unless (and so-far (equal? (told-viewer so-far) viewer))
         (hash-set! *told* connection (told viewer (make-hash)))))))

  (define (send-as-seen! connection viewer datum)
    (call-with-semaphore
     *told-lock*
     (λ ()
       (define so-far (hash-ref *told* connection #f))
       (define emails '())
       (define seen (datum-for viewer datum (λ (email) (set! emails (cons email emails)))))
       (when so-far
         (when (> (hash-count (told-names so-far)) +told-limit+) (hash-clear! (told-names so-far)))
         (send-names! connection so-far
                      (filter-not (λ (email) (or (equal? email "") (bot-email? email)))
                                  (remove-duplicates (reverse emails)))))
       (send-message! connection seen))))

  ;; under the lock: those of these names that the app doesn't have yet
  (define (send-names! connection so-far emails)
    (define names (told-names so-far))
    (define news
      (for*/list ((email emails)
                  (before (in-value (hash-ref names (format "~a" email) #f)))
                  (name (in-value (player-name email before)))
                  #:unless (equal? name before))
        (hash-set! names (format "~a" email) name)
        (list (format "~a" (email-for (told-viewer so-far) email)) name)))
    (unless (null? news)
      (send-message! connection `(player-names ,news))))

  ;; a player's name may have changed: everyone who has it is told
  (define (announce-name! email)
    (call-with-semaphore
     *told-lock*
     (λ ()
       (for (((connection so-far) (in-hash (hash-copy *told*)))
             #:when (hash-has-key? (told-names so-far) (format "~a" email)))
         (send-names! connection so-far (list email))))))

  ;; name: cleaned, or #f to go by the last one they gave
  (define (name-player! email name)
    (define id (email->player-id email))
    (define before (hash-ref *names* id #f))
    (define now (or name before (chosen-player-name id)))
    (when (and name (not (equal? name before))) (save-player-name! id name))
    (when now
      (hash-set! *names* id now)
      (announce-name! email)))

  ;; Bots connect over the same port as everyone else, under names the table
  ;; can see, so only a connection with this may use one. New on every start.
  (define bot-key (bytes->hex-string (crypto-random-bytes 16)))

  ;; closes a user's connection (bots only have a server-side one) and
  ;; forgets them entirely
  (define (release-user u)
    (remove-user (user-email u))
    (with-handlers ((exn:fail? void))
      (ws-close! (user-connection u))))

  (define *bot-counter* (box 0))

  ;; every dispatch runs on its own thread, so two "add a bot" requests can
  ;; race; a compare-and-set keeps the names unique
  (define (next-bot-number!)
    (let retry ()
      (let ((n (unbox *bot-counter*)))
        (if (box-cas! *bot-counter* n (add1 n))
            (add1 n)
            (retry)))))

  ;; Bots dial back into the server as clients. Their sockets and AI threads
  ;; have a custodian of their own, so that they never belong to whatever asked
  ;; for them: a connection's custodian is shut down the moment it ends, and
  ;; every bot at the table would go with it.
  (define *bot-custodian* (make-custodian))

  (define create-bot-user
    (lambda ()
      (parameterize ((current-custodian *bot-custodian*))
        (let* ((bot-name (string->symbol (format "bot-~a" (next-bot-number!))))
               (connection (dial-self)))
          (sign-in! connection bot-name)
          (spawn-bot bot-name connection)
          (get-user-by-email bot-name)))))

  ;; What thunk returns, or an error once it has taken too long: nothing may
  ;; wait for ever on a connection to this very server.
  (define +answer-seconds+ 5)
  (struct exn:no-answer exn:fail ())

  (define (in-time thunk)
    (define done (make-async-channel))
    (define trying
      (thread (λ ()
                (async-channel-put
                 done
                 (with-handlers ((exn:fail? values)) (thunk))))))
    (define result (sync/timeout +answer-seconds+ done))
    (kill-thread trying)
    (cond
      ((not result)
       (raise (exn:no-answer "the server doesn't answer its own connection"
                             (current-continuation-marks))))
      ((exn? result) (raise result))
      (else result)))

  ;; a connection to this server, tried again for a moment when it's refused
  (define (dial-self)
    (let try ((pauses '(0.1 0.2 0.4 0.8)))
      (with-handlers (((λ (e) (and (exn:fail? e) (not (exn:no-answer? e)) (pair? pauses)))
                       (λ (_)
                         (sleep (car pauses))
                         (try (cdr pauses)))))
        (in-time connect-to-ws))))

  (define (sign-in! connection bot-name)
    (define answer
      (in-time (λ () (connect-user connection bot-name #:key bot-key))))
    (when (or (eq? answer 'connection-closed)
              (and (pair? answer) (eq? (car answer) 'error)))
      (error "a bot was turned away")))

  ;; a placeholder seat for a match restored from disk: registered and
  ;; rejoinable like anyone else, but its connection starts closed, so the
  ;; match counts the owner as inside their reconnect grace until their
  ;; browser comes back. One shared pre-closed connection serves them all.
  (define *ghost-connection* (box #f))

  (define (ghost-connection)
    (or (unbox *ghost-connection*)
        (let ((c (dial-self)))
          (ws-close! c)
          (set-box! *ghost-connection* c)
          c)))

  (define (make-ghost-user email)
    (let ((u (user (ghost-connection) email '() (make-async-channel) "none")))
      (hash-set! *connected-users* email u)
      (name-player! email #f)
      u))

  ;; A player walks out of a match that can't give their seat away yet. The seat
  ;; keeps the struct, under an email nobody has and with a connection that has
  ;; ended, so the match neither sends to them nor hears from them. The player
  ;; gets a new struct, as if they had just connected. #f, with nothing changed,
  ;; when the seat isn't theirs any more.
  (define (step-out! seat-user)
    (define ended (parameterize ((current-custodian *bot-custodian*)) (ghost-connection)))
    (with-users-lock
     (λ ()
       (define email (user-email seat-user))
       (define connection (user-connection seat-user))
       (define id (email->player-id email))
       (define seat-id (bytes->hex-string (crypto-random-bytes 16)))
       (define seat-email (format "~a-~a@game.local" (email->player-name email) seat-id))
       (cond
         ((not (eq? (get-user-by-email email) seat-user)) #f)
         (else
          (hash-set! *stepped-out* seat-id id)
          (when (hash-has-key? *names* id)
            (hash-set! *names* seat-id (hash-ref *names* id)))
          (set-user-platform! seat-email (user-platform email))
          (set-user-email! seat-user seat-email)
          (set-user-connection! seat-user ended)
          (if (ws-conn-closed? connection)
              (remove-user email)
              (hash-set! *connected-users* email
                         (user connection email '() (make-async-channel) (user-pic-url seat-user))))
          #t)))))

  ;; an abandoned seat keeps its struct (the running match holds it
  ;; everywhere) but becomes a bot: new identity, new socket, new brain.
  ;; The bot's own connect-user rebinds the struct to the server-side
  ;; connection, exactly like a human reconnect. Returns the bot name, or #f,
  ;; with nothing changed, when the seat's player is connected again and
  ;; didn't leave on purpose.
  (define (convert-to-bot! seat-user #:left? (left? #f))
    (parameterize ((current-custodian *bot-custodian*))
      (let* ((bot-name (string->symbol (format "bot-~a" (next-bot-number!))))
             (connection (dial-self))
             (taken? (with-users-lock
                      (λ ()
                        (and (or left? (ws-conn-closed? (user-connection seat-user)))
                             (begin
                               (remove-user (user-email seat-user))
                               (set-user-email! seat-user bot-name)
                               (set-user-connection! seat-user connection)
                               (hash-set! *connected-users* bot-name seat-user)
                               #t))))))
        (cond
          (taken?
           (sign-in! connection bot-name)
           (spawn-bot bot-name connection)
           bot-name)
          (else
           (ws-close! connection)
           #f))))))


;; Game rooms

(module room racket
  (require net/rfc6455)
  (require (submod ".." basics))
  (require (submod ".." outbox))
  (require (submod ".." user))
  (require "./names.rkt")
  (require (only-in "./storage.rkt" email=?))
  
  (provide with-seating-lock
           hold-seat!
           release-hold!
           seat-held?
           seat-held-for
           member-away?
           room-members-message
           add-game-room
           get-active-rooms
           find-room-by-name
           find-room-asked-for
           tidy-table-name
           table-name?
           add-user-to-game-room
           add-bot-to-game-room
           seat-order
           seat-as-partner!
           room-remove-member!
           room-set-target!
           close-room!
           rooms-with-member
           remember-ended-room!
           ended-room
           (struct-out game-room))
  
  ;; game room is always public
  ;; name => is the game romm name
  ;; members => list of members who have joined the game room and are online
  ;; target => game points to win the match this table will play
  ;;   (2 = quick, 6 = classic)
  (struct game-room (host name members target))

  (define game-room->list
    (lambda (room)
      (match room
        ((game-room host name members target)
         `((host . ,(user-email host))
           (name . ,name)
           (members . ,(map user-email members))
           (target . ,target))))))

  ;; hash from host email to game-room struct
  (define *game-rooms* (make-hash))

  ;; Tables that are gone, by name, so an old invite link can say why:
  ;; 'closed (the host shut it before a match) or 'finished (its match is
  ;; over). Kept a day; a new table under the same name forgets it.
  (define *ended-rooms* (make-hash))

  (define (remember-ended-room! name why)
    (remember-for-a-day! *ended-rooms* name why))

  ;; 'closed, 'finished, or #f when the server knows nothing of the name
  (define (ended-room name)
    (let ((entry (hash-ref *ended-rooms* name #f)))
      (and entry (remembered-lately? entry) (car entry))))

  ;; a connection may send anything as its target, so it is clamped to
  ;; something sane rather than trusted
  (define (sane-target requested)
    (if (and (exact-integer? requested) (<= 1 requested 10))
        requested
        6))

  ;; Every message is answered on its own thread. Whatever decides where a player
  ;; sits (a table, the search, a match) runs under this one lock, so that nobody
  ;; can end up in two places. Don't wait for anything while holding it.
  ;;
  ;; The locks, by which may be taken while holding which. Never go against the
  ;; arrows, and never take a lock twice: they are semaphores, and would wait for
  ;; ever.
  ;;   seating -> search, join, users, paused, told
  ;;   search -> paused, told      (starting a match, telling searchers)
  ;;   join -> paused              (is a paused match using this table's name?)
  ;;   vote -> told                (a returning voter gets the snapshot)
  ;;   unsaved-keys -> unproven    (storage.rkt, while the database is off)
  ;; The rest, users, paused, told, unproven and probe, have none inside them.
  (define *seating-lock* (make-semaphore 1))
  (define (with-seating-lock thunk) (call-with-semaphore *seating-lock* thunk))

  ;; Members whose connection ended while they waited at a table, which keeps
  ;; their seat for a while: user -> hold. They stay away, even connected
  ;; again, until they come back to the table itself.
  ;; until => when the seat is given up (now-ms)
  ;; over => posted when the hold ends early
  (struct hold (until over))
  (define *holds* (make-weak-hasheq))

  ;; When the time is up, on-expiry runs on a thread of its own, without the
  ;; seating lock. It gets a procedure that says whether this hold still counts.
  (define (hold-seat! u seconds on-expiry)
    (release-hold! u)
    (let ((h (hold (+ (now-ms) (* 1000 seconds)) (make-semaphore 0))))
      (hash-set! *holds* u h)
      (thread (λ ()
                (unless (sync/timeout seconds (hold-over h))
                  (on-expiry (λ () (eq? (hash-ref *holds* u #f) h))))))
      (void)))

  ;; #t if there was one
  (define (release-hold! u)
    (let ((h (hash-ref *holds* u #f)))
      (and h
           (begin
             (hash-remove! *holds* u)
             (semaphore-post (hold-over h))
             #t))))

  ;; whole seconds the seat of an away member is still kept
  (define (seat-held-for u)
    (let ((h (hash-ref *holds* u #f)))
      (if h (seconds-until (hold-until h)) 0)))

  (define (seat-held? u) (hash-has-key? *holds* u))

  (define (member-away? u)
    (or (seat-held? u) (ws-conn-closed? (user-connection u))))

  ;; what a waiting table's members are sent whenever it changes; who is away
  ;; comes last, and only when somebody is
  (define (room-members-message name members target)
    (let ((away (filter member-away? members)))
      `(room-members ,name
                     ,(map user-email members)
                     ,target
                     ,(room-seat-emails name members)
                     ,@(if (null? away) '() (list (map user-email away))))))

  ;; Two tables never have the same name, or players would end up at the wrong
  ;; one: a second one is called "<name> (2)". in-a-match? says whether a match
  ;; has the name.
  (define (free-table-name host-email name in-a-match?)
    (define (taken? name)
      (or (in-a-match? name)
          (let ((room (find-room-by-name name)))
            (and room (not (email=? host-email (user-email (game-room-host room))))))))
    (let try ((candidate name) (n 2))
      (cond
        ((not (taken? candidate)) candidate)
        (else
         (define next (format "~a (~a)" name n))
         (try (if (symbol? name) (string->symbol next) next) (add1 n))))))

  ;; the name a host asked for, without the number it may have been given
  (define (asked-name name)
    (regexp-replace #px" \\(\\d+\\)$" (format "~a" name) ""))

  ;; the open table a player means by this name: apps from before tables were
  ;; numbered, and links they made, only know the name that was asked for
  (define (find-room-asked-for name (among (hash-values *game-rooms*)))
    (define tidy (tidy-table-name name))
    (or (findf (λ (room) (equal? (game-room-name room) tidy)) among)
        (findf (λ (room) (equal? (asked-name (game-room-name room)) (format "~a" tidy)))
               among)))

  ;; A table's name as everyone sees it, whatever its host's app sent; a link to
  ;; the table may spell the same letters in another way. Room for a name of 20
  ;; characters, each made of many.
  (define +table-name-length+ 400)

  (define (tidy-table-name name)
    (define text (format "~a" name))
    (define tidy
      (if (<= (string-length text) +table-name-length+) (tidy-text text) text))
    (if (equal? tidy text) name tidy))

  (define (table-name? name)
    (and (or (string? name) (symbol? name))
         (<= 1 (string-length (format "~a" name)) +table-name-length+)))

  (define (add-game-room host-email requested-name requested-target
                         #:in-a-match? (in-a-match? (λ (_) #f))
                         #:asked (asked requested-name)) ; as the host's app has it
    (let ((host-user (get-user-by-email host-email)))
      (cond
        ;; a table with no host would break every list of tables
        ((not host-user) '(error user-not-connected))
        (else
         (define room-name
           (call-with-semaphore
            *join-lock*
            (λ ()
              (define name (free-table-name host-email requested-name in-a-match?))
              (hash-set! *game-rooms*
                         host-email
                         (game-room host-user name (list host-user)
                                    (sane-target requested-target)))
              name)))
         (hash-remove! *ended-rooms* room-name)
         (unless (equal? room-name asked)
           (send-message! (user-connection host-user) `(table-name ,room-name)))
         'room-created))))

  ;; a bot hosts only the health check's table, which is nobody's to join
  (define (get-active-rooms)
    (for/list ((room (hash-values *game-rooms*))
               #:unless (bot-user? (game-room-host room)))
      (game-room->list room)))

  (define find-room-by-name
    (λ (room-name)
      (findf (lambda (room)
               (equal? room-name (game-room-name room)))
             (hash-values *game-rooms*))))

  ;; concurrent joins (three "add a bot" clicks land on three dispatch
  ;; threads) must not lose each other's seat: the read-modify-write is
  ;; serialized and always reads the room's current members
  (define *join-lock* (make-semaphore 1))

  (define +table-seats+ 4)

  ;; adds user to room's member list; returns the updated members, or #f
  ;; when the table is already full (or vanished) — invite links bypass the
  ;; room browser's client-side capacity filter, so the seat count is
  ;; enforced here, inside the lock. seat: the one they are to have, or #f;
  ;; 'seat-taken when somebody has it by now.
  (define add-user-to-game-room
    (λ (room user (seat #f))
      (match room
        [(game-room host _ _ _)
         (call-with-semaphore
          *join-lock*
          (λ ()
            (let ((current (hash-ref *game-rooms* (user-email host) #f)))
              (cond
                ((or (not current)
                     ;; the host's next table, opened while a bot was on its way here
                     (not (equal? (game-room-name current) (game-room-name room))))
                 #f)
                ((and seat (not (seat-free? current seat))) 'seat-taken)
                ((>= (length (game-room-members current)) +table-seats+) #f)
                (else
                 (when seat
                   (hash-set! (plan-for (game-room-name current)) (seat-key user) seat))
                 (let ((members (cons user (game-room-members current))))
                   (hash-set! *game-rooms* (user-email host)
                              (game-room host (game-room-name current) members
                                         (game-room-target current)))
                   members))))))])))

;; where each member of a room sits: room name -> (email -> seat). A member keeps
  ;; the seat they took. Of those who didn't pick one, the first person to come is the
  ;; host's partner, across at 2 from the host at 0. A bot leaves that seat to a person
  ;; for as long as another is free.
  (define *seat-plans* (make-hash))

  (define (plan-for name) (hash-ref! *seat-plans* name make-hash))
  (define (seat-key member) (format "~a" (user-email member)))

  ;; a vector of +table-seats+: each entry a member, or #f for an empty seat
  (define (room-seats name members)
    (define plan (plan-for name))
    (define seats (make-vector +table-seats+ #f))
    (define arrivals (reverse members)) ; members are kept newest first
    (define unseated
      (filter (λ (member)
                (let ((seat (hash-ref plan (seat-key member) #f)))
                  (cond
                    ((and seat (not (vector-ref seats seat)))
                     (vector-set! seats seat member)
                     #f)
                    (else #t))))
              arrivals))
    (for ((member unseated))
      (let ((free (for/first ((seat (if (bot-user? member) '(0 3 1 2) '(0 2 3 1)))
                              #:unless (vector-ref seats seat))
                    seat)))
        (when free
          (vector-set! seats free member)
          (hash-set! plan (seat-key member) free))))
    seats)

  ;; member sits across from the host, and whoever sat there takes the seat they leave.
  ;; Returns the room as it is now, or #f when they are no longer at it.
  (define (seat-as-partner! room member)
    (call-with-semaphore
     *join-lock*
     (λ ()
       (let* ((current (hash-ref *game-rooms* (user-email (game-room-host room)) #f))
              (name (game-room-name room))
              (members (if (and current (equal? (game-room-name current) name))
                           (game-room-members current)
                           '())))
         (and (memq member members)
              (let* ((seats (room-seats name members))
                     (from (for/first ((seat +table-seats+)
                                       #:when (eq? (vector-ref seats seat) member))
                             seat))
                     (partner (vector-ref seats 2))
                     (plan (plan-for name)))
                (hash-set! plan (seat-key member) 2)
                (when (and partner (not (eq? partner member)))
                  (hash-set! plan (seat-key partner) from))
                current))))))

  ;; for the room-members broadcast: "" marks an empty seat
  (define (room-seat-emails name members)
    (for/list ((member (in-vector (room-seats name members))))
      (if member (user-email member) "")))

  ;; the members in seat order, for the start of the match. It's turned round so the
  ;; host comes last, as clients expect of a member list; going round the table in
  ;; the same direction, everyone keeps their neighbours and their partner.
  (define (seat-order name members host)
    (let* ((seated (filter values (vector->list (room-seats name members))))
           (at (or (index-of seated host eq?) (sub1 (length seated)))))
      (append (drop seated (add1 at)) (take seated (add1 at)))))

  (define (seat-free? room seat)
    (and (exact-nonnegative-integer? seat)
         (< seat +table-seats+)
         (not (vector-ref (room-seats (game-room-name room) (game-room-members room)) seat))))

  ;; #f when the table is full: the bot is released, not left dangling.
  ;; 'seat-taken when the seat asked for has someone in it, so a second tap on
  ;; a seat that has just filled doesn't seat another bot somewhere else. That is
  ;; checked again as the bot sits down: it takes a moment to come, and
  ;; everyone who tapped meanwhile has one on the way too.
  (define (add-bot-to-game-room room-name (seat #f))
    (let ((room (find-room-by-name room-name)))
      (cond
        ((not room) #f)
        ((and seat (not (seat-free? room seat))) 'seat-taken)
        (else
         (let* ((bot (create-bot-user))
                (result (add-user-to-game-room room bot seat)))
           (unless (pair? result) (release-user bot))
           result)))))

  ;; takes a member off the table as it is now (someone else may just have
  ;; joined); returns the members left
  (define (room-remove-member! room leaving)
    (update-room! room (λ (members target) (values (remq leaving members) target))))

  (define (room-set-target! room requested-target)
    (update-room! room (λ (members _) (values members (sane-target requested-target)))))

  (define (update-room! room change)
    (match room
      ((game-room host name _ _)
       (call-with-semaphore
        *join-lock*
        (λ ()
          (let ((current (hash-ref *game-rooms* (user-email host) room)))
            (let-values (((members target) (change (game-room-members current)
                                                   (game-room-target current))))
              (hash-set! *game-rooms* (user-email host) (game-room host name members target))
              members)))))))

  ;; Under the lock, or a bot sitting down at this moment could put the table
  ;; back. Its seating goes with it: a later table may have the same name.
  (define (close-room! room)
    (match room
      ((game-room host name _ _)
       (call-with-semaphore
        *join-lock*
        (λ ()
          (hash-remove! *game-rooms* (user-email host))
          (hash-remove! *seat-plans* name))))))

  ;; every room a user (by email, symbol or string) is currently seated in
  (define (rooms-with-member email)
    (filter (λ (room)
              (match room
                ((game-room _ _ members _)
                 (findf (λ (m) (email=? (user-email m) email)) members))))
            (hash-values *game-rooms*))))



;; Game

(module game racket
  (provide *game-custodian*
           start-game
           start-online-match
           reserve-online-match!
           release-online-match!
           send-datum
           send-datum-to-all
           request-leave!
           user-in-running-game?
           paused-email
           user-in-paused-match?
           match-running?
           paused-room?
           abandon-paused-match!
           rejoin-snapshot
           broadcast-emote
           broadcast-room-list!
           restore-live-matches!)

  (require net/rfc6455)
  (require racket/async-channel)
  (require racket/list)

  (require (submod ".." basics))
  (require (submod ".." outbox))
  (require (submod ".." user))
  (require (submod ".." room))
  (require "./game.rkt")
  (require (rename-in (only-in "./client.rkt" choose-trump-suit)
                      (choose-trump-suit longest-suit)))
  (require "./storage.rkt")

  ;; home for threads that outlive the connection whose message spawned them
  (define *game-custodian* (make-custodian))

  ;; running games: room name → players in seat order
  (define *running-games* (make-hash))

  ;; suspended solo-vs-bot matches: email string → paused snapshot alist
  (define *paused-matches* (make-hash))
  (define *paused-lock* (make-semaphore 1))
  (define (with-paused-lock thunk)
    (call-with-semaphore *paused-lock* thunk))

  ;; emails currently being resumed from pause: suppress live sends until
  ;; rejoin-snapshot replies so clients get one clean GameSnapshot
  (define *resuming-emails* (make-hash))
  (define *resume-waiters* (make-hash))
  (define *pause-sweeper-started?* (box #f))

  ;; Play online matches, by room name. They never pass through
  ;; *game-rooms*, so they are never listed and nobody can join one; a seat
  ;; lost in one goes straight to a bot (see lose-seat!).
  (define *online-games* (make-hash))

  (define (online-game? name) (hash-ref *online-games* name #f))

  (define (match-running? name) (and (hash-ref *running-games* name #f) #t))

  ;; online matches are always Quick
  (define +online-target+ 2)

  (define +max-players+ 4)

  ;; game points a team needs to take the match: the table's own choice
  ;; (quick 2 / classic 6), with the MATCH-TARGET environment variable as a
  ;; test override (same pattern as GAME-PORT)
  (define (match-target room-target)
    (env-number "MATCH-TARGET" (or room-target +match-target+)))

  ;; how long a dead socket may wait for its owner to come back before the
  ;; match is abandoned (or suspended, for solo-vs-bot); RECONNECT-GRACE
  ;; (seconds) is the test hook
  (define (grace-seconds) (env-number "RECONNECT-GRACE" 45))

  ;; how long a suspended solo-vs-bot match stays resumable after the human
  ;; disconnects (default 6 hours). SOLO-PAUSE-SECONDS is the test hook.
  (define (solo-pause-seconds) (env-number "SOLO-PAUSE-SECONDS" (* 6 3600)))

  ;; how long a player has to play a card before the server plays a random
  ;; legal one for them, so one player who walks away can't hold up the
  ;; table; TURN-SECONDS is the test hook
  (define (turn-seconds) (env-number "TURN-SECONDS" 30))

  ;; the same for the rest of a match. BID-SECONDS: to bid, then the server
  ;; passes (or opens at 16, as the opener can't pass). TRUMP-SECONDS: to choose
  ;; the trump, then the server takes the longest suit, as a bot would.
  ;; NEXT-HAND-SECONDS: for the host to deal, then the next hand deals itself.
  (define (bid-seconds) (env-number "BID-SECONDS" 45))
  (define (trump-seconds) (env-number "TRUMP-SECONDS" 45))
  (define (next-hand-seconds) (env-number "NEXT-HAND-SECONDS" 60))

  (define (email-key e)
    (format "~a" e))

  (struct exn:solo-suspend exn:fail (email) #:transparent)
  (struct exn:match-abort exn:fail (reason email) #:transparent)

  (define (raise-abort reason msg [email #f])
    (raise (exn:match-abort msg (current-continuation-marks) reason email)))

  (define (user-in-running-game? email)
    (for/first ([(name players) (in-hash *running-games*)]
                #:when (findf (λ (p) (email=? (user-email p) email)) players))
      name))

  ;; email → (cons connection ms): which connection of theirs was seen to have
  ;; ended, and when
  (define *gone-since* (make-hash))
  ;; emails that asked to leave: no grace, their seat is lost at once (lose-seat!)
  (define *leavers* (make-hash))

  ;; --- table emotes ---
  ;; a fixed vocabulary (anything else is dropped) and a short per-player
  ;; gap so the table cannot be flooded. It must stay under what a player
  ;; can tap, because clients show an emote as it's tapped: see EMOTE_GAP_MS.

  (define +emotes+ '(nice ouch wow think laugh fire))
  (define *last-emote* (make-hash))

  (define (broadcast-emote email emote)
    (cond
      ((not (memq emote +emotes+)) 'invalid-emote)
      (else
       (let ((name (user-in-running-game? email)))
         (cond
           ;; a bare symbol: clients must Ignore this, never confuse it
           ;; with the rejoin flow's (no-running-game) reply
           ((not name) 'not-in-a-game)
           (else
            (let ((now (now-ms))
                  (last (hash-ref *last-emote* email 0)))
              (cond
                ((< (- now last) 200) 'emote-throttled)
                (else
                 (hash-set! *last-emote* email now)
                 (let* ((players (hash-ref *running-games* name))
                        (seat (index-where players
                                           (λ (p) (email=? (user-email p) email)))))
                   (send-datum-to-all players `(emote-played ,seat ,emote))
                   'emote-sent))))))))))

  (define (request-leave! email)
    (hash-set! *leavers* email #t))

  (define (forget-liveness! players)
    (for-each (λ (player)
                (hash-remove! *gone-since* (user-email player))
                (hash-remove! *leavers* (user-email player)))
              players))

  (define (human? u) (not (bot-user? u)))

  (define (solo-human-match? players)
    (= (count human? players) 1))

  (define (solo-human-disconnected? players)
    (and (solo-human-match? players)
         (let ((human (findf human? players)))
           (and human (ws-conn-closed? (user-connection human))))))

  ;; the deal button (and other host duties) belong to the original host
  ;; while their seat is still human; a botted host seat passes the duty
  ;; to the first human in seat order
  (define (acting-host players fallback)
    (if (and fallback (human? fallback) (memq fallback players))
        fallback
        (or (findf human? players) fallback)))

  ;; Where a player stands: 'here, 'away (their connection has ended, and their
  ;; grace runs), 'lost (it ran out) or 'left (they walked out). Tells the table
  ;; when they drop and when they are back.
  (define (seat-presence! players player)
    (let* ((email (user-email player))
           (connection (user-connection player))
           (gone (hash-ref *gone-since* email #f)))
      (cond
        ((hash-ref *leavers* email #f) 'left)
        ((not (ws-conn-closed? connection))
         (when gone
           ;; the seat's socket is alive again (connect-user rebound it)
           (hash-remove! *gone-since* email)
           (send-datum-to-all players `(player-reconnected ,email)))
         'here)
        ;; another connection than last time: they were back for a moment
        ((not (and gone (eq? (car gone) connection)))
         (hash-set! *gone-since* email (cons connection (now-ms)))
         (send-datum-to-all players `(player-disconnected ,email ,(grace-seconds)))
         'away)
        ((> (- (now-ms) (cdr gone)) (* 1000 (grace-seconds))) 'lost)
        (else 'away))))

  ;; called from every 1s wait poll. A seat lost for good (its owner left, or
  ;; stayed dead past the grace window) goes to the abandonment flow, which either
  ;; converts it to a bot or raises to end the match. In a solo-vs-bot match,
  ;; an accidental disconnect past grace suspends the match instead of
  ;; aborting so the player can auto-rejoin later. Bots get no grace:
  ;; their sockets only close when the server releases them.
  (define (check-liveness! players)
    (for-each
     (λ (player)
       (let ((email (user-email player)))
         (cond
           ((bot-user? player)
            (hash-remove! *leavers* email) ; junk flag on a bot seat
            (when (ws-conn-closed? (user-connection player))
              (raise-abort 'bot-died (format "bot ~a died" email))))
           (else
            (case (seat-presence! players player)
              ((left) (lose-seat! players player 'leave))
              ((lost)
               (if (and (solo-human-match? players)
                        (> (solo-pause-seconds) 0))
                   (raise (exn:solo-suspend
                           (format "suspending solo match for ~a" email)
                           (current-continuation-marks)
                           email))
                   (lose-seat! players player 'disconnect-timeout))))))))
     players))

  ;; are all of these gone for good: neither here nor inside their grace?
  (define (all-gone? players some)
    (andmap (λ (presence) (memq presence '(left lost)))
            (map (λ (player) (seat-presence! players player)) some)))

  ;; a human seat is gone for good. When every other human is too, the match
  ;; simply closes; otherwise the survivors are told who abandoned and choose
  ;; between a bot replacement and ending the match (first answer wins).
  (define (lose-seat! players lost reason)
    (let* ((lost-email (user-email lost))
           (seat (seat-of players lost))
           (others (filter (λ (p) (and (human? p) (not (eq? p lost)))) players)))
      ;; either way this seat's liveness flags are spent
      (hash-remove! *leavers* lost-email)
      (hash-remove! *gone-since* lost-email)
      (when (all-gone? players others)
        (raise-abort reason
                     (format "player ~a abandoned the match" lost-email)
                     lost-email))
      (cond
        ((online-game? (user-in-running-game? lost-email))
         ;; Strangers online: a bot takes the seat at once, no vote. It needs a
         ;; moment to connect, and whoever left doesn't wait for it.
         (when (eq? reason 'leave)
           (free-leaver! lost)
           (hash-remove! *leavers* (user-email lost)))
         (replace-seat! players seat lost reason))
        (else (abandon-gate! players seat lost others reason)))))

  (define (seat-of players player)
    (index-where players (λ (p) (eq? p player))))

  ;; Someone walked out while the table can't give their seat away yet: they are
  ;; free at once, and the seat waits as one whose player has left. If that fails,
  ;; they are held until the seat is dealt with.
  (define (free-leaver! leaver)
    (define email (user-email leaver))
    (define room (user-in-running-game? email))
    (hash-set! *leavers* email #t)
    (when (with-handlers ((exn:fail? (λ (e)
                                       (displayln (format "can't free ~a yet: ~a"
                                                          (log-name email) (error-text e)))
                                       #f)))
            (step-out! leaver))
      (hash-set! *leavers* (user-email leaver) #t)
      (hash-remove! *leavers* email)
      (hash-remove! *gone-since* email)
      ;; nor may a restart bring them back into it
      (let ((row (findf (λ (row) (equal? (snap-ref row 'room) room)) (load-live-matches))))
        (when row
          (save-live-match!
           room
           (for/list ((field row))
             (if (eq? (car field) 'members)
                 (cons 'members (for/list ((member (cdr field)))
                                  (if (email=? (car member) email) (cons (car member) #t) member)))
                 field)))))))

  ;; the private-table vote: replace the lost seat with a bot or end the match.
  ;; It is called off when the missing player comes back first, unless they had
  ;; left on purpose. A voter who drops keeps their usual grace, and is asked
  ;; again when they rejoin (see rejoin-snapshot). Anyone who leaves meanwhile is
  ;; free, and their seat comes up once this one is decided.
  (define (abandon-gate! players seat lost voters reason)
    (define (left? player) (hash-ref *leavers* (user-email player) #f))
    ;; still the user struct their connection belongs to?
    (define (held? player) (eq? (get-user-by-email (user-email player)) player))
    (when (eq? reason 'leave) (free-leaver! lost))
    (let* ((state (match-state-of (user-email lost)))
           (kept (filter-not vote-message? (append-map waiting-messages! voters))))
      (define (set-vote! vote)
        (with-vote-lock (λ () (when state (set-match-state-vote! state vote)))))
      (define (ask!) (set-vote! (list seat (user-email lost) (and (left? lost) #t))))
      (ask!)
      (send-datum-to-all players `(seat-abandoned ,seat ,(user-email lost)))
      (let decision-loop ((kept kept))
        (let* ((message (apply sync/timeout 1 (map user-comm voters)))
               (back? (not (or (left? lost) (ws-conn-closed? (user-connection lost)))))
               (answer (and (vote-message? message) (car message))))
          (define (settle!)
            (set-vote! #f)
            (hash-remove! *leavers* (user-email lost))
            ;; what the others were sent for the game itself still counts
            (for ((m kept))
              (let ((voter (findf (λ (p) (email=? (user-email p) (cadr m))) voters)))
                (when voter (async-channel-put (user-comm voter) m)))))
          ;; before the match goes on: the seats of those who left meanwhile
          (define (next-seat!)
            (when (ormap left? voters) (check-liveness! players)))
          (cond
            (back?
             (settle!)
             (keep-seat! players seat lost)
             (next-seat!))
            ((eq? answer 'replace-with-bot)
             (let ((reason (if (left? lost) 'leave reason)))
               (settle!)
               (replace-seat! players seat lost reason)
               (next-seat!)))
            ((eq? answer 'close-game)
             (settle!)
             (raise-abort 'leave
                          (format "the table ended the match after ~a left"
                                  (user-email lost))
                          (user-email lost)))
            ;; deciders can go for good too; with nobody left to answer, close
            ((all-gone? players voters)
             (settle!)
             (raise-abort reason
                          "everyone left during the abandon decision"
                          (user-email lost)))
            (else
             (for ((player (cons lost voters)) #:when (and (left? player) (held? player)))
               (free-leaver! player)
               (when (eq? player lost) (ask!)))
             (decision-loop (if message (append kept (list message)) kept))))))))

  (define (vote-message? message)
    (and (pair? message) (memq (car message) '(replace-with-bot close-game)) #t))

  ;; takes everything out of a player's channel
  (define (waiting-messages! player)
    (let loop ((messages '()))
      (let ((message (async-channel-try-get (user-comm player))))
        (if message
            (loop (cons message messages))
            (reverse messages)))))

  ;; The player who was missing is back in time. seat-replaced is what closes the
  ;; vote in every app, so it goes out with the same player in the seat.
  (define (keep-seat! players seat player)
    (displayln (format "~a is back before the vote was decided" (log-name (user-email player))))
    (send-datum-to-all players
                       `(seat-replaced ,seat ,(user-email player) ,(map user-email players)))
    (send-datum-to-all players `(player-reconnected ,(user-email player))))

  ;; players a bot took over from while they were disconnected, by email string.
  ;; They are told so if they come back within a day.
  (define *taken-over* (make-hash))

  (define (remember-taken-over! email)
    (remember-for-a-day! *taken-over* (email-key email) #t))

  ;; the seat lives on under a bot: same struct, channel, and hand — new
  ;; identity and brain. The bot is privately re-dealt its current cards
  ;; and, when the game is waiting on this very seat, re-asked the pending
  ;; request so play resumes by itself. Nothing changes for a player who
  ;; dropped and has come back at the last moment.
  (define (replace-seat! players seat lost reason)
    (let* ((left? (eq? reason 'leave))
           (lost-email (user-email lost))
           (bot-name (convert-to-bot! lost #:left? left?)))
      (cond
        ((not bot-name) (keep-seat! players seat lost))
        (else
         (let ((state (match-state-of bot-name)))
           (unless left? (remember-taken-over! lost-email))
           (displayln (format "seat ~a taken over by ~a" seat bot-name))
           (send-datum lost `(hand ,bot-name ,(user-hand lost)))
           (send-datum-to-all players
                              `(seat-replaced ,seat ,bot-name
                                              ,(map user-email players)))
           (when (and state (awaited? state seat))
             (send-datum lost (cdr (match-state-awaiting state)))))))))

  ;; the live "open tables" push: everyone connected who is neither seated
  ;; at a table nor playing a match sees room changes as they happen
  (define (broadcast-room-list!)
    (let ((rooms `(active-rooms ,(get-active-rooms))))
      (for-each (λ (email)
                  (let ((u (get-user-by-email email)))
                    (when (and u
                               (human? u)
                               (not (user-in-running-game? email))
                               (null? (rooms-with-member email)))
                      (send-datum u rooms))))
                (get-connected-users-email))))

  ;; --- live match view, for reconnecting clients ---
  ;;
  ;; The game thread keeps this current as it plays; rejoin-snapshot reads
  ;; it from a dispatch thread. stage: bidding | choosing-trump | playing |
  ;; between-hands. awaiting: (seat . request-message) while the game waits
  ;; on someone. trick entries: (list seat card counts-as-trump?).
  (struct match-state (players
                       target
                       [hand-number #:mutable]
                       [evens #:mutable]
                       [odds #:mutable]
                       [stage #:mutable]
                       [high-bid #:mutable]   ; (value . seat) or #f
                       [bid-result #:mutable] ; (value . seat) once the auction ends
                       [trump-suit #:mutable]
                       [trump-exposed? #:mutable]
                       [trick #:mutable]
                       [trick-leader #:mutable]
                       [points #:mutable]       ; alist seat → card points taken
                       [tricks-taken #:mutable] ; alist seat → tricks taken
                       [last-result #:mutable]  ; hand-result body, between hands
                       [awaiting #:mutable]
                       ;; this hand's tricks as the table gathers them:
                       ;; (winner-seat . cards), in the order they were won
                       [won-tricks #:mutable]
                       ;; the last hand's tricks gathered up, for the next
                       ;; deal; #f before the first hand (a fresh pack)
                       [next-deck #:mutable]
                       ;; when the awaited bid, trump, card or next hand is due
                       ;; (now-ms), or #f while nobody is on the clock
                       [turn-deadline #:mutable]
                       ;; (list seat email left?) while the table votes on a lost
                       ;; seat, or #f; changed only under the vote lock
                       [vote #:mutable]
                       ;; hands won so far, (evens . odds), or #f when a match
                       ;; saved by an older server didn't say
                       [hands-won #:mutable]
                       ;; when check-liveness! last ran while someone was asked. Kept
                       ;; here, so that wrong answers in quick succession, each of
                       ;; them asked again, can't put it off.
                       [checked-at #:auto #:mutable])
    #:auto-value 0)

  ;; room name → match-state
  (define *match-states* (make-hash))

  (define (match-state-of email)
    (let ((name (user-in-running-game? email)))
      (and name (hash-ref *match-states* name #f))))

  ;; is the game waiting on this seat?
  (define (awaited? state seat)
    (let ((awaiting (match-state-awaiting state)))
      (and awaiting (equal? (car awaiting) seat))))

  ;; A returning voter is sent the snapshot and then the question. The vote ends
  ;; under the same lock, so its outcome always reaches them after both.
  (define *vote-lock* (make-semaphore 1))
  (define (with-vote-lock thunk) (call-with-semaphore *vote-lock* thunk))

  ;; whole seconds until the deadline, or #f without one
  (define (seconds-left state)
    (let ((deadline (match-state-turn-deadline state)))
      (and deadline (seconds-until deadline))))

  (define (announce-clock! players state seat)
    (let ((left (seconds-left state)))
      (when left
        (send-datum-to-all players `(turn-timer ,seat ,left)))))

  ;; Asks a seat for its bid, trump or card: turn (if any) and the clock to
  ;; the table, the request to the player. One deadline per turn: a rejected
  ;; answer is asked for again with the time that is left. Returns whether
  ;; this is a new turn.
  (define (ask-seat! players seat state request seconds #:turn? (turn? #t))
    (let ((player (list-ref players seat))
          (new? (not (awaited? state seat))))
      ;; an answer sent too late for the last turn must not become this one's
      (drain-comm! player)
      (when new?
        (set-match-state-turn-deadline!
         state
         (and (turn-timed? (user-email player)) (+ (now-ms) (* 1000 seconds)))))
      (set-match-state-awaiting! state (cons seat request))
      (when turn? (send-datum-to-all players `(turn ,seat)))
      (announce-clock! players state seat)
      (send-datum player request)
      new?))

  (define (stop-asking! state)
    (set-match-state-awaiting! state #f)
    (set-match-state-turn-deadline! state #f))

  (define (time-out! players seat)
    (displayln (format "~a ran out of time" (log-name (user-email (list-ref players seat)))))
    (send-datum-to-all players `(timed-out ,seat)))

  (define (fresh-seat-alist)
    (map (λ (seat) (cons seat 0)) (range +max-players+)))

  (define (reset-state-for-hand! state hand-number first-seat)
    (set-match-state-hand-number! state hand-number)
    (set-match-state-stage! state 'bidding)
    (set-match-state-high-bid! state #f)
    (set-match-state-bid-result! state #f)
    (set-match-state-trump-suit! state #f)
    (set-match-state-trump-exposed?! state #f)
    (set-match-state-trick! state '())
    (set-match-state-trick-leader! state first-seat)
    (set-match-state-points! state (fresh-seat-alist))
    (set-match-state-tricks-taken! state (fresh-seat-alist))
    (set-match-state-last-result! state #f)
    (set-match-state-awaiting! state #f)
    (set-match-state-turn-deadline! state #f)
    (set-match-state-won-tricks! state '()))

  (define (alist-add alist key delta)
    (map (λ (entry)
           (if (equal? (car entry) key)
               (cons key (+ (cdr entry) delta))
               entry))
         alist))

  ;; a completed trick folds into points/tricks and the winner leads next
  (define (note-play! state seat card)
    (cond
      ((eq? card 'expose-trump)
       (set-match-state-trump-exposed?! state #t))
      (else
       (let* ((trump? (and (match-state-trump-exposed? state)
                           (equal? (card-suit card)
                                   (match-state-trump-suit state))))
              (trick (append (match-state-trick state)
                             (list (list seat card trump?)))))
         (cond
           ((= (length trick) +max-players+)
            (let ((winner (trick-winner trick))
                  (trick-points (apply + (map (compose1 card-point second) trick))))
              (set-match-state-points!
               state (alist-add (match-state-points state) winner trick-points))
              (set-match-state-tricks-taken!
               state (alist-add (match-state-tricks-taken state) winner 1))
              (set-match-state-trick-leader! state winner)
              (set-match-state-won-tricks!
               state (append (match-state-won-tricks state)
                             (list (cons winner (map second trick)))))
              (set-match-state-trick! state '())))
           (else (set-match-state-trick! state trick)))))))

  ;; queue data for a player (see the outbox module): this never waits, and a
  ;; dead member must not break a broadcast
(define send-datum
  (λ (player data)
    (unless (hash-ref *resuming-emails* (email-key (user-email player)) #f)
      (displayln (format "sending ~a to ~a" (message-type data)
                         (log-name (user-email player))))
      (with-handlers ((exn:fail? (λ (e)
                                   (displayln (format "send to ~a failed: ~a"
                                                      (log-name (user-email player))
                                                      (error-text e))))))
        (send-as-seen! (user-connection player) (user-email player) data)))))

(define send-datum-to-all
  (λ (players data)
    (for-each (λ (player)
                (send-datum player data))
              players)))

  ;; deals a packet of four cards to everyone, the first bidder first,
  ;; mutating the shared user structs so the rejoin snapshot always sees
  ;; live hands. Sends are best-effort: a player inside their reconnect
  ;; grace window misses the live deal and is caught up by the snapshot.
  (define distribute-cards-to-players
    (λ (players first-seat deck)
      (match/values
          (deal-packets deck 4)
        [(new-cards-for-players remaining-deck)
         (for-each (λ (new-cards player)
                     (send-datum player `(hand ,(user-email player) ,new-cards))
                     (set-user-hand! player (append (user-hand player) new-cards)))
                   new-cards-for-players
                   (append (drop players first-seat) (take players first-seat)))
         remaining-deck])))

  ;; next message of the expected kind from this player's channel; other
  ;; messages are dropped. Once a second the liveness check runs over the
  ;; whole table, so leavers abort at once and dropped players get their
  ;; grace window whether or not it is their turn.
  ;; Once the match's turn-deadline passes, on-timeout makes the message, as if
  ;; the player had sent it; on-seen answers a turn-seen. While the sole human
  ;; in a solo-vs-bot match is disconnected, the clock pauses so random cards
  ;; are not played while they are away, and it stops for a vote.
  (define (receive-datum player expected-tag players state
                         #:on-timeout on-timeout
                         #:on-seen (on-seen #f))
    (let* ((key (email-key (user-email player)))
           (waiter (hash-ref *resume-waiters* key #f)))
      (when waiter
        (hash-remove! *resume-waiters* key)
        (async-channel-put waiter #t)))
    (receive-from (λ () player) expected-tag players state
                  #:on-timeout on-timeout #:on-seen on-seen))

  ;; the same from whoever current-player says, as that can change on the way
  (define (receive-from current-player expected-tag players state
                        #:on-timeout on-timeout
                        #:on-seen (on-seen #f))
    (let loop ((checked (now-ms)))
      (let* ((player (current-player))
             (now (now-ms))
             (check-at (+ (match-state-checked-at state) 1000))
             (paused? (solo-human-disconnected? players))
             (deadline (and (not paused?) (match-state-turn-deadline state))))
        (cond
          ((and deadline (>= now deadline)) (on-timeout))
          ((>= now check-at)
           (check-liveness! players)
           (let ((stopped (- (now-ms) (if paused? checked now)))
                 (deadline (match-state-turn-deadline state)))
             (when (and deadline (or paused? (> stopped 500)))
               (set-match-state-turn-deadline! state (+ deadline stopped)))
             (when (and (not paused?)
                        (or (> stopped 500) (not (eq? player (current-player)))))
               (announce-clock! players state (seat-of players (current-player)))))
           (set-match-state-checked-at! state (now-ms))
           (loop (now-ms)))
          (else
           (let ((message (sync/timeout (/ (- (min check-at (or deadline check-at)) now) 1000.0)
                                        (user-comm player))))
             (cond
               ((not message) (loop checked))
               ((and on-seen (pair? message) (eq? (car message) 'turn-seen))
                (on-seen)
                (loop checked))
               ((and (pair? message) (equal? (car message) expected-tag))
                message)
               (else
                (displayln (format "ignoring unexpected ~a from ~a"
                                   (message-type message)
                                   (log-name (user-email player))))
                (loop checked)))))))))

  ;; runs the auction; first-seat opens. returns (cons winning-bid winner-index)
  (define perform-bidding
    (λ (players first-seat state)
      (start-bidding (λ (player-index min-bid)
                       (let ((player (list-ref players player-index)))
                         (ask-seat! players player-index state
                                    `(request-bid ,min-bid) (bid-seconds))
                         (caddr (receive-datum
                                 player 'put-bid players state
                                 #:on-timeout
                                 (λ ()
                                   (time-out! players player-index)
                                   ;; only the opener is asked for the least bid
                                   `(put-bid ,(user-email player)
                                             ,(if (= min-bid +min-bid+) +min-bid+ 'pass)))))))
                     (λ (player-index bid-value)
                       (stop-asking! state)
                       (unless (equal? bid-value 'pass)
                         (set-match-state-high-bid! state (cons bid-value player-index)))
                       (send-datum-to-all players
                                          `(bid-placed ,player-index ,bid-value)))
                     (λ (player-index error-msg offending-value)
                       (send-datum (list-ref players player-index)
                                   `(error ,error-msg)))
                     #:first-player first-seat)))

  ;; player index is the index of the player who won the bid and will choose the trump
  (define choose-trump-suit
    (λ (players player-index state)
      (let ((bidder (list-ref players player-index))
            (chosen-for-them? #f))
        (ask-seat! players player-index state '(choose-trump) (trump-seconds) #:turn? #f)
        (let ([selected-trump-suit
               (caddr (receive-datum
                       bidder 'selected-trump players state
                       #:on-timeout
                       (λ ()
                         (set! chosen-for-them? #t)
                         (time-out! players player-index)
                         `(selected-trump ,(user-email bidder)
                                          ,(longest-suit (user-hand bidder))))))])
          (stop-asking! state)
          (set-match-state-trump-suit! state selected-trump-suit)
          (for ((player players))
            (send-datum player (if (eq? player bidder)
                                   `(trump-selected ,selected-trump-suit)
                                   '(trump-selected))))
          (when (and chosen-for-them? (human? bidder)
                     (< (or (user-protocol (user-email bidder)) 0) TRUMP-SUIT-PROTOCOL))
            (send-datum bidder (snapshot-for bidder)))
          selected-trump-suit))))

  ;; Clients before protocol 3 don't read the suit in the bidder's
  ;; trump-selected, as they always chose it themselves. A snapshot is the only
  ;; message that tells them.
  (define TRUMP-SUIT-PROTOCOL 3)

  ;; one complete hand: deal 4, auction, concealed trump, deal 4 more, eight
  ;; tricks. first-seat opens the bidding and leads the first trick.
  ;; returns (values points-won bid-value bid-winner)
  (define play-one-hand
    (λ (players first-seat state)
      (let* ((gathered (match-state-next-deck state))
             (deck (distribute-cards-to-players
                    players first-seat
                    ;; a match's first hand gets a new pack; after that the
                    ;; dealer gives the gathered tricks a quick shuffle and
                    ;; the cut is made for them
                    (if (and gathered (valid-deck? gathered))
                        (casual-shuffle gathered)
                        (fresh-deck))))
             (bid-result (perform-bidding players first-seat state)))
        (set-match-state-bid-result! state bid-result)
        (set-match-state-stage! state 'choosing-trump)
        (let ((trump-suit (choose-trump-suit players (cdr bid-result) state)))
          (send-datum-to-all players `(bid-result ,bid-result))
          (distribute-cards-to-players players first-seat deck)
          (set-match-state-stage! state 'playing)
          (let* ((exposer #f) ; the seat that just called for the trump, until it plays
                 (seen-by #f) ; the latest a turn-seen may move the deadline to, or #f
                 (points-won
                 (play-game (map user-hand players)
                            trump-suit
                            (λ (player-index cards-in-round game-state)
                              (let ((player (list-ref players player-index))
                                    (request `(play-card . ((cards-played . ,cards-in-round)
                                                            (game-state . ,game-state))))
                                    (seconds (turn-seconds)))
                                (when (ask-seat! players player-index state request seconds)
                                  (set! seen-by (+ (now-ms) (* 2000 seconds))))
                                (caddr
                                 (receive-datum
                                  player 'card-played players state
                                  ;; The app shows a turn only once the cards before it
                                  ;; have landed, which can take seconds: its turn-seen
                                  ;; starts the clock again from there, once a turn and
                                  ;; never past twice the time from the request.
                                  #:on-seen
                                  (λ ()
                                    (when (and seen-by (match-state-turn-deadline state))
                                      (set-match-state-turn-deadline!
                                       state (min (+ (now-ms) (* 1000 seconds)) seen-by))
                                      (set! seen-by #f)
                                      (announce-clock! players state player-index)))
                                  #:on-timeout
                                  (λ ()
                                    (let* ((options (legal-plays
                                                     (user-hand player)
                                                     (cdr (assoc 'first-suit game-state))
                                                     cards-in-round
                                                     (and (equal? exposer player-index)
                                                          trump-suit)))
                                           (card (list-ref options (random (length options)))))
                                      (time-out! players player-index)
                                      `(card-played ,(user-email player) ,card)))))))
                            ;; broadcast accepted plays only — clients
                            ;; render every played message they see
                            #:notify-play
                            (λ (player-index card)
                              (set! exposer (and (eq? card 'expose-trump) player-index))
                              (stop-asking! state)
                              (note-play! state player-index card)
                              (unless (eq? card 'expose-trump)
                                (let ((player (list-ref players player-index)))
                                  (set-user-hand! player
                                                  (remove card (user-hand player)))))
                              ;; Exposure is public information from this
                              ;; instant onward. Carry the suit on the same
                              ;; table-wide event so spectators do not have
                              ;; to wait for their own private play request
                              ;; to learn it. Keeping the `played` envelope
                              ;; preserves compatibility with bot clients.
                              (send-datum-to-all
                               players
                               (if (eq? card 'expose-trump)
                                   `(played ,player-index expose-trump ,trump-suit)
                                   `(played ,player-index ,card))))
                            #:error-func
                            (λ (player-index error-msg)
                              (send-datum (list-ref players player-index)
                                          `(error ,error-msg)))
                            #:first-leader first-seat)))
            ;; pick the tricks up for the next deal
            (let ((next (gather-tricks (match-state-won-tricks state))))
              (set-match-state-next-deck! state (and (valid-deck? next) next)))
            (send-datum-to-all players `(points-won ,points-won))
            (values points-won (car bid-result) (cdr bid-result)))))))

  ;; empty a player's channel of stale messages (e.g. the second half of a
  ;; double-clicked "next hand")
  (define (drain-comm! player)
    (when (async-channel-try-get (user-comm player))
      (drain-comm! player)))

  ;; between-hands gate: block until the acting host asks for the next
  ;; deal (recomputed every tick — the original host's seat may have been
  ;; botted, passing the deal button to the next human). The decider's
  ;; channel was drained *before* hand-result went out, so whatever
  ;; arrives now is a real click. Liveness gives dropped players their
  ;; grace and routes abandonments through the replacement flow. The hand
  ;; deals itself when NEXT-HAND-SECONDS run out; every client can show a deal
  ;; it didn't ask for, so there is no app too old for this one.
  (define (wait-for-next-hand host players state)
    (define (decider) (acting-host players host))
    (set-match-state-turn-deadline! state (+ (now-ms) (* 1000 (next-hand-seconds))))
    (announce-clock! players state (seat-of players (decider)))
    (receive-from decider 'next-hand players state
                  #:on-timeout (λ ()
                                 (displayln "nobody dealt the next hand: dealing it")
                                 'dealt))
    (void))

  ;; a match is over, won or abandoned: free the table name, the state
  ;; views, the resume row on disk, the bots, and any seat whose owner is
  ;; no longer connected
  (define (end-match! name members)
    ;; a friends' table's invite link now says its match is over
    (unless (online-game? name) (remember-ended-room! name 'finished))
    (clear-live-match! name)
    (forget-match! name members))

  ;; This much is all when a solo-vs-bot match is suspended on disconnect: its
  ;; row stays on disk and in *paused-matches*, and the 3 bots and the dropped
  ;; user struct go, so no idle sockets/threads stay pinned.
  (define (forget-match! name members)
    (hash-remove! *running-games* name)
    (hash-remove! *online-games* name)
    (hash-remove! *match-states* name)
    (forget-liveness! members)
    (for-each (λ (member)
                (hash-remove! *last-emote* (user-email member))
                (cond
                  ((bot-user? member) (release-user member))
                  ((ws-conn-closed? (user-connection member))
                   (remove-user (user-email member)))))
              members))

  ;; everything a restart needs to pick a match back up at the top of the
  ;; hand it was in: who sits where (and which seats are bots), the hand
  ;; number, the running game points, and the gathered deck the next hand
  ;; is shuffled from (#f before the first hand)
  (define (live-snapshot room started hand evens odds members target deck hands-won)
    `((room . ,room)
      (online . ,(online-game? room))
      (started . ,started)
      (hand . ,hand)
      (evens . ,evens)
      (odds . ,odds)
      (target . ,target)
      (members . ,(map (λ (m) (cons (user-email m) (bot-user? m))) members))
      (deck . ,deck)
      (hands-won . ,hands-won)))

  ;; the hands won in a saved match, or #f when an older server saved it
  ;; without them; before the second hand there are none anyway
  (define (saved-hands-won snap)
    (if (= (snap-ref snap 'hand 1) 1)
        (cons 0 0)
        (snap-ref snap 'hands-won)))

  ;; as clients get it: ((evens . n) (odds . n)), by server seat, or #f
  (define (hands-won-body hands-won)
    (and hands-won
         `((evens . ,(car hands-won)) (odds . ,(cdr hands-won)))))

  (define (paused-snapshot room started hand evens odds members target deck hands-won
                           paused-at platform stage paused-hand humans-at-start)
    (append (live-snapshot room started hand evens odds members target deck hands-won)
            `((paused . #t)
              (paused-at . ,paused-at)
              (platform . ,platform)
              (stage . ,stage)
              (paused-hand . ,paused-hand)
              (humans-at-start . ,humans-at-start))))

  (define (snap-ref snap key [default #f])
    (let ((entry (assq key snap)))
      (if entry (cdr entry) default)))

  (define (paused-expired? snap [now (current-seconds)])
    (let ((paused-at (snap-ref snap 'paused-at 0)))
      (>= (- now paused-at) (solo-pause-seconds))))

  (define (expire-paused-snapshot! snap reason)
    (let* ((room (snap-ref snap 'room))
           (online? (snap-ref snap 'online #f))
           (started (snap-ref snap 'started (current-seconds)))
           (paused-at (snap-ref snap 'paused-at (current-seconds)))
           (platform (snap-ref snap 'platform "unknown"))
           (target (snap-ref snap 'target +match-target+))
           (stage (snap-ref snap 'stage 'unknown))
           (paused-hand (snap-ref snap 'paused-hand (snap-ref snap 'hand 1)))
           (humans (snap-ref snap 'humans-at-start 1))
           (dur (max 0 (- paused-at started))))
      (unless online? (remember-ended-room! room 'finished))
      (clear-live-match! room)
      (record-match-outcome! (list platform) 'abandoned)
      (record-abandonment! platform (if online? 'online 'private)
                           target humans paused-hand stage reason dur)))

  (define (sweep-expired-paused-matches!)
    (let ((expired
           (with-paused-lock
            (λ ()
              (let ((now (current-seconds))
                    (gone '()))
                (for ([(key snap) (in-hash *paused-matches*)])
                  (when (paused-expired? snap now)
                    (set! gone (cons (cons key snap) gone))))
                (for ([item gone])
                  (hash-remove! *paused-matches* (car item)))
                (map cdr gone))))))
      (for-each (λ (snap)
                  (displayln (format "paused solo match ~a expired"
                                     (log-table (snap-ref snap 'room))))
                  (expire-paused-snapshot! snap 'pause-expired))
                expired)
      (length expired)))

  (define (ensure-pause-sweeper!)
    (when (box-cas! *pause-sweeper-started?* #f #t)
      (parameterize ((current-custodian *game-custodian*))
        (thread
         (λ ()
           (let loop ()
             (let ((wait (if (zero? (hash-count *paused-matches*))
                             5
                             (min 30 (max 1 (quotient (solo-pause-seconds) 2))))))
               (sleep wait)
               (with-handlers ((exn:fail?
                                (λ (e)
                                  (displayln (format "pause sweeper error: ~a"
                                                     (error-text e))))))
                 (sweep-expired-paused-matches!))
               (loop))))))))

  (define (find-paused-match email)
    (let* ((key (email-key email))
           (result
            (with-paused-lock
             (λ ()
               (let ((snap (hash-ref *paused-matches* key #f)))
                 (cond
                   ((not snap) #f)
                   ((paused-expired? snap)
                    (hash-remove! *paused-matches* key)
                    (cons 'expired snap))
                   (else (cons 'active snap))))))))
      (match result
        [(cons 'expired snap)
         (expire-paused-snapshot! snap 'pause-expired)
         #f]
        [(cons 'active snap) snap]
        [_ #f])))

  (define (user-in-paused-match? email)
    (let ((snap (find-paused-match email)))
      (if snap
          (snap-ref snap 'room)
          ;; or one that is just waking up
          (hash-has-key? *resuming-emails* (email-key email)))))

  ;; the email a player's paused match knows them by, or #f
  (define (paused-email id)
    (with-paused-lock
     (λ ()
       (for/first ((key (in-list (append (hash-keys *paused-matches*) (hash-keys *resuming-emails*))))
                   #:when (equal? (email->player-id key) id))
         key))))

  (define (paused-room? name)
    (with-paused-lock
     (λ ()
       (for/or ([snap (in-hash-values *paused-matches*)])
         (and (equal? (snap-ref snap 'room) name)
              (not (paused-expired? snap)))))))

  (define (abandon-paused-match! email reason)
    (let* ((key (email-key email))
           (snap (with-paused-lock
                  (λ ()
                    (let ((s (hash-ref *paused-matches* key #f)))
                      (when s (hash-remove! *paused-matches* key))
                      s)))))
      (cond
        ((not snap) #f)
        (else
         (let ((room (snap-ref snap 'room))
               (u (get-user-by-email email)))
           (expire-paused-snapshot! snap reason)
           (when u (send-datum u `(game-aborted ,room)))
           #t)))))

  ;; wakes a suspended solo-vs-bot match for a returning player: spins up
  ;; fresh bots under *bot-custodian*, re-attaches the connected human user
  ;; struct in place, and waits until the new match thread has dealt the 4
  ;; cards and reached the human's turn before rejoin-snapshot replies.
  ;; Raises an error when the bots can't be had; the match is then still there
  ;; for the next try.
  (define (resume-paused-match! email)
    (let* ((key (email-key email))
           (resumed (make-semaphore 0))
           (claimed
            (with-paused-lock
             (λ ()
               (let ((snap (hash-ref *paused-matches* key #f)))
                 (cond
                   ;; a page that reloads asks again while the first is at it
                   ((hash-ref *resuming-emails* key #f)
                    => (λ (under-way) (cons 'resuming under-way)))
                   ((not snap) #f)
                   ((paused-expired? snap)
                    (hash-remove! *paused-matches* key)
                    (cons 'expired snap))
                   (else
                    (hash-remove! *paused-matches* key)
                    (hash-set! *resuming-emails* key resumed)
                    (cons 'active snap))))))))
      (match claimed
        [(cons 'expired snap)
         (expire-paused-snapshot! snap 'pause-expired)
         #f]
        [(cons 'resuming under-way)
         (sync/timeout +resume-seconds+ (semaphore-peek-evt under-way))
         (unless (user-in-running-game? email)
           (resume-paused-match! email))]
        [(cons 'active snap)
         (dynamic-wind
          void
          (λ ()
            (with-handlers ((exn:fail?
                             (λ (e)
                               (with-paused-lock
                                (λ () (hash-set! *paused-matches* key snap)))
                               (raise e))))
              (restart-paused-match! email key snap)))
          (λ ()
            (hash-remove! *resume-waiters* key)
            (hash-remove! *resuming-emails* key)
            (semaphore-post resumed)))]
        [_ #f])))

  ;; longer than the bots' connections may take, with their retries
  (define +resume-seconds+ 30)

  (define (restart-paused-match! email key snap)
    (let* ((room (snap-ref snap 'room))
           (started (snap-ref snap 'started (current-seconds)))
           (hand-number (snap-ref snap 'hand 1))
           (evens (snap-ref snap 'evens 0))
           (odds (snap-ref snap 'odds 0))
           (target (snap-ref snap 'target +match-target+))
           (deck (snap-ref snap 'deck #f))
           (online? (snap-ref snap 'online #f))
           (ready-ch (make-async-channel))
           (bots (make-bots! (count cdr (snap-ref snap 'members '()))))
           ;; whoever holds the seat now that the bots, which take a moment, are here
           (human-u (or (get-user-by-email email) (make-ghost-user email)))
           (members (let seat ((seats (snap-ref snap 'members '())) (bots bots))
                      (cond
                        ((null? seats) '())
                        ((cdar seats) (cons (car bots) (seat (cdr seats) (cdr bots))))
                        (else (cons human-u (seat (cdr seats) bots)))))))
      (set-user-hand! human-u '())
      (drain-comm! human-u)
      (hash-set! *resume-waiters* key ready-ch)
      (displayln (format "resuming paused solo match ~a for ~a at hand ~a (~a — ~a, to ~a)"
                         (log-table room) (log-name email) hand-number evens odds target))
      (hash-set! *running-games* room members)
      (when online? (hash-set! *online-games* room #t))
      (parameterize ((current-custodian *game-custodian*))
        (thread (λ ()
                  (run-match room (acting-host members (last members)) members
                             #:first-hand hand-number
                             #:evens evens
                             #:odds odds
                             #:target target
                             #:started-at started
                             #:next-deck deck
                             #:hands-won (saved-hands-won snap)))))
      (sync/timeout 5 ready-ch)
      #t))

  ;; that many bots, or an error and none
  (define (make-bots! how-many)
    (define made '())
    (with-handlers ((exn:fail? (λ (e)
                                 (for-each release-user made)
                                 (raise e))))
      (for ((_ how-many))
        (set! made (cons (create-bot-user) made))))
    made)

  ;; Plays the whole match on the current thread. A table that can't start gives
  ;; what to answer the host: (start-game-failed <why> [<who is away>]).
  (define (start-game room-name)
    (let ((claimed (with-seating-lock (λ () (claim-table! room-name)))))
      (match claimed
        [(list 'start-game-failed _ ...) claimed]
        [(list host seated target)
         (broadcast-room-list!)
         (run-match room-name host seated #:target (match-target target))])))

  ;; turns a full table into a match, or says why not
  (define (claim-table! room-name)
    (match (find-room-by-name room-name)
      [_ #:when (match-running? room-name)
         '(start-game-failed game-already-started)]
      [#f '(start-game-failed room-not-ready)]
      [(and room (game-room host name members room-target))
       (let ((away (filter member-away? members)))
         (cond
           [(pair? away)
            `(start-game-failed room-not-ready ,(map user-email away))]
           [(not (= (length members) +max-players+))
            '(start-game-failed room-not-ready)]
           [else
            ;; the table is in play now: delist it so it stops showing as
            ;; joinable, and remember who is seated for rejoins
            ;; (closing the table forgets the seats, so the order is read first)
            (let ((seated (seat-order name members host)))
              (hash-set! *running-games* name seated)
              ;; clients number the seats from this list, so they need the final order
              (send-datum-to-all seated
                                 `(room-members ,name ,(map user-email seated) ,room-target))
              (close-room! room)
              (list host seated room-target))]))]))

  ;; From the moment a search ends its humans are in their match, though its
  ;; bots are still on their way: they can't sit down anywhere else. A leave-game
  ;; that crossed with the end of their last match doesn't count for this one.
  (define (reserve-online-match! name humans)
    (forget-liveness! humans)
    (hash-set! *online-games* name #t)
    (hash-set! *running-games* name humans))

  ;; and if the match can't begin after all, they are free again
  (define (release-online-match! name)
    (hash-remove! *running-games* name)
    (hash-remove! *online-games* name))

  ;; Play online: the humans a search found (in the order they started
  ;; searching) take a fixed internal table. The first two sit as partners
  ;; (seats 0 and 2), any others at 1 and 3, and bots fill the rest. From
  ;; the room-members broadcast on, it is the same match start-game runs.
  ;; Plays the whole match on the current thread.
  (define (start-online-match name humans)
    (let* ((bots (make-bots! (- +max-players+ (length humans))))
           (by-seat (for/hash ((player (append humans bots)) (seat '(0 2 1 3)))
                      (values seat player)))
           (seated (for/list ((seat (in-range +max-players+)))
                     (hash-ref by-seat seat)))
           ;; clients take the last member as host when human, else the
           ;; first human: the server's host must be the same seat
           (host (acting-host seated (last seated))))
      (hash-set! *running-games* name seated)
      (send-datum-to-all seated
                         `(room-members ,name ,(map user-email seated)
                                        ,+online-target+))
      (run-match name host seated #:target (match-target +online-target+))))

  ;; plays a whole match on the current thread: deal/bid/play hand after
  ;; hand until a team reaches the target. A resume row is persisted before
  ;; every hand, so a match interrupted by a crash or deploy restarts at
  ;; the top of the hand it was in (the partial hand is re-dealt). A lost
  ;; seat goes through the abandonment flow; an unresolved loss raises
  ;; into the abort handler here.
  (define (run-match name host members
                     #:first-hand (first-hand 1)
                     #:evens (evens0 0)
                     #:odds (odds0 0)
                     #:target (target +match-target+)
                     #:started-at (started-at (current-seconds))
                     #:next-deck (next-deck #f)
                     #:hands-won (hands-won0 (cons 0 0)))
    (let ((state (match-state members target first-hand evens0 odds0 'bidding
                              #f #f #f #f '() 0 (fresh-seat-alist)
                              (fresh-seat-alist) #f #f '()
                              (and next-deck (valid-deck? next-deck) next-deck)
                              #f #f hands-won0))
          (initial-humans (count human? members))
          (mode (if (online-game? name) 'online 'private)))
      (hash-set! *match-states* name state)
      (for ((m members)) (hash-remove! *taken-over* (email-key (user-email m))))
      (with-handlers ((exn:solo-suspend?
                       (λ (e)
                         (let* ((email (exn:solo-suspend-email e))
                                (stage (match-state-stage state))
                                (paused-hand (match-state-hand-number state))
                                (resume-hand (if (eq? stage 'between-hands)
                                                 (add1 paused-hand)
                                                 paused-hand))
                                (snap (paused-snapshot
                                       name started-at resume-hand
                                       (match-state-evens state)
                                       (match-state-odds state)
                                       members target
                                       (match-state-next-deck state)
                                       (match-state-hands-won state)
                                       (current-seconds)
                                       (user-platform email)
                                       stage paused-hand initial-humans)))
                           (displayln (format "game ~a paused for solo player ~a (hand ~a, stage ~a)"
                                              (log-table name) (log-name email) paused-hand stage))
                           (with-paused-lock
                            (λ () (hash-set! *paused-matches* (email-key email) snap)))
                           (save-live-match! name snap)
                           (forget-match! name members)
                           (ensure-pause-sweeper!)
                           'game-paused)))
                      (exn:fail?
                       (λ (e)
                         (displayln (format "game ~a aborted: ~a"
                                            (log-table name) (error-text e)))
                         (for-each (λ (m)
                                     (let* ((k (email-key (user-email m)))
                                            (w (hash-ref *resume-waiters* k #f)))
                                       (when w
                                         (hash-remove! *resume-waiters* k)
                                         (async-channel-put w #f))))
                                   members)
                         (let* ((reason (if (exn:match-abort? e)
                                            (exn:match-abort-reason e)
                                            'other))
                                (who (and (exn:match-abort? e)
                                          (exn:match-abort-email e)))
                                (human-plats (for/list ((m members) #:unless (bot-user? m))
                                               (user-platform (user-email m))))
                                (plat (if who
                                          (user-platform who)
                                          (if (pair? human-plats) (car human-plats) "unknown"))))
                           (record-match-outcome! human-plats 'abandoned)
                           (record-abandonment! plat mode target initial-humans
                                                (match-state-hand-number state)
                                                (match-state-stage state)
                                                reason
                                                (- (current-seconds) started-at)))
                         (end-match! name members)
                         (for-each (λ (member)
                                     (unless (bot-user? member)
                                       (send-datum member
                                                   `(game-aborted ,name))))
                                   members)
                         'game-aborted)))
        ;; members already includes the host. Hand N's opener and
        ;; first leader sit at seat (N-1) mod 4, so the deal rotates.
        (let match-loop ((hand-number first-hand) (evens evens0) (odds odds0))
          (save-live-match! name (live-snapshot name started-at hand-number
                                                evens odds members target
                                                (match-state-next-deck state)
                                                (match-state-hands-won state)))
          (check-liveness! members)
          ;; the shared user structs carry live hands: empty them
          ;; and reset the state view for the new hand
          (for-each (λ (member) (set-user-hand! member '())) members)
          (let ((first-seat (remainder (sub1 hand-number) +max-players+)))
            (reset-state-for-hand! state hand-number first-seat)
            (let-values (((points-won bid-value bid-winner)
                          (play-one-hand members first-seat state)))
              (match (score-game points-won bid-value bid-winner)
                [(list made? _ _)
                 (let* ((delta (hand-game-points bid-value made?))
                        (evens (if (even? bid-winner) (+ evens delta) evens))
                        (odds (if (odd? bid-winner) (+ odds delta) odds))
                        (hands-won
                         (match (match-state-hands-won state)
                           [(cons e o) (if (eq? (even? bid-winner) (and made? #t))
                                           (cons (add1 e) o)
                                           (cons e (add1 o)))]
                           [_ #f]))
                        (result-body `((hand . ,hand-number)
                                       (bidder . ,bid-winner)
                                       (bid . ,bid-value)
                                       (made . ,made?)
                                       (delta . ,delta)
                                       (evens . ,evens)
                                       (odds . ,odds)
                                       (target . ,target)
                                       (hands-won . ,(hands-won-body hands-won)))))
                   (set-match-state-hands-won! state hands-won)
                   (set-match-state-evens! state evens)
                   (set-match-state-odds! state odds)
                   (set-match-state-stage! state 'between-hands)
                   (set-match-state-last-result! state result-body)
                   ;; persist the hand's outcome before anyone sees it: a
                   ;; crash at the gate must resume AFTER this hand, not
                   ;; replay a result the table already watched
                   (save-live-match! name (live-snapshot name started-at
                                                         (add1 hand-number)
                                                         evens odds members
                                                         target
                                                         (match-state-next-deck state)
                                                         (match-state-hands-won state)))
                   ;; drain the deciding seat *before* the broadcast:
                   ;; a genuine next-hand can only be sent after
                   ;; hand-result lands, so anything in there is stale
                   (drain-comm! (acting-host members host))
                   (send-datum-to-all members `(hand-result ,result-body))
                   (record-hand! bid-winner made? (map user-email members))
                   (cond
                     [(match-winner evens odds #:target target)
                      => (λ (winner)
                           (send-datum-to-all members
                                              `(match-over ((winner . ,winner)
                                                            (evens . ,evens)
                                                            (odds . ,odds)
                                                            (hands . ,hand-number)
                                                            (hands-won . ,(hands-won-body hands-won)))))
                           ;; the books: who finished the match, who won
                           (record-match! name started-at hand-number winner
                                          evens odds (map user-email members)
                                          #:target target)
                           (record-match-outcome!
                            (for/list ((m members) #:unless (bot-user? m))
                              (user-platform (user-email m)))
                            'completed)
                           (end-match! name members)
                           'game-started)]
                     [else
                      (wait-for-next-hand host members state)
                      (match-loop (add1 hand-number) evens odds)]))])))))))

  ;; a running match saves its row at every hand, so one this old was lost long
  ;; ago, and its players have moved on
  (define +lost-after-seconds+ (* 6 3600))

  ;; is this player at another table by now?
  (define (seated-elsewhere? email)
    (or (user-in-running-game? email)
        (with-paused-lock (λ () (hash-has-key? *paused-matches* (email-key email))))
        (pair? (rooms-with-member email))))

  ;; boot-time recovery: every resume row becomes a running match again
  ;; (or re-enters *paused-matches* when suspended for a solo player,
  ;; without spawning idle bots until they return). A row that can't is
  ;; closed for good, so no row comes back at a later start. Newest first:
  ;; a player with two rows has left the older match.
  (define (restore-live-matches!)
    (define oldest (- (current-seconds) +lost-after-seconds+))
    (for ((row (reverse (load-live-rows))))
      (match-define (cons saved-at snapshot) row)
      (define room (snap-ref snapshot 'room))
      (define (drop! why)
        (displayln (format "match ~a is not restored: ~a" (log-table room) why))
        (clear-live-match! room))
      (with-handlers ((exn:fail? (λ (e) (drop! (error-text e)))))
        (define humans
          (for/list ((seat (snap-ref snapshot 'members '())) #:unless (cdr seat))
            (car seat)))
        (cond
          ((or (null? humans)
               (ormap seated-elsewhere? humans)
               (and (< saved-at oldest) (not (snap-ref snapshot 'paused))))
           (drop! "long over"))
          ((snap-ref snapshot 'paused) (restore-paused-match! snapshot (car humans)))
          (else (restore-running-match! snapshot))))))

  (define (restore-paused-match! snapshot email)
    (cond
      ((paused-expired? snapshot)
       (displayln (format "sweeping expired paused match ~a on boot"
                          (log-table (snap-ref snapshot 'room))))
       (expire-paused-snapshot! snapshot 'pause-expired))
      (else
       (displayln (format "restoring paused solo match ~a for ~a (hand ~a)"
                          (log-table (snap-ref snapshot 'room)) (log-name email)
                          (snap-ref snapshot 'hand 1)))
       (with-paused-lock
        (λ () (hash-set! *paused-matches* (email-key email) snapshot)))
       (ensure-pause-sweeper!))))

  (define (restore-running-match! snapshot)
    (define room (snap-ref snapshot 'room))
    (define made '()) ; the users that are only here for this match
    (define (make! user)
      (set! made (cons user made))
      user)
    (with-handlers ((exn:fail?
                     (λ (e)
                       (displayln (format "match ~a can't be restored: ~a"
                                          (log-table room) (error-text e)))
                       (hash-remove! *running-games* room)
                       (hash-remove! *online-games* room)
                       (for ((user made))
                         (if (bot-user? user)
                             (release-user user)
                             (remove-user (user-email user))))
                       (expire-paused-snapshot! snapshot 'other))))
      (let* ((started (snap-ref snapshot 'started (current-seconds)))
             (hand-number (snap-ref snapshot 'hand 1))
             (evens (snap-ref snapshot 'evens 0))
             (odds (snap-ref snapshot 'odds 0))
             ;; rows written before tables had a choice carry no target
             (target (snap-ref snapshot 'target +match-target+))
             ;; rows from before the patterned shuffle carry no deck
             (deck (snap-ref snapshot 'deck))
             (members (for/list ((seat (snap-ref snapshot 'members)))
                        (match seat
                          ((cons _ #t) (make! (create-bot-user)))
                          ;; someone who is here already keeps the struct their
                          ;; connection belongs to
                          ((cons email #f)
                           (or (get-user-by-email email)
                               (make! (make-ghost-user email))))))))
        (displayln (format "restoring match ~a at hand ~a (~a — ~a, to ~a)"
                           (log-table room) hand-number evens odds target))
        (hash-set! *running-games* room members)
        ;; an online match stays online: lost seats still go to bots
        (when (snap-ref snapshot 'online)
          (hash-set! *online-games* room #t))
        (parameterize ((current-custodian *game-custodian*))
          (thread (λ ()
                    (run-match room (acting-host members (last members)) members
                               #:first-hand hand-number
                               #:evens evens
                               #:odds odds
                               #:target target
                               #:started-at started
                               #:next-deck deck
                               #:hands-won (saved-hands-won snapshot))))))))

  ;; Answers a returning player's (rejoin <email>): sends them the snapshot and,
  ;; when their table is voting on a lost seat, the question again. If the
  ;; player has a suspended solo match, wake it transparently first.
  ;; Returns the reply still to give.
  (define (rejoin-snapshot email)
    (cond
      ((not (user-in-running-game? email))
       (resume-paused-match! email)
       (match-as-it-stands email))
      ;; They have left, and their seat is about to go. An app that searches
      ;; again right away is refused and asks for this: it must not land back in
      ;; the match, where nothing would reach it any more.
      ((hash-ref *leavers* email #f) '(no-running-game))
      (else (match-as-it-stands email))))

  (define (match-as-it-stands email)
    (let* ((state (starting-match-state email))
           (player (and state
                        (findf (λ (p) (email=? (user-email p) email))
                               (match-state-players state)))))
      (cond
        ((not player)
         (if (hash-ref *taken-over* (email-key email) #f)
             '(no-running-game replaced)
             '(no-running-game)))
        (else
         (with-vote-lock
          (λ ()
            (let ((vote (match-state-vote state)))
              (cond
                ((not vote) (snapshot-for player))
                ((email=? (second vote) email)
                 ;; whoever walked out is out, whatever the others decide
                 (if (third vote) '(no-running-game) (snapshot-for player)))
                (else
                 (send-datum player (snapshot-for player))
                 (send-datum player `(seat-abandoned ,(first vote) ,(second vote)))
                 '(done))))))))))

  ;; the match a player is in; one that is just starting gets a moment to
  (define (starting-match-state email)
    (let loop ((tries 50))
      (or (match-state-of email)
          (and (user-in-running-game? email)
               (> tries 0)
               (begin (sleep 0.1)
                      (loop (sub1 tries)))))))

  ;; everything a client needs to redraw mid-match; #f fields mean "not
  ;; known/decided yet". Trump stays hidden from everyone but the bidder until
  ;; the exposure.
  (define (snapshot-for player)
    (let* ((email (user-email player))
           (name (user-in-running-game? email))
           (state (hash-ref *match-states* name))
           (players (match-state-players state))
           (seat (seat-of players player))
           (bid-result (match-state-bid-result state))
           (exposed? (match-state-trump-exposed? state))
           (trump (match-state-trump-suit state))
           (awaiting (match-state-awaiting state))
           (between-hands? (eq? (match-state-stage state) 'between-hands))
           (vote (match-state-vote state)))
      `(game-snapshot
        ((room . ,name)
         (members . ,(map user-email players))
         (your-seat . ,seat)
         (hand-number . ,(match-state-hand-number state))
         (evens . ,(match-state-evens state))
         (odds . ,(match-state-odds state))
         (target . ,(match-state-target state))
         (hands-won . ,(hands-won-body (match-state-hands-won state)))
         (stage . ,(match-state-stage state))
         (high-bid . ,(match-state-high-bid state))
         (bid-result . ,bid-result)
         (trump . ,(and trump
                        (or exposed?
                            (and bid-result
                                 (equal? seat (cdr bid-result))))
                        trump))
         (trump-exposed . ,exposed?)
         (your-hand . ,(user-hand player))
         (trick-leader . ,(match-state-trick-leader state))
         (trick . ,(map (λ (play) (cons (first play) (second play)))
                        (match-state-trick state)))
         (points . ,(match-state-points state))
         (tricks . ,(match-state-tricks-taken state))
         (last-result . ,(match-state-last-result state))
         (awaiting . ,(and awaiting (car awaiting)))
         ;; whole seconds left on the awaited bid, trump or card, when one is
         ;; due, and between hands until the next one deals itself
         (turn-ends-in . ,(and (not between-hands?) (seconds-left state)))
         (next-hand-in . ,(and between-hands? (seconds-left state)))
         ;; the lost seat the table is voting on; its own player isn't asked
         (vote . ,(and vote
                       (not (equal? (first vote) seat))
                       `((seat . ,(first vote)) (email . ,(second vote)))))
         (request . ,(and awaiting
                          (equal? seat (car awaiting))
                          (cdr awaiting))))))))

(require 'basics)
(require 'outbox)
(require 'user)
(require 'room)
(require 'game)
(require (only-in "./game.rkt" suits))
(require "./listener.rkt")
(require "./names.rkt")
(require "./storage.rkt")
(require "./push.rkt")
(require (only-in "./reminders.rkt" start-reminders!))

(define (find-member room email)
  (match room
    ((game-room _ _ members _)
     (findf (λ (m) (email=? (user-email m) email)) members))))

;; how long a table keeps the seat of a player whose connection ends while they
;; wait there: long enough to go and share the invite link
(define (lobby-hold-seconds) (env-number "LOBBY-HOLD-SECONDS" 300))

;; Tells a waiting table's members who sits there now. One who is away hears
;; nothing, even once connected again: their app is on its start screen, and
;; would take a member list for a match that Play online found.
(define (announce-members! name members target)
  (send-datum-to-all (filter-not seat-held? members)
                     (room-members-message name members target)))

;; Everything below that seats, unseats or closes runs under the seating lock.

;; a member who is no longer at a table: their seat isn't held any more, and if
;; their connection has ended too, they are forgotten
(define (let-go! member)
  (release-hold! member)
  (cond
    ;; on a thread of its own: closing a connection can take a moment
    ((bot-user? member) (thread (λ () (release-user member))) (void))
    (else (forget-if-gone! member))))

;; Tears a room down: bots are released, humans are told the table is gone.
;; except: email of the member who triggered the close (no note to self).
(define (close-room-and-notify! room #:except (except #f))
  (match room
    ((game-room host name members _)
     (close-room! room)
     (remember-ended-room! name 'closed)
     (for-each (λ (member)
                 (unless (or (bot-user? member)
                             (and except (email=? (user-email member) except)))
                   (send-datum member `(room-closed ,name)))
                 (let-go! member))
               members))))

;; Removes one member from a room, broadcasting the new seat list. The host
;; leaving closes the whole table. Returns a result symbol for the caller.
(define (depart-room! room email)
  (match room
    ((game-room host name members target)
     (cond
       ((email=? (user-email host) email)
        (close-room-and-notify! room #:except email)
        'room-left)
       ((find-member room email)
        => (λ (leaving)
             (let ((new-members (room-remove-member! room leaving)))
               (let-go! leaving)
               (announce-members! name new-members target)
               'room-left)))
       (else '(error not-a-member))))))

;; leaves every table but the one of this name
(define (leave-other-tables! email (staying-at #f))
  (for ((room (rooms-with-member email))
        #:unless (equal? (game-room-name room) staying-at))
    (depart-room! room email)))

;; A member's connection ended while they waited: their seat is kept for a while,
;; and the table told. After that they have left like anyone else.
(define (keep-lobby-seat! u room)
  (define seconds (lobby-hold-seconds))
  (hold-seat! u seconds
              (λ (still-held?)
                (with-seating-lock
                 (λ ()
                   (when (still-held?)
                     (displayln (format "~a didn't come back to their table" (log-name (user-email u))))
                     (leave-other-tables! (user-email u)))))
                (broadcast-room-list!)))
  (match (find-room-by-name (game-room-name room))
    ((game-room _ name members target)
     (announce-members! name members target)
     ;; the words every app has for it
     (send-datum-to-all (filter-not seat-held? members)
                        `(player-disconnected ,(user-email u) ,seconds)))
    (_ (void))))

;; A member asks for the table they already sit at: they get their seat back, and
;; everybody the list of who is there.
(define (back-at-table! u room)
  (match room
    ((game-room _ name members target)
     (when (release-hold! u)
       (send-datum-to-all (remq u members) `(player-reconnected ,(user-email u))))
     (announce-members! name members target))))

;; apps before protocol 3 don't read who is away off the member list
(define (tell-who-is-away! u members)
  (for ((member members) #:when (and (member-away? member) (not (eq? member u))))
    (send-datum u `(player-disconnected ,(user-email member) ,(seat-held-for member)))))

(define (leave-room message)
  (match message
    ((list _ room-name email)
     (with-seating-lock
      (λ ()
        (let ((room (find-room-by-name room-name)))
          (if room
              (depart-room! room email)
              '(error no-such-room))))))
    (_ '(error invalid-message))))

(define (kick-from-room message)
  (match message
    ((list _ room-name requester-email target-email)
     (with-seating-lock
      (λ ()
        (match (find-room-by-name room-name)
          (#f '(error no-such-room))
          ((and room (game-room host name members _))
           (cond
             ((not (email=? (user-email host) requester-email)) '(error not-host))
             ((email=? requester-email target-email) '(error cannot-kick-host))
             ;; the host names the target as the host sees them
             ((findf (λ (m) (email=? (email-for requester-email (user-email m))
                                     target-email))
                     members)
              => (λ (target)
                   (unless (bot-user? target)
                     (send-datum target `(removed-from-room ,name)))
                   (depart-room! room (user-email target))
                   'user-kicked))
             (else '(error not-a-member))))))))
    (_ '(error invalid-message))))

;; The host chooses who plays with them, before the match starts.
(define (make-partner message)
  (match message
    ((list _ room-name requester-email target-email)
     (with-seating-lock
      (λ ()
        (match (find-room-by-name room-name)
          (#f '(error no-such-room))
          ((and room (game-room host name members _))
           (cond
             ((not (email=? (user-email host) requester-email)) '(error not-host))
             ((email=? requester-email target-email) '(error cannot-partner-host))
             ;; the host names the target as the host sees them
             ((findf (λ (m) (email=? (email-for requester-email (user-email m))
                                     target-email))
                     members)
              => (λ (target)
                   (match (seat-as-partner! room target)
                     ((game-room _ _ now-at target-points)
                      (announce-members! name now-at target-points)
                      'partner-made)
                     (_ '(error not-a-member)))))
             (else '(error not-a-member))))))))
    (_ '(error invalid-message))))

;; A websocket dropped. Users seated in a running match keep their seat —
;; the match gives them a grace window to reconnect (the same email rebinds
;; the seat, so a user already rebound to a newer socket is not matched
;; here), and end-match! forgets them if they never come back. Those waiting at
;; a table keep theirs for LOBBY-HOLD-SECONDS. Everyone else is forgotten.
(define (handle-disconnect connection)
  (stop-watching! connection)
  (hash-remove! *connection-platforms* connection)
  (hash-remove! *connection-protocols* connection)
  (hash-remove! *connection-players* connection)
  (hash-remove! *waiting-connections* connection)
  (define users (users-with-connection connection))
  (with-seating-lock
   (λ ()
     (for ((u users) #:when (eq? (user-connection u) connection))
       (let* ((email (user-email u))
              (rooms (rooms-with-member email)))
         (drop-searcher! email 'disconnected)
         (cond
           ((user-in-running-game? email)
            (displayln (format "~a dropped mid-match — holding their seat"
                               (log-name email))))
           ((pair? rooms) (keep-lobby-seat! u (car rooms)))
           (else
            (displayln (format "cleaning up after ~a" (log-name email)))
            (forget-if-gone! u)))))))
  ;; a connection with no user (a diagnostics report) changed no table
  (unless (null? users)
    (broadcast-room-list!)))

;; One seat per player. Asking for the table you already sit at gives you your
;; seat back; sitting down anywhere else ends your search and leaves the table
;; you were at.
(define (join-room message)
  (match message
    ((list _ room-name email)
     (with-seating-lock
      (λ ()
        (let ((room (find-room-by-name room-name))
              (u (get-user-by-email email)))
          (cond
            ;; still seated in a running or paused match: the only door back is (rejoin …)
            ((in-a-match? email) '(error already-in-match))
            ((not room) '(error no-such-room))
            ((not u) '(error user-not-connected))
            ((find-member room email)
             (back-at-table! u room)
             (tell-who-is-away! u (game-room-members room))
             'room-joined)
            ((>= (length (game-room-members room)) 4) '(error room-full))
            ;; The search may have started its match just now. If so they are in it
            ;; already: launch-group! puts them there before it lets go of the
            ;; search lock, which stop-searching! has to wait for.
            ((begin (stop-searching! u) (in-a-match? email)) '(error already-in-match))
            (else
             (let ((members (add-user-to-game-room room u)))
               (cond
                 ((not members) '(error room-full))
                 (else
                  (leave-other-tables! email room-name)
                  ;; same shape as the add-bot-to-room broadcast so clients have
                  ;; one code path for member updates; the trailing target lets
                  ;; every lobby show what the table plays to
                  (announce-members! room-name members (game-room-target room))
                  (tell-who-is-away! u members)
                  'room-joined)))))))))
    (_ '(error invalid-message))))

(define (in-a-match? email)
  (or (user-in-running-game? email) (user-in-paused-match? email)))

(define (stop-searching! u)
  (when (drop-searcher! (user-email u) 'cancelled)
    (send-datum u 'search-cancelled)))

;; (make-room <host> <name> [<target>]) — older clients omit the match target
;; and get the classic first-to-6 table. An email still seated in a running
;; match (a phone whose socket died and whose browser fell back to the start
;; screen) must not start a second life: two matches sharing one user struct
;; corrupt both, so the client is bounced back towards (rejoin …) instead.
;; A host asking for their own table again gets it back, guests and all.
(define (make-room message)
  (match message
    ((list _ email (? table-name? asked) wanted ...)
     #:when (table-name? (tidy-table-name asked))
     (with-seating-lock
      (λ ()
        (let ((name (tidy-table-name asked))
              (u (get-user-by-email email))
              (mine (findf (λ (room) (email=? (user-email (game-room-host room)) email))
                           (rooms-with-member email))))
          (cond
            ((in-a-match? email) '(error already-in-match))
            ((not u) '(error user-not-connected))
            ;; as in join-room: the search may just have become a match
            ((begin (stop-searching! u) (in-a-match? email)) '(error already-in-match))
            ((and mine (find-room-asked-for name (list mine)))
             (unless (equal? (game-room-name mine) asked)
               (send-datum u `(table-name ,(game-room-name mine))))
             (when (pair? wanted) (room-set-target! mine (car wanted)))
             ;; the member list has to come after it
             (send-datum u 'room-created)
             (let ((room (find-room-by-name (game-room-name mine))))
               (back-at-table! u room)
               (tell-who-is-away! u (game-room-members room)))
             '(done))
            (else
             (leave-other-tables! email)
             (add-game-room email name #:asked asked (if (pair? wanted) (car wanted) 6)
                            #:in-a-match?
                            (λ (name) (or (match-running? name) (paused-room? name))))))))))
    (_ '(error invalid-message))))

;; What an invite link's table is up to, asked before offering to join it:
;; (room-status <name> <state> <seated> <target>), state one of open, full,
;; playing, finished, closed or gone (no table of that name is known).
(define (room-status asked)
  (let* ((room (find-room-asked-for asked))
         ;; the answer has the name that was asked for
         (reply (λ (state seated target) `(room-status ,asked ,state ,seated ,target)))
         ;; a match from before table names were tidied has its name as it was sent
         (one-of (λ (known) (or (known asked) (known (tidy-table-name asked))))))
    (cond
      (room
       (let ((seated (length (game-room-members room))))
         (reply (if (>= seated 4) 'full 'open) seated (game-room-target room))))
      ((or (one-of match-running?) (one-of paused-room?)) (reply 'playing 4 0))
      ((one-of ended-room) => (λ (why) (reply why 0 0)))
      (else (reply 'gone 0 0)))))

;; Not under the seating lock, unlike its neighbours: it waits for the bot to
;; connect. What a table must not lose meanwhile is checked again under the join
;; lock as the bot sits down.
(define (add-bot-to-room room-name (seat #f))
  (let ((members (add-bot-to-game-room room-name seat)))
    (cond
      ((not members) '(error room-full))
      ((eq? members 'seat-taken) '(seat-taken))
      (else
       (let ((room (find-room-by-name room-name)))
         (when room ; the host may just have closed it
           (announce-members! room-name members (game-room-target room))))
       'bot-added))))

;; Play online: matchmaking
;;
;; One forming group at a time (online matches are Quick only, so there is
;; one pool). Every human in it is pushed (search-status …) whenever it
;; changes. The group starts when it reaches four humans, when its deadline
;; passes, or when someone in it asks for bots now; bots fill any empty seat.
;; Every search ends in one anonymous row of the searches table (storage.rkt)
;; so the wait can be tuned from what really happens.

;; The wait, in seconds. Each has an environment override (read on every
;; use, like MATCH-TARGET) so tests can run short waits.
;; first searcher, nobody else searched within (recent-window)
(define (wait-alone) (env-number "SEARCH-WAIT-ALONE" 5))
;; first searcher, someone did search in that window
(define (wait-recent) (env-number "SEARCH-WAIT-RECENT" 10))
;; a second or third human joins: at least this long from that moment
(define (wait-after-join) (env-number "SEARCH-WAIT-JOINED" 15))
;; never longer than this from the first searcher's start
(define (wait-cap) (env-number "SEARCH-WAIT-CAP" 30))
;; how far back "someone searched recently" looks
(define (recent-window) (env-number "SEARCH-RECENT-WINDOW" 300))

(define +group-size+ 4)

;; found-ms-left: the least time left on the group's clock when another human
;; joined after this searcher did (#f until someone does) — the search log's
;; measure of near misses
(struct searcher (user started-ms [found-ms-left #:mutable]))

;; searchers: oldest first; started-ms: the first searcher's start;
;; deadline-ms: when bots fill the table
(struct group ([searchers #:mutable] started-ms [deadline-ms #:mutable]))

(define *group* #f)
(define *last-search-ms* #f)
(define *search-lock* (make-semaphore 1))
(define *online-counter* 0)

(define (with-search-lock thunk)
  (call-with-semaphore *search-lock* thunk))

(define (find-searcher email)
  (and *group*
       (findf (λ (s) (email=? (user-email (searcher-user s)) email))
              (group-searchers *group*))))

(define (search-status-for g)
  (let ((humans (map searcher-user (group-searchers g))))
    `(search-status
      ((found . ,(length humans))
       (names . ,(map (λ (u) (public-slug (user-email u))) humans))
       ;; the same people's member ids, in the same order, so a client can
       ;; give each the avatar colour they will have at the table
       (members . ,(map user-email humans))
       (seconds-left . ,(seconds-until (group-deadline-ms g)))))))

;; under the lock, so pushes reach each socket in the order the group changed
(define (push-search-status! g)
  (send-datum-to-all (map searcher-user (group-searchers g))
                     (search-status-for g)))

(define (log-search! s outcome humans-found)
  (let ((waited (exact-round (- (now-ms) (searcher-started-ms s)))))
    (displayln (format "search by ~a ended: ~a after ~a ms with ~a human(s)"
                       (log-name (user-email (searcher-user s))) outcome waited humans-found))
    (record-search! (exact-floor (/ (searcher-started-ms s) 1000))
                    waited humans-found outcome
                    (let ((left (searcher-found-ms-left s)))
                      (and left (exact-round left))))))

;; ends the group and starts its match. Called under the lock; the match
;; runs on its own thread under *game-custodian*, so neither the timer nor
;; the websocket of whoever pressed "bots now" holds it up or can kill it.
;; Its players are in the match (reserve-online-match!) before the lock is let
;; go: whoever takes them out of the search next, to seat them somewhere else,
;; looks for a match again after that and finds this one.
;; presser: the email that pressed "bots now", or #f.
(define (launch-group! g presser)
  (set! *group* #f)
  (let* ((searchers (group-searchers g))
         ;; someone who sat down at a private table meanwhile is not taken
         (going (filter (λ (s) (not (user-in-running-game?
                                     (user-email (searcher-user s)))))
                        searchers))
         (count (length going)))
    (for-each (λ (s)
                (log-search! s
                             (cond
                               ((= count +group-size+) 'full)
                               ((and presser (email=? (user-email (searcher-user s))
                                                      presser))
                                'bots-now)
                               (else 'filled-with-bots))
                             count))
              going)
    (unless (null? going)
      (set! *online-counter* (add1 *online-counter*))
      (let ((name (format "online-~a-~a" *online-counter* (current-milliseconds)))
            (humans (map searcher-user going)))
        (displayln (format "online match ~a: ~a human(s)" name count))
        (reserve-online-match! name humans)
        (parameterize ((current-custodian *game-custodian*))
          (thread
           (λ ()
             (with-handlers ((exn:fail?
                              (λ (e)
                                (displayln (format "online match ~a couldn't start: ~a"
                                                   name (error-text e)))
                                (release-online-match! name)
                                (send-datum-to-all humans 'search-cancelled))))
               (start-online-match name humans)))))))))

;; the group's clock: wakes at least twice a second and starts the group
;; once its deadline (which joins can move) has passed. Exits as soon as
;; the group it watches is no longer the forming one.
(define (watch-group! g)
  (parameterize ((current-custodian *game-custodian*))
    (thread
     (λ ()
       (let loop ()
         (let ((left (with-search-lock
                      (λ ()
                        (cond
                          ((not (eq? *group* g)) #f)
                          ((>= (now-ms) (group-deadline-ms g))
                           (launch-group! g #f)
                           #f)
                          (else (- (group-deadline-ms g) (now-ms))))))))
           (when left
             (sleep (min 0.5 (/ left 1000.0)))
             (loop))))))))

;; (find-match <email>): leaves, or closes, the table the player was waiting at
(define (find-match email)
  (define left-a-table? #f)
  (define answer
    (with-seating-lock
     (λ ()
       (let ((result (join-search email)))
         (when (and (eq? result 'searching) (pair? (rooms-with-member email)))
           (set! left-a-table? #t)
           (leave-other-tables! email))
         result))))
  (when left-a-table? (broadcast-room-list!))
  answer)

(define (join-search email)
  (let ((u (get-user-by-email email)))
    (cond
      ((not u) '(error user-not-connected))
      (else
       (with-search-lock
        (λ ()
          (cond
            ;; asked under this lock: the group's clock starts its match under it
            ((in-a-match? email) '(error already-in-match))
            ((find-searcher email)
             ;; their app may have only just connected again, and know nothing
             (send-datum u (search-status-for *group*))
             '(error already-searching))
            (else
             (let* ((now (now-ms))
                    (recent? (and *last-search-ms*
                                  (< (- now *last-search-ms*)
                                     (* 1000 (recent-window)))))
                    (me (searcher u now #f)))
               (set! *last-search-ms* now)
               (cond
                 ((not *group*)
                  (let ((g (group (list me) now
                                  (+ now (* 1000 (if recent?
                                                     (wait-recent)
                                                     (wait-alone)))))))
                    (set! *group* g)
                    (displayln (format "~a starts a search group" (log-name email)))
                    (push-search-status! g)
                    (watch-group! g)))
                 (else
                  (let* ((g *group*)
                         (left (- (group-deadline-ms g) now)))
                    (for-each (λ (s)
                                (let ((was (searcher-found-ms-left s)))
                                  (set-searcher-found-ms-left!
                                   s (if was (min was left) left))))
                              (group-searchers g))
                    (set-group-searchers! g (append (group-searchers g) (list me)))
                    (set-group-deadline-ms!
                     g (min (+ (group-started-ms g) (* 1000 (wait-cap)))
                            (max (group-deadline-ms g)
                                 (+ now (* 1000 (wait-after-join))))))
                    (displayln (format "~a joins the search group (~a now)"
                                       (log-name email) (length (group-searchers g))))
                    (push-search-status! g)
                    (when (>= (length (group-searchers g)) +group-size+)
                      (launch-group! g #f)))))
               ;; the status itself went out above, in order with every
               ;; other push to this socket; this reply is only an ack
               'searching)))))))))

;; takes one searcher out of the forming group (the rest are told), logging
;; why. #f when they weren't searching.
(define (drop-searcher! email outcome)
  (with-search-lock
   (λ ()
     (let ((s (find-searcher email)))
       (and s
            (let* ((g *group*)
                   (rest (remq s (group-searchers g))))
              (log-search! s outcome (length (group-searchers g)))
              (cond
                ((null? rest) (set! *group* #f))
                (else
                 (set-group-searchers! g rest)
                 (push-search-status! g)))
              #t))))))

;; (cancel-search <email>). When the group has already formed it's too late, and
;; the match goes on. The apps take search-cancelled to mean that no table is
;; coming: one told so would ignore its seat and keep the others waiting.
(define (cancel-search email)
  (if (or (drop-searcher! email 'cancelled)
          (not (user-in-running-game? email)))
      'search-cancelled
      'not-searching))

;; (play-bots-now <email>): the whole group goes in now, bots in the gaps
(define (play-bots-now email)
  (with-search-lock
   (λ ()
     (cond
       ((find-searcher email)
        (launch-group! *group* email)
        'match-starting)
       ;; too late (the clock already started it) or never searching
       (else 'not-searching)))))

;; Who is here, and inviting them
;;
;; An app that can show the list sends (watch-players #t) when it opens or comes
;; back to the front, and (watch-players #f) when it goes to the back. That is
;; also what puts its player in the list (storage.rkt). Players are named to each
;; other by a public id; the player who asks is always the connection's own.
;;
;; An invite is to the waiting table its sender sits at. It is on the other's
;; screen for (invite-seconds), and accepting it is an ordinary join-room.
;; Whoever is away can be left one instead, which waits for them (left-invites)
;; and goes to their phone as a notification (push.rkt).

(define (invite-seconds) (env-number "INVITE-SECONDS" 45))
;; how long before the same player can be asked again, by the same one
(define (invite-again-seconds) (env-number "INVITE-AGAIN-SECONDS" 60))
(define (invite-declined-seconds) (env-number "INVITE-DECLINED-SECONDS" 600))
(define +invites-a-minute+ 6) ; from one player
(define +presence-pause+ 1)   ; seconds between two counts sent out

;; connection -> 'here or 'back (open, but behind something else)
(define *watchers* (make-weak-hasheq))
;; connection -> the last count it was sent
(define *counts-sent* (make-weak-hasheq))

(define (connection-player-id connection)
  (define player (connection-player connection))
  (and player (email->player-id player)))

;; the open connections of apps that can show the list, with their player's id
(define (watching)
  (for*/list ((connection (hash-keys *watchers*))
              (id (in-value (connection-player-id connection)))
              #:when (and id
                          (not (ws-conn-closed? connection))
                          (not (connection-replaced? connection (connection-player connection)))))
    (cons connection id)))

(define (tell-player! id datum)
  (for ((entry (watching)) #:when (equal? (cdr entry) id))
    (send-as-seen! (car entry) (connection-player (car entry)) datum)))

;; Someone alone at a table is waiting for company, and as good as free.
(define (activity email)
  (cond
    ((in-a-match? email) 'in-match)
    ((find-searcher email) 'searching)
    ((for/or ((room (rooms-with-member email)))
       (> (count (negate bot-user?) (game-room-members room)) 1))
     'at-table)
    (else 'available)))

;; id -> available, at-table, searching or in-match
(define (players-here)
  (for/hash ((entry (watching)) #:when (eq? (hash-ref *watchers* (car entry) #f) 'here))
    (values (cdr entry) (activity (connection-player (car entry))))))

;; Someone came or went: everyone who watches is sent how many they can see, when
;; that changed. Several changes at once make one round.
(define *presence-changing* (box #f))

(define (presence-changed!)
  (when (box-cas! *presence-changing* #f #t)
    (detached
     (λ ()
       (sleep +presence-pause+)
       (set-box! *presence-changing* #f)
       (define watchers (watching))
       (define counts
         (online-counts (remove-duplicates (map cdr watchers)) (hash-keys (players-here))))
       (for ((entry watchers))
         (define n (hash-ref counts (cdr entry) 0))
         (unless (eqv? n (hash-ref *counts-sent* (car entry) #f))
           (hash-set! *counts-sent* (car entry) n)
           (send-message! (car entry) `(players-online ,n))))))
    (void)))

(define (watch-players! connection here?)
  (define id (connection-player-id connection))
  (define before (hash-ref *watchers* connection #f))
  (when (or here? (eq? before 'here)) (player-seen! id))
  (hash-set! *watchers* connection (if here? 'here 'back))
  (hash-remove! *counts-sent* connection) ; it is told the count again
  (presence-changed!)
  (when here? (show-left-invites! id)))

(define (stop-watching! connection)
  (define id (connection-player-id connection))
  (when (and id (eq? (hash-ref *watchers* connection #f) 'here)) (player-seen! id))
  (when (hash-has-key? *watchers* connection)
    (hash-remove! *watchers* connection)
    (presence-changed!)))

;; Whoever sits at this player's own table shows there, so the list leaves them out.
(define (players-list id email)
  (define here (players-here))
  (define table-mates
    (for*/list ((room (rooms-with-member email)) (mate (game-room-members room)))
      (email->player-id (user-email mate))))
  (match (player-card id)
    ((list public name listed?)
     `(players ((you . ((id . ,public) (name . ,name) (listed . ,listed?)))
                (players . ,(for/list ((entry (players-for id here))
                                       #:unless (member (car entry) table-mates))
                              (cdr entry))))))
    ;; they never watched, or there is no database
    (_ '(players ((you . #f) (players . ()))))))

;; one that is on somebody's screen. table: the name of the sender's
(struct invite (number from from-public to to-public table until))

(define *invites* (make-hasheqv)) ; number -> invite
(define *invite-number* 0)
(define *may-ask-again* (make-hash)) ; (cons from to) -> when, in now-ms
(define *asked-lately* (make-hash))  ; from -> when, in now-ms, the newest first
(define *invites-lock* (make-semaphore 1)) ; nothing is taken or sent while holding it
(define (with-invites-lock thunk) (call-with-semaphore *invites-lock* thunk))

;; the new invite, or why not: wait or too-many
(define (new-invite! from from-public to to-public table)
  (with-invites-lock
   (λ ()
     (define now (now-ms))
     (for (((pair until) (hash-copy *may-ask-again*)) #:when (< until now))
       (hash-remove! *may-ask-again* pair))
     (for (((id times) (hash-copy *asked-lately*)) #:when (< (car times) (- now 60000)))
       (hash-remove! *asked-lately* id))
     (define lately
       (filter (λ (at) (> at (- now 60000))) (hash-ref *asked-lately* from '())))
     (cond
       ((hash-has-key? *may-ask-again* (cons from to)) 'wait)
       ((>= (length lately) +invites-a-minute+) 'too-many)
       (else
        (set! *invite-number* (add1 *invite-number*))
        (define new (invite *invite-number* from from-public to to-public table
                            (+ now (* 1000 (invite-seconds)))))
        (hash-set! *may-ask-again* (cons from to) (+ now (* 1000 (invite-again-seconds))))
        (hash-set! *asked-lately* from (cons now lately))
        (hash-set! *invites* *invite-number* new)
        new)))))

;; #t for the one who ends it: an answer and the clock may come together
(define (end-invite! i #:not-again-for (seconds #f))
  (with-invites-lock
   (λ ()
     (begin0 (hash-has-key? *invites* (invite-number i))
             (hash-remove! *invites* (invite-number i))
             (when seconds
               (hash-set! *may-ask-again* (cons (invite-from i) (invite-to i))
                          (+ (now-ms) (* 1000 seconds))))))))

(define (tell-inviter! i answer)
  (tell-player! (invite-from i) `(invite-answer ,(invite-to-public i) ,answer)))

;; Takes an invite off the screen when its time is up, or when there is no seat
;; to offer any more. It looks, rather than being told: a table can close, fill,
;; start or lose the one who invited in many ways.
(define (watch-invite! i)
  (define (open?)
    (define room (find-room-by-name (invite-table i)))
    (and room
         (< (length (game-room-members room)) 4)
         (for/or ((u (game-room-members room)))
           (equal? (email->player-id (user-email u)) (invite-from i)))))
  (detached
   (λ ()
     (let loop ()
       (sleep 0.5)
       (when (hash-has-key? *invites* (invite-number i))
         (define late? (> (now-ms) (invite-until i)))
         (cond
           ((and (not late?) (open?)) (loop))
           ((end-invite! i)
            (tell-player! (invite-to i) `(invite-over ,(invite-number i)))
            (tell-inviter! i (if late? 'no-answer 'closed))))))))
  (void))

;; the waiting table this player sits at, or #f
(define (table-of email)
  (match (rooms-with-member email) ((cons room _) room) (_ #f)))

;; What stops this player from inviting, or their public id and name. Whoever
;; hides can't: the other could neither see nor answer them.
(define (inviter id)
  (match (player-card id)
    ((list _ #f _) 'no-name)
    ((list _ _ #f) 'hidden)
    ((list public name _) (cons public name))
    (_ 'gone)))

;; sent, or why not
(define (invite-player! connection to-public)
  (define id (connection-player-id connection))
  (define to (player-behind to-public id))
  (define room (table-of (connection-player connection)))
  (match (inviter id)
    ((? symbol? why) why)
    ((cons public name)
     (cond
       ((not to) 'gone)
       ((not room) 'no-table)
       ((>= (length (game-room-members room)) 4) 'full)
       (else
        (case (hash-ref (players-here) to 'away)
          ((away) 'away)
          ((available)
           (match (new-invite! id public to to-public (game-room-name room))
             ((? symbol? why) why)
             (i
              (count-invite! 'sent)
              (tell-player! to `(invited ((invite . ,(invite-number i))
                                          (id . ,public)
                                          (name . ,name)
                                          (table . ,(invite-table i))
                                          (seated . ,(length (game-room-members room)))
                                          (target . ,(game-room-target room))
                                          (seconds . ,(seconds-until (invite-until i))))))
              (watch-invite! i)
              'sent)))
          (else 'busy)))))))

(define (decline-invite! id number)
  (define i (hash-ref *invites* number #f))
  (when (and i (equal? (invite-to i) id)
             (end-invite! i #:not-again-for (invite-declined-seconds)))
    (count-invite! 'declined)
    (tell-inviter! i 'declined)))

;; whom: a public id from the players list, or someone at the sender's own table
;; as the sender sees them. No invite between the two stays on a screen.
(define (block-anyone! connection id whom)
  (define email (connection-player connection))
  (define mate
    (for*/first ((room (rooms-with-member email))
                 (member (game-room-members room))
                 #:unless (bot-user? member)
                 #:when (email=? (email-for email (user-email member)) whom))
      (email->player-id (user-email member))))
  (define blocked (or mate (player-behind whom id)))
  (if mate (block-id! id mate) (block-player! id whom))
  (for ((i (hash-values *invites*))
        #:when (or (and (equal? (invite-from i) id) (equal? (invite-to i) blocked))
                   (and (equal? (invite-from i) blocked) (equal? (invite-to i) id)))
        #:when (end-invite! i))
    (tell-player! (invite-to i) `(invite-over ,(invite-number i)))
    (tell-inviter! i 'closed)))

;; this player just sat down at a table: if they were invited to it, that's a yes
(define (accept-invites! id table)
  (for ((i (hash-values *invites*))
        #:when (and (equal? (invite-to i) id) (equal? (invite-table i) table)))
    (when (end-invite! i)
      (count-invite! 'accepted)
      (tell-inviter! i 'accepted))))

;; left, or why not
(define (leave-invite-for! connection to-public)
  (define id (connection-player-id connection))
  (define to (player-behind to-public id))
  (match (inviter id)
    ((? symbol? why) why)
    ((cons _ name)
     (define result (if to (or (leave-invite! id to) 'gone) 'gone))
     (when (eq? result 'left)
       (count-invite! 'left)
       (case (hash-ref (players-here) to 'away)
         ((away) (notify-phones! to name (table-of (connection-player connection))))
         ;; in a match they are shown it afterwards
         ((in-match) (void))
         (else (show-left-invites! to))))
     result)))

(define (show-left-invites! id)
  (define waiting (left-invites id (players-here)))
  (unless (null? waiting) (tell-player! id `(left-invites ,waiting))))

;; room: where the sender is waiting, or #f
(define (notify-phones! id name room)
  (when (push-on?)
    (for ((token (take-push-tokens! id)))
      (count-invite! 'pushed)
      (push! token
             (format "~a wants to play 28" name)
             (if room "There's a seat for you at their table." "Open the game to invite them back.")
             #:data (if room
                        (hasheq 'kind "invite" 'table (format "~a" (game-room-name room)))
                        (hasheq 'kind "invite"))
             #:gone (λ () (forget-push-token! token))))))

(define +token-length+ 1000)
(define (push-token? datum)
  (and (string? datum) (<= 1 (string-length datum) +token-length+)))

;; the messages about players, whose sender is the connection's player
(define (player-message? message)
  (and (memq (car message)
             '(watch-players get-players list-me invite-player decline-invite leave-invite
               seen-left-invite block-player push-token forget-push-token))
       #t))

(define (answer-player-message connection message)
  (define id (connection-player-id connection))
  (match message
    ((list 'watch-players (? boolean? here?)) (watch-players! connection here?) '(done))
    ((list 'get-players) (players-list id (connection-player connection)))
    ((list 'list-me (? boolean? listed?))
     (list-player! id listed?)
     (presence-changed!)
     `(listed ,listed?))
    ((list 'invite-player (? string? to)) `(invite-result ,to ,(invite-player! connection to)))
    ((list 'leave-invite (? string? to)) `(invite-result ,to ,(leave-invite-for! connection to)))
    ((list 'decline-invite (? exact-integer? number)) (decline-invite! id number) '(done))
    ((list 'seen-left-invite (? string? from)) (forget-left-invite! id from) '(done))
    ((list 'block-player (? string? whom))
     (block-anyone! connection id whom)
     (presence-changed!)
     `(player-blocked ,whom))
    ;; minutes ahead of UTC, for the hours when nothing is sent
    ;; and which kinds the phone takes: invites, reminders
    ((list 'push-token (? push-token? token) (? exact-integer? offset) (? boolean? invites?) (? boolean? reminders?))
     (save-push-token! id token (max -840 (min 840 offset)) #:invites? invites? #:reminders? reminders?)
     '(done))
    ((list 'forget-push-token (? push-token? token)) (forget-push-token! token id) '(done))
    (_ '(error invalid-message))))

;; Every message the server takes and sends is described in
;; docs/agents/architecture-backend.md, "Message Protocol". answer-message below
;; is where each one is answered.

;; Installed apps go stale while this server auto-deploys, so an app states its protocol version when
;; it connects, and anything older than this gets told to update. Raise it only when a change would
;; break apps already installed, and never above what the website and the released app say
;; (PROTOCOL_VERSION in app/src/game/GameSession.ts and in Android's Protocol.kt), or nobody gets in.
(define (min-client-protocol) (env-number "MIN-CLIENT-PROTOCOL" 1))

(define (client-hello-reply version)
  (if (and (exact-integer? version) (>= version (min-client-protocol)))
      `(protocol-ok ,version)
      `(update-required ,(min-client-protocol))))

;; the player a message says it comes from, for the messages that say so
(define (message-sender message)
  (case (car message)
    ((make-room find-match cancel-search play-bots-now rejoin leave-game emote
      put-bid selected-trump card-played turn-seen next-hand replace-with-bot close-game)
     (cadr message))
    ((join-room leave-room kick-from-room make-partner) (caddr message))
    (else #f)))

;; the error for a message this connection may not send, or #f to go ahead
(define (sender-error connection message)
  (let* ((known (connection-player connection))
         ;; another connection of theirs has taken over
         (player (and known (not (connection-replaced? connection known)) known)))
    (define (someone-elses-table?)
      (let ((room (find-room-by-name (cadr message))))
        (and room
             (not (email=? (user-email (game-room-host room)) player)))))
    (cond
      ((message-sender message)
       => (λ (sender)
            (cond
              ((not player) '(error user-not-connected))
              ((not (email=? sender player)) '(error not-your-player))
              (else #f))))
      ((player-message? message)
       (if (and player (not (bot-email? player))) #f '(error user-not-connected)))
      ((and known (not player) (memq (car message) '(start-game add-bot-to-room set-name)))
       '(error user-not-connected))
      ((and (memq (car message) '(start-game add-bot-to-room))
            (someone-elses-table?))
       '(error not-host))
      (else #f))))

;; an email, as a message may carry it. The apps' own
;; are far shorter; these are kept, and sent to other players.
(define +name-length+ 200)

(define (name? datum)
  (and (or (string? datum) (symbol? datum))
       (<= 1 (string-length (format "~a" datum)) +name-length+)))

;; While a new start puts the interrupted matches back, players wait at the
;; door: one who came in first would be told there is no match, or hold a user
;; struct the match doesn't know. Bots connect through the same port and are what
;; restoring waits for, so they pass. This event is ready once players may come
;; in: when it's done, or after +hold-seconds+ at the most.
(define +hold-seconds+ 15)
(define *open-to-players* always-evt)

;; --- health check ---
;;
;; "The port is open" says little: the locks, the bots or the database may be
;; stuck behind it. So /health makes a table with a bot at it, as a player
;; would, and takes it down again. Nobody sees the table and nothing is
;; recorded. An answer is good for (health-seconds), so asking often costs
;; nothing. A check that hangs is left to it, never killed: it may hold a lock.

(define health-seconds (make-parameter 10))
(define +health-patience+ 5)

(struct probe (started-ms thread problem)) ; problem: a box, #f when all is well

(define *last-probe* #f)
(define *probe-lock* (make-semaphore 1))

;; #f, or what is wrong
(define (health)
  (cond
    ((not (sync/timeout 0 *open-to-players*)) "putting matches back after a restart")
    (else
     (let ((current (call-with-semaphore *probe-lock* current-probe!)))
       (if (sync/timeout +health-patience+ (thread-dead-evt (probe-thread current)))
           (unbox (probe-problem current))
           "making a table takes too long")))))

(define (current-probe!)
  (define last *last-probe*)
  (unless (and last
               (or (thread-running? (probe-thread last))
                   (< (- (now-ms) (probe-started-ms last)) (* 1000 (health-seconds)))))
    (let ((problem (box "the health check broke off")))
      (set! *last-probe*
            (probe (now-ms)
                   (detached
                    (λ ()
                      (set-box! problem
                                (with-handlers ((exn:fail? error-text))
                                  (try-a-table)))))
                   problem))))
  *last-probe*)

(define (try-a-table)
  (define host (create-bot-user))
  (define name (format "health-check-~a" (user-email host)))
  (dynamic-wind
   void
   (λ ()
     (add-game-room (user-email host) name #f)
     (with-seating-lock void)
     (with-search-lock void)
     (cond
       ((not (eqv? 2 (length (or (add-bot-to-game-room name) '())))) "no bot came to the table")
       ((not (storage-answers?)) "the database doesn't answer")
       (else #f)))
   (λ ()
     (define room (find-room-by-name name))
     (when room
       (close-room! room)
       (for-each release-user (remq host (game-room-members room))))
     (release-user host))))

(define (start-and-restore! (service-port port) #:hold-seconds (hold-seconds +hold-seconds+))
  (define restored (make-semaphore 0))
  (set! *open-to-players*
        (choice-evt (semaphore-peek-evt restored)
                    (alarm-evt (+ (now-ms) (* 1000 hold-seconds)))))
  (define stop (start-service service-port))
  (dynamic-wind
   void
   restore-live-matches!
   (λ () (semaphore-post restored)))
  stop)

;; the player this connection already is comes again under a new name: whoever
;; they were gives up any seat at a table, as if they had left
(define (forget-old-name! connection old-email)
  (with-seating-lock
   (λ ()
     (for ((old (users-with-connection connection))
           #:when (email=? (user-email old) old-email))
       (drop-searcher! (user-email old) 'cancelled)
       (leave-other-tables! (user-email old))
       (remove-user (user-email old)))))
  (broadcast-room-list!))

;; The email a player who connects has here. One in a match or at a table keeps
;; the one they sat down with, whatever name their app now puts in front of it.
;; Under the seating lock.
(define (email-here email)
  (define id (email->player-id email))
  (define u (find-user-by-id id))
  (define before (and u (user-email u)))
  (cond
    ((and u (or (in-a-match? before) (pair? (rooms-with-member before)))) before)
    ;; a player's name may come as a symbol; the paused match has a string
    ((paused-email id) => (λ (paused) (if (email=? paused email) email paused)))
    (else
     (when (and u (not (equal? before email))) (rename-user! u email))
     email)))

;; from now on this connection is the player's. here: their email on this server
(define (seat-connection! connection email here pic-url)
  (hash-set! *connection-players* connection (format "~a" here))
  (call-player! here email)
  (set-user-platform! here (connection-platform connection))
  (set-user-protocol! here (connection-protocol connection))
  (record-session! here (user-platform here))
  (connect-new-user connection here pic-url))

;; A player who is still connected elsewhere. The new connection may only want
;; the standings, and an old one can arrive late, when the player is already in a
;; match on the next. So it is theirs from here on, but nothing moves to it until
;; it sends something only the one who is playing would (take-over!).
;; connection -> (list email pic-url), as connect-user gave them
(define *waiting-connections* (make-weak-hasheq))

(define (waiting? connection)
  (hash-has-key? *waiting-connections* connection))

;; the player's user, when another open connection has it; under the seating lock
(define (connected-elsewhere connection email)
  (define u (find-user-by-id (email->player-id email)))
  (and u
       (not (eq? (user-connection u) connection))
       (not (ws-conn-closed? (user-connection u)))
       u))

(define (take-over! connection message)
  (when (and (waiting? connection)
             (or (memq (car message) '(start-game add-bot-to-room))
                 (let ((sender (message-sender message)))
                   (and sender (same-player? connection sender)))))
    (with-seating-lock
     (λ ()
       ;; another message of this connection's may have done it meanwhile
       (match (hash-ref *waiting-connections* connection #f)
         ((list email pic-url)
          (seat-connection! connection email (email-here email) pic-url)
          (hash-remove! *waiting-connections* connection))
         (_ (void)))))
    (use-name! connection)))

(define (busy? email)
  (or (in-a-match? email) (pair? (rooms-with-member email)) (and (find-searcher email) #t)))

;; connection -> the name its player gave, cleaned. It may come before the
;; player does, so that the first who hear of them hear it too.
(define *connection-names* (make-weak-hasheq))

(define (set-name! connection typed)
  (cond
    ((not (string? typed)) '(error invalid-message))
    (else
     (define name (clean-player-name typed))
     (hash-set! *connection-names* connection name)
     (use-name! connection)
     `(name-set ,name))))

(define (use-name! connection)
  (define player (connection-player connection))
  (define name (hash-ref *connection-names* connection #f))
  (when name (tell-names! connection player))
  (when player (name-player! player name)))

(define (connect-player! connection email pic-url key)
  (unless (and (name? email) (bot-email? email)) (sync *open-to-players*))
  (define already (connection-player connection))
  (define new-name? (and already (name? email)
                         (not (email=? email already))
                         (not (email=? email (email-for already already)))))
  (case (cond
          ((not (name? email)) 'invalid)
          ;; gone while it waited: its cleaning up may be over already
          ((ws-conn-closed? connection) 'gone)
          ((and new-name? (not (same-player? connection email))) 'someone-else)
          ((and new-name? (user-in-running-game? already)) 'in-match)
          ((bot-email? email) (if (equal? key bot-key) 'ok 'refused))
          (else
           (claim-player-id! email key
                             #:allow-unproven?
                             (λ ()
                               (allow-unproven-id? (connection-address connection)
                                                   (email->player-id email))))))
    ((ok)
     (when new-name? (forget-old-name! connection already))
     (when (bot-email? email) (unlimited-rate! connection))
     (cond
       ((bot-email? email) (seat-connection! connection email email pic-url))
       (else
        (define result
          (with-seating-lock
           (λ ()
             (cond
               ((connected-elsewhere connection email)
                => (λ (u)
                     (hash-set! *waiting-connections* connection (list email pic-url))
                     (hash-set! *connection-players* connection (format "~a" (user-email u)))
                     'user-reconnected))
               (else
                (hash-remove! *waiting-connections* connection)
                (seat-connection! connection email (email-here email) pic-url))))))
        ;; Not under the lock: it may read the database. A name from before the
        ;; one they are playing under now waits too.
        (unless (and (waiting? connection) (busy? (connection-player connection)))
          (use-name! connection))
        result)))
    ((refused) '(error wrong-player-key))
    ((invalid) '(error invalid-message))
    ((someone-else) '(error not-your-player))
    ((in-match) '(error already-in-match))
    ((too-many) '(error too-many-players))
    (else '(error user-not-connected))))

;; Only what the apps send is read: lists of plain names, numbers, strings, #t,
;; #f and cards (#s(…)). Racket's reader takes much more, and some of it is
;; short to write and endless to read.
(define +message+
  #px"^(?:[^\"#|;\\\\]|\"(?:[^\"\\\\]|\\\\.)*\"|#[tf]|#s\\()*$")

;; the message, or #f when it isn't one
(define (read-message text)
  (and (regexp-match? +message+ text)
       (let ((message (read (open-input-string text))))
         (and (pair? message) (symbol? (car message)) message))))

;; the message with the table's own name in it, when the player knows the table
;; by the name that was asked for (find-room-asked-for). A host means their own
;; table, and someone leaving the one they sit at.
(define (name-table connection message)
  (match message
    ((list-rest (and type (or 'start-game 'add-bot-to-room 'leave-room 'kick-from-room 'make-partner 'join-room))
                name others)
     (define player (or (connection-player connection) ""))
     (define (host? room) (email=? (user-email (game-room-host room)) player))
     (define (away-from? room player)
       (ormap (λ (u) (and (email=? (user-email u) player) (member-away? u)))
              (game-room-members room)))
     (define seated-at (rooms-with-member player))
     (define room
       (case type
         ;; someone coming back to the seat that is held for them means that one
         ((join-room)
          (or (find-room-asked-for name (filter (λ (room) (away-from? room player)) seated-at))
              (find-room-asked-for name)))
         ((leave-room) (find-room-asked-for name seated-at))
         (else (find-room-asked-for name (filter host? seated-at)))))
     (if room (list* type (game-room-name room) others) message))
    (_ message)))

(define (dispatch connection message)
  (with-handlers ((exn:fail? (λ (e)
                               (displayln (format "dispatch error: ~a" (error-text e)))
                               `(error ,(exn-message e)))))
    (let ((text message) (message (read-message message)))
      (displayln (format "~a from ~a"
                         (if message
                             (message-type message)
                             (format "an unreadable message of ~a characters" (string-length text)))
                         (log-name (connection-player connection))))
      (when message (take-over! connection message))
      (let ((message (name-table connection
                                 (in-own-words (connection-player connection) message))))
        (cond
          ((not message) '(error invalid-message))
          ((sender-error connection message) => values)
          (else (answer-message connection message)))))))

;; does this message for a match carry the value the match will take from it?
;; Anything else would raise an error there, and end the game for the table. The
;; rules (game.rkt) judge a bid or a card, but not the choice of trump.
(define (game-message? message)
  (and (list? message)
       (case (car message)
         ((put-bid card-played) (>= (length message) 3))
         ((selected-trump) (and (>= (length message) 3)
                                (memq (caddr message) suits)
                                #t))
         (else #t))))

;; what a message that changed a table answers, once everyone on the start
;; screen has the new list of tables
(define (then-push-rooms result)
  (broadcast-room-list!)
  result)

;; a message whose sender has been checked
(define (answer-message connection message)
  (case (car message)
  ;; liveness probe (keeps proxies from culling idle sockets)
  ((ping) 'pong)

  ;; read-only operational metrics for Corroded Ops (authenticated by OPS_METRICS_TOKEN)
  ((ops-metrics)
   (let ((expected (getenv "OPS_METRICS_TOKEN"))
         (sent (and (pair? (cdr message)) (cadr message))))
     (if (and expected
              (positive? (string-length expected))
              (string? sent)
              (equal? sent expected))
         (let* ((emails (get-connected-users-email))
                (live-web (for/sum ((e emails))
                            (if (equal? (user-platform e) "web") 1 0)))
                (live-android (for/sum ((e emails))
                                (if (equal? (user-platform e) "android") 1 0)))
                (live-games (length (load-live-matches)))
                (uptime (max 0 (- (current-seconds) *server-started-at*))))
           `(ops-metrics-ok ,(ops-metrics-json live-web live-android live-games uptime)))
         '(error unauthorized))))

  ;; the Android app's diagnostics, for fixing problems on phones we don't
  ;; have: stored in the reports table (see storage.rkt), linked to no user
  ((diagnostics)
   (if (and (pair? (cdr message)) (save-report! (cadr message)))
       '(done)
       '(error report-refused)))

  ;; an installed app (or web client) says who it is; see client-hello-reply
  ((client-hello)
   (when (pair? (cdr message))
     (remember-connection-platform! connection (cadr message)))
   (when (and (pair? (cdr message)) (pair? (cddr message))
              (exact-integer? (caddr message)))
     (hash-set! *connection-protocols* connection (caddr message)))
   (client-hello-reply (caddr message)))

  ;; what the player calls themselves; an app that sends it is told everyone's
  ((set-name) (set-name! connection (and (pair? (cdr message)) (cadr message))))

  ;; user messages
  ((connect-user)
   (connect-player! connection (cadr message) (caddr message)
                    (and (pair? (cdddr message)) (cadddr message))))

  ;; room messages — each change pushes the fresh table list to every
  ;; connected browser-screen user, so "open tables" stays live
  ((make-room) (then-push-rooms (make-room message)))
  ((join-room)
   (define joined (join-room message))
   (when (eq? joined 'room-joined)
     (accept-invites! (connection-player-id connection) (cadr message)))
   (then-push-rooms joined))
  ((leave-room) (then-push-rooms (leave-room message)))
  ((kick-from-room) (then-push-rooms (kick-from-room message)))
  ((make-partner) (make-partner message))
  ;; tagged so clients can tell the reply apart from other lists
  ((get-active-rooms) `(active-rooms ,(get-active-rooms)))
  ;; needs no user: an invite link asks before its join button shows
  ((room-status)
   (cond
     ((and (pair? (cdr message)) (or (string? (cadr message)) (symbol? (cadr message))))
      (sync *open-to-players*)
      (room-status (cadr message)))
     (else '(error invalid-message))))
  ((add-bot-to-room)
   ;; an optional seat: the table seat the host tapped
   (then-push-rooms (add-bot-to-room (cadr message)
                                     (and (pair? (cddr message)) (caddr message)))))

  ;; game messages
  ((start-game)
   ;; the match plays on this thread, which must outlive the message and the
   ;; websocket of whoever sent it
   (begin (parameterize ((current-custodian *game-custodian*))
            (thread (λ ()
                      ;; start-game runs the whole match; only failures need
                      ;; reporting back (success is visible as dealt hands)
                      (let ((result (start-game (cadr message)))
                            (player (connection-player connection)))
                        (match result
                          ((list 'start-game-failed _ ...)
                           (send-as-seen! connection player result)
                           (let* ((room (find-room-by-name (cadr message)))
                                  (host (and room (game-room-host room))))
                             (when host
                               (tell-who-is-away! host (game-room-members room)))))
                          (_ (void)))))))
          '(game-started)))

  ((put-bid selected-trump card-played turn-seen next-hand replace-with-bot close-game)
   (cond
     ((not (game-message? message)) '(error invalid-message))
     (else
      ;; async put: a stray message must never block this thread; the
      ;; game loop drops anything it is not waiting for
      (async-channel-put (user-comm (get-user-by-email (cadr message)))
                         message)
      '(done))))

  ((leave-game)
   (let ((email (cadr message)))
     (cond
       ((user-in-running-game? email)
        (request-leave! email)
        '(leaving))
       ((abandon-paused-match! email 'leave)
        '(leaving))
       ;; bare symbol: an Ignored no-op, not the rejoin teardown reply
       (else 'not-in-a-game))))

  ((rejoin)
   (with-handlers ((exn:fail?
                    ;; the match is there but didn't come up: an app whose
                    ;; connection ends asks again by itself, and one told there
                    ;; is no match would forget it
                    (λ (e)
                      (displayln (format "rejoin failed: ~a" (error-text e)))
                      (end-connection! connection)
                      '(error match-not-ready))))
     (rejoin-snapshot (cadr message))))

  ;; Play online
  ((find-match) (find-match (cadr message)))
  ((cancel-search) (cancel-search (cadr message)))
  ((play-bots-now) (play-bots-now (cadr message)))

  ((emote) (broadcast-emote (cadr message) (caddr message)))

  ;; Legacy ((name played won) ...) for older Android clients (v0.1-v0.4)
  ((get-leaderboard) `(leaderboard ,(leaderboard 10)))

  ;; Rich standings: (get-standings <email> [week|all]) => (standings <alist>)
  ;; Another player's email gets the board alone: their own figures would
  ;; confirm a guessed id.
  ((get-standings)
   (let* ((email (if (>= (length message) 2) (cadr message) ""))
          (window (if (>= (length message) 3) (caddr message) 'week)))
     `(standings ,(standings (if (same-player? connection email) email "")
                             window 20))))

  ;; who is here, and invites
  (else (if (player-message? message)
            (answer-player-message connection message)
            'invalid-request))))

;; does this email carry the id of the connection's own player? The name in
;; front may differ: that's how a rename arrives.
(define (same-player? connection email)
  (let ((player (connection-player connection)))
    (and player
         (equal? (email->player-id player)
                 (email->player-id (string-trim (format "~a" email)))))))

(when idle-timeout
  (ws-idle-timeout idle-timeout))

;; returns once the port takes connections; the result stops the service
(define start-service
  (case-lambda
    [() (start-service port)]
    [(service-port)
     (begin0
       (listen! connection-handler #:port service-port #:health health)
       (displayln (format "port is ~a" service-port)))]))


(module+ main
  ;; container logs are useless when block-buffered: flush per line
  (file-stream-buffer-mode (current-output-port) 'line)
  ;; matches survive restarts: open the book, start serving, then put
  ;; every interrupted match back on the table (its players' browsers
  ;; auto-rejoin within the grace window)
  (storage-start! (or (getenv "GAME-DB") "game.db"))
  (define stop-service (start-and-restore!))
  (start-reminders! (string->number (or (getenv "REMINDERS-PORT") ""))
                    (λ () (map email->player-id (get-connected-users-email))))
  (printf "Server running. Hit enter to stop service.\n")
  (let ((line (read-line)))
    ;; under a container/supervisor there is no stdin: serve forever
    (when (eof-object? line)
      (sync never-evt)))
  (stop-service))
 
