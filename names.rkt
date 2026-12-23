#lang racket/base

;; What players call themselves and their tables, made fit to show to others.
;; Any script and emoji are welcome; what can't be seen, or changes how the text
;; around it reads, is not.

(require racket/list
         racket/string)

(provide clean-player-name
         tidy-text
         reserved-name?
         +player-name-length+)

;; characters as people count them: a letter with its marks, a conjunct like
;; ക്ഷ or a family emoji is one
(define +player-name-length+ 20)

;; Code points in one such character at most (a family of four with skin tones
;; is 11), and marks on one letter: past these it's a trick, not a name.
(define +character-length+ 16)
(define +marks+ 4)

(define zwnj #\u200C)
(define zwj #\u200D)
(define (joiner? c) (or (eqv? c zwnj) (eqv? c zwj)))
(define (mark? c) (and (memq (char-general-category c) '(mn mc me)) #t))

;; the sign that joins the consonants on both sides, in the scripts that write
;; conjuncts: Hindi, Bengali, Gujarati, Odia, Telugu, Malayalam
(define (virama? c)
  (and (memv c '(#\u094D #\u09CD #\u0ACD #\u0B4D #\u0C4D #\u0D4D)) #t))

;; blank, though Unicode calls them letters or symbols
(define (blank? c)
  (or (char-whitespace? c) (and (memv c '(#\u115F #\u1160 #\u2800 #\u3164 #\uFFA0)) #t)))

;; marks that show nothing. The two selectors that choose between a plain and a
;; coloured emoji stay.
(define (invisible-mark? c)
  (define n (char->integer c))
  (or (= n #x034F) (<= #x17B4 n #x17B5) (<= #x180B n #x180F)
      (<= #xFE00 n #xFE0D) (<= #xE0100 n #xE01EF)))

;; Emoji newer than this Racket's Unicode count as unassigned.
(define (showable? c)
  (case (char-general-category c)
    ((cc cf cs co) #f)
    ((cn) (<= #x1F000 (char->integer c) #x1FAFF))
    (else (not (invisible-mark? c)))))

;; the flags of England, Scotland and Wales are spelled in invisible letters,
;; which are allowed nowhere else
(define +flag+ #px"^\U1F3F4[\U000E0061-\U000E007A]{3,6}\U000E007F")

;; text without control, direction and other invisible characters, with single
;; spaces and none at the ends, in the usual form (NFC). Taking a character out can
;; let the marks round it change places, and a joiner there be no use any more, so
;; it goes on until nothing changes: each round only takes more out.
(define (tidy-text text)
  (define tidied (tidy-once text))
  (if (string=? tidied text) text (tidy-text tidied)))

(define (tidy-once text)
  (define characters
    (let loop ((in (string->list (string-normalize-nfc text))) (out '()) (marks 0))
      ;; out: what is kept so far, last first
      (define before (if (null? out) #\space (car out)))
      (cond
        ((null? in) (reverse (if (and (pair? out) (eqv? (car out) #\space)) (cdr out) out)))
        ((and (eqv? (car in) #\U1F3F4)
              (regexp-match +flag+ (list->string (take in (min 8 (length in))))))
         => (λ (flag)
              (define letters (string->list (car flag)))
              (loop (drop in (length letters)) (append (reverse letters) out) 0)))
        (else
         (define c (car in))
         (cond
           ((blank? c)
            (loop (cdr in) (if (eqv? before #\space) out (cons #\space out)) 0))
           ((joiner? c)
            ;; it belongs between two characters, or after the sign it changes
            (define next (findf (λ (c) (or (blank? c) (joiner? c) (showable? c))) (cdr in)))
            (define wanted?
              (or (virama? before)
                  (and next (not (blank? next)) (not (joiner? next)) (not (mark? next))
                       (not (joiner? before))
                       (>= (char->integer before) #x0600))))
            (loop (cdr in) (if wanted? (cons c out) out) marks))
           ((not (showable? c)) (loop (cdr in) out marks))
           ((mark? c)
            ;; a mark needs a letter to stand on
            (if (or (eqv? before #\space) (>= marks +marks+))
                (loop (cdr in) out marks)
                (loop (cdr in) (cons c out) (add1 marks))))
           (else (loop (cdr in) (cons c out) 0)))))))
  (string-normalize-nfc (list->string characters)))

;; the end of the character, as people see it, that starts here
(define (character-end text start)
  (define end (string-length text))
  (let loop ((at (+ start (string-grapheme-span text start))))
    (define last-one (string-ref text (sub1 at)))
    (define sign (if (and (eqv? last-one zwj) (> at (add1 start)))
                     (string-ref text (- at 2))
                     last-one))
    ;; newer Unicode versions, and so browsers, keep a conjunct together
    (if (and (< at end) (virama? sign) (eq? (char-general-category (string-ref text at)) 'lo))
        (loop (+ at (string-grapheme-span text at)))
        at)))

(define (first-characters text how-many)
  (let loop ((at 0) (left how-many) (kept '()))
    (cond
      ((or (zero? left) (= at (string-length text))) (string-append* (reverse kept)))
      (else
       (define end (character-end text at))
       (loop end (sub1 left)
             (cons (substring text at (min end (+ at +character-length+))) kept))))))

;; letters that look like Latin ones, for the check below
(define +lookalikes+
  (for/hasheqv ((from (string->list "аеорсухіѕтмвԁοιν0")) (to (string->list "aeopcyxistmbdoivo")))
    (values from to)))

;; Names the game itself could have. Players' names are never used for anything
;; but showing them, so this only keeps people from being fooled.
(define (reserved-name? name)
  (define letters
    (for/list ((c (string->list (string-foldcase (string-normalize-nfkd name))))
               #:when (or (char-alphabetic? c) (char-numeric? c)))
      (hash-ref +lookalikes+ c c)))
  (regexp-match? #px"^(the)?(bot[o\\d]*|robot|computer|cpu|server|gameserver|system|admin|administrator|moderator|support)$"
                 (list->string letters)))

;; the name to show for what a player typed, or "" when nothing is left that
;; can be used. "Player" and "Guest" are what the apps say for no name.
(define (clean-player-name typed)
  ;; no name of 20 characters needs more, and the rest is never looked at
  (define start (substring typed 0 (min (string-length typed) 1000)))
  (define name (tidy-text (first-characters (tidy-text start) +player-name-length+)))
  (if (or (reserved-name? name) (member (string-foldcase name) '("player" "guest")))
      ""
      name))

(module+ test
  (require rackunit)

  (for ((name (list "Asha" "José" "മീര" "ക്ഷേമ" "न्‍यू" "अनिल कुमार" "محمد علی" "می‌خواهم" "李小龙" "Zoë-Ann O'Neil"
                    "ന്‍" "அருண்" "👨‍👩‍👧‍👦" "🏴󠁧󠁢󠁥󠁮󠁧󠁿 Tom" "👩🏽‍🚀" "❤️" "\U1FAE9" "Botond" "Abbott" "\"\\" "Thị Hương")))
    (check-equal? (clean-player-name name) (string-normalize-nfc name)))

  (test-case "spaces, forms and what can't be seen"
    (check-equal? (clean-player-name "  Asha \t\n  Rao\u00A0\u3000") "Asha Rao")
    (check-equal? (clean-player-name "Jose\u0301") "José")
    (check-equal? (clean-player-name "\u202EAsha\u202C\u200F\u2066x\u2069\u0000\u0007\uFEFF\u00AD") "Ashax")
    (check-equal? (clean-player-name "As\u200Dha\u200C") "Asha")
    (check-equal? (clean-player-name "Asha\U000E0041\U000E0042") "Asha")
    (for ((nothing (list "" "   " "\u200D\u200C" "\u202E" "\u3164\u2800" "\u0301\u0301" "\uE000" "Player" "GUEST")))
      (check-equal? (clean-player-name nothing) "")))

  (test-case "length is counted as people see it"
    (check-equal? (clean-player-name (make-string 5000 #\a)) (make-string 20 #\a))
    (define family "👨‍👩‍👧‍👦")
    (check-equal? (clean-player-name (string-append* (make-list 30 family)))
                  (string-append* (make-list 20 family)))
    (check-equal? (clean-player-name (string-append* (make-list 30 "ക്ഷ")))
                  (string-append* (make-list 20 "ക്ഷ")))
    (check-equal? (clean-player-name (string-append (make-string 19 #\a) "  b")) (make-string 19 #\a)))

  (test-case "tricks with marks and joiners stay small"
    (check-true (<= (string-length (clean-player-name (string-append "a" (make-string 10000 #\u0302)))) 5))
    (check-true (<= (string-length (clean-player-name (string-append* (make-list 9000 "👨‍")))) 16))
    (check-true (<= (string-length (clean-player-name (string-append* (make-list 9000 "ക്")))) 320)))

  (test-case "nobody can be a bot or the server by name"
    (for ((name '("bot" "Bot 7" "BOT-12" "b o t" "ＢＯＴ" "bоt" "b0t" "Bót" "bot\u200D" "Server" "system" "ADMIN")))
      (check-equal? (clean-player-name name) "" name)))

  (test-case "cleaning a clean name changes nothing"
    (define letters (vector #\a #\space #\u0301 #\u0D15 #\u0D4D #\u200D #\u200C #\U1F468 #\uFE0F
                            #\U1F3F4 #\U000E0067 #\U000E007F #\u202E #\u0915 #\u094D #\u0645))
    ;; with the first joiner out, the accent moves to between the signs and the last one
    (define tricky (clean-player-name "\u0D15\u0301\u200D\u094D\u200D\u094D\u200D"))
    (check-equal? (clean-player-name tricky) tricky)
    (for ((_ 3000))
      (define once (clean-player-name (build-string (random 40) (λ (_) (vector-ref letters (random 16))))))
      (check-equal? (clean-player-name once) once))))
