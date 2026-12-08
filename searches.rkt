#lang racket/base

;; Prints how Play online searches went, one line per UTC day for the last N
;; days, newest first. On fly.io:
;;
;;   fly ssh console -a twenty-eight-game -C "racket /app/searches.rkt 7"
;;
;; Columns: the day; searches; the share that found at least one other
;; human; the median wait; the share that pressed "Play with bots now"
;; before the wait ran out; and how many found someone with 5 s or less left
;; on the clock (near misses). Raise the wait (server.rkt, matchmaking) when
;; over ~20% find someone late; lower it when many press bots-now early.
;;
;; It opens the database read-only beside the running server; see
;; record-search! in storage.rkt for what a row holds and for how long.

(require db
         racket/date
         racket/format
         racket/list
         racket/math)

(provide print-searches
         day-summary)

;; seconds since the epoch → "YYYY-MM-DD" (UTC)
(define (utc-day seconds)
  (parameterize ([date-display-format 'iso-8601])
    (date->string (seconds->date seconds #f))))

(define (median values)
  (let ((sorted (sort values <))
        (n (length values)))
    (cond
      ((zero? n) #f)
      ((odd? n) (list-ref sorted (quotient n 2)))
      (else (/ (+ (list-ref sorted (sub1 (quotient n 2)))
                  (list-ref sorted (quotient n 2)))
               2)))))

(define (percent part whole)
  (if (zero? whole) "-" (format "~a%" (exact-round (* 100 (/ part whole))))))

;; rows: (waited-ms humans-found outcome found-ms-left-or-#f) for one day →
;; (searches found-someone median-wait-ms bots-now late-finds)
(define (day-summary rows)
  (list (length rows)
        (count (λ (row) (>= (cadr row) 2)) rows)
        (median (map car rows))
        (count (λ (row) (equal? (caddr row) "bots-now")) rows)
        (count (λ (row) (let ((left (cadddr row)))
                          (and left (<= left 5000))))
               rows)))

(define (print-searches db-path days [out (current-output-port)])
  (define connection (sqlite3-connect #:database db-path #:mode 'read-only))
  (define since (- (current-seconds) (* days 86400)))
  (define by-day (make-hash))
  (for ([row (query-rows connection
                         "SELECT started_at, waited_ms, humans_found, outcome,
                                 found_ms_left
                          FROM searches WHERE started_at >= $1"
                         since)])
    (hash-update! by-day (utc-day (vector-ref row 0))
                  (λ (rows)
                    (cons (list (vector-ref row 1)
                                (vector-ref row 2)
                                (vector-ref row 3)
                                (let ((left (vector-ref row 4)))
                                  (if (sql-null? left) #f left)))
                          rows))
                  '()))
  (disconnect connection)
  (fprintf out "day         searches  found-someone  median-wait  bots-now  late-finds\n")
  (for ([day (sort (hash-keys by-day) string>?)])
    (let* ((summary (day-summary (hash-ref by-day day)))
           (searches (first summary))
           (wait (third summary)))
      (fprintf out "~a  ~a  ~a  ~a  ~a  ~a\n"
               day
               (~a searches #:min-width 8 #:align 'right)
               (~a (percent (second summary) searches) #:min-width 13 #:align 'right)
               (~a (if wait (format "~as" (/ (round (/ wait 100)) 10.0)) "-")
                   #:min-width 11 #:align 'right)
               (~a (percent (fourth summary) searches) #:min-width 8 #:align 'right)
               (~a (fifth summary) #:min-width 10 #:align 'right)))))

(module+ main
  (require racket/cmdline)
  (define days
    (command-line
     #:program "searches.rkt"
     #:args ([n "7"])
     (or (string->number n) 7)))
  (print-searches (or (getenv "GAME-DB")
                      (if (file-exists? "/data/game.db") "/data/game.db" "game.db"))
                  days))

(module+ test
  (require rackunit
           racket/file
           racket/port
           racket/string
           "./storage.rkt")

  (check-equal? (day-summary '((5000 1 "filled-with-bots" #f)
                               (2000 2 "bots-now" 9000)
                               (16000 3 "filled-with-bots" 4000)
                               (1000 1 "cancelled" #f)))
                ;; 4 searches, 2 found someone, median of 1000 2000 5000
                ;; 16000, 1 bots-now, 1 found with ≤5 s left
                (list 4 2 3500 1 1))

  (define db (make-temporary-file "game28-searches-~a.db"))
  (delete-file db)
  (storage-start! db)
  (let ((now (current-seconds)))
    (record-search! now 5000 1 'filled-with-bots)
    (record-search! now 3000 2 'bots-now 12000)
    ;; outside a one-day window
    (record-search! (- now (* 3 86400)) 1000 1 'cancelled))
  (storage-stop!)
  (define lines
    (string-split (with-output-to-string (λ () (print-searches db 1))) "\n"))
  (check-equal? (length lines) 2 "a header and one day")
  (check-true (string-prefix? (cadr lines) (utc-day (current-seconds))))
  ;; 2 searches, 50% found someone, median 4.0s, 50% bots-now, 0 late
  (check-equal? (string-split (cadr lines))
                (list (utc-day (current-seconds)) "2" "50%" "4.0s" "50%" "0"))
  (delete-file db))
