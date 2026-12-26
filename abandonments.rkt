#lang racket/base

;; Prints where and why matches were abandoned, one line per UTC day for
;; the last days, newest first. On fly.io:
;;
;;   fly ssh console -a twenty-eight-game -C "sh /app/rows.sh abandonments 7" | racket abandonments.rkt
;;
;; Columns: the day; total abandonments; shares by reason (explicit leave,
;; disconnect timeout, solo pause expired); share that ended on hand 1;
;; shares by stage (bidding, playing, between-hands); and median active
;; duration before abandonment.
;;
;; It reads what rows.sh prints, so the server's machine has only that to run; see
;; record-abandonment! in storage.rkt for what a row holds and for how long.

(require racket/format
         racket/list
         racket/math
         "./rows-summary.rkt")

(provide print-abandonments
         day-summary)

;; rows: (hand-number stage reason duration-s) for one day →
;; (total leaves timeouts expired hand1 bidding playing between median-dur)
(define (day-summary rows)
  (list (length rows)
        (count (λ (r) (equal? (caddr r) "leave")) rows)
        (count (λ (r) (equal? (caddr r) "disconnect-timeout")) rows)
        (count (λ (r) (equal? (caddr r) "pause-expired")) rows)
        (count (λ (r) (<= (car r) 1)) rows)
        (count (λ (r) (equal? (cadr r) "bidding")) rows)
        (count (λ (r) (equal? (cadr r) "playing")) rows)
        (count (λ (r) (equal? (cadr r) "between-hands")) rows)
        (median (map cadddr rows))))

(define (print-abandonments in [out (current-output-port)])
  (define by-day (make-hash))
  (for ([row (read-rows in)])
    (hash-update! by-day (utc-day (first row))
                  (λ (rows)
                    (cons (rest row)
                          rows))
                  '()))
  (fprintf out "day         total  leave  timeout  expired  hand1  bidding  playing  between  median-dur\n")
  (for ([day (sort (hash-keys by-day) string>?)])
    (let* ((s (day-summary (hash-ref by-day day)))
           (total (first s))
           (dur (ninth s)))
      (fprintf out "~a  ~a  ~a  ~a  ~a  ~a  ~a  ~a  ~a  ~a\n"
               day
               (~a total #:min-width 5 #:align 'right)
               (~a (percent (second s) total) #:min-width 5 #:align 'right)
               (~a (percent (third s) total) #:min-width 7 #:align 'right)
               (~a (percent (fourth s) total) #:min-width 7 #:align 'right)
               (~a (percent (fifth s) total) #:min-width 5 #:align 'right)
               (~a (percent (sixth s) total) #:min-width 7 #:align 'right)
               (~a (percent (seventh s) total) #:min-width 7 #:align 'right)
               (~a (percent (eighth s) total) #:min-width 7 #:align 'right)
               (~a (if dur (format "~as" (exact-round dur)) "-")
                   #:min-width 10 #:align 'right)))))

(module+ main
  (print-abandonments (current-input-port)))

(module+ test
  (require rackunit
           racket/file
           racket/string
           (submod "./rows-summary.rkt" for-tests)
           "./storage.rkt")

  (check-equal? (day-summary '((1 "bidding" "leave" 30)
                               (1 "playing" "disconnect-timeout" 90)
                               (2 "between-hands" "pause-expired" 210)
                               (3 "playing" "leave" 300)))
                ;; 4 total, 2 leave, 1 timeout, 1 expired, 2 hand1,
                ;; 1 bidding, 2 playing, 1 between, median 150
                (list 4 2 1 1 2 1 2 1 150))

  (define db (make-temporary-file "game28-abandonments-~a.db"))
  (delete-file db)
  (storage-start! db)
  (let ((now (current-seconds)))
    (record-abandonment! "android" 'online 2 1 1 'playing 'leave 100 #:at now)
    (record-abandonment! "web" 'private 6 1 2 'between-hands 'pause-expired 200 #:at now)
    ;; outside a one-day window
    (record-abandonment! "android" 'online 2 1 1 'bidding 'disconnect-timeout 50
                         #:at (- now (* 3 86400))))
  (storage-stop!)
  (define lines (summary-lines print-abandonments "abandonments" 1 db))
  (check-equal? (length lines) 2 "a header and one day")
  (check-true (string-prefix? (cadr lines) (utc-day (current-seconds))))
  ;; 2 total, 50% leave, 0% timeout, 50% expired, 50% hand1, 0% bidding, 50% playing, 50% between, 150s
  (check-equal? (string-split (cadr lines))
                (list (utc-day (current-seconds))
                      "2" "50%" "0%" "50%" "50%" "0%" "50%" "50%" "150s"))
  (delete-file db))
