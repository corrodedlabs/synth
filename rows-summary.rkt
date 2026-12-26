#lang racket/base

;; What the summaries of rows.sh share (searches.rkt, abandonments.rkt). They run
;; on your own computer, so none of this goes into the server's image.

(require racket/date
         racket/math
         racket/string)

(provide utc-day
         median
         percent
         read-rows)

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

;; the lines of rows.sh, split up; anything else (a word from ssh) is passed over.
;; The rows of both summaries have five fields, the first one a time.
(define (read-rows in)
  (for*/list ([line (in-lines in 'any)]
              [fields (in-value (string-split line))]
              #:when (and (= (length fields) 5) (string->number (car fields))))
    (map (λ (field) (or (string->number field) field)) fields)))

(module+ for-tests
  (require racket/port
           racket/system)
  (provide summary-lines)

  ;; the lines of a summary as it's made in earnest: rows.sh on the server, and
  ;; print-summary here. rows: which ones, as rows.sh calls them
  (define (summary-lines print-summary rows days db)
    (define printed
      (with-output-to-string
        (λ () (system* (find-executable-path "sh") "rows.sh" rows (number->string days)
                       (path->string db)))))
    (string-split
     (with-output-to-string
       (λ () (print-summary (open-input-string
                             (string-append "Connecting to a machine...\r\n" printed)))))
     "\n")))
