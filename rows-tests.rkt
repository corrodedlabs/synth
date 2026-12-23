#lang racket/base

;; rows.sh against a database that a server has open: raco test rows-tests.rkt

(module+ test
  (require rackunit
           racket/file
           racket/port
           racket/string
           racket/system
           "./storage.rkt")
  (define db (make-temporary-file "game28-rows-~a.db"))
  (define (rows . arguments)
    (define-values (out err) (values (open-output-string) (open-output-string)))
    (define ok?
      (parameterize ((current-output-port out) (current-error-port err))
        (apply system* (find-executable-path "sh") "rows.sh" arguments)))
    (list ok? (string-split (get-output-string out) "\n")))
  (delete-file db)
  (storage-start! db)
  (save-report! "{\"report\":1,\"n\":1}")
  (save-report! "{\"report\":1,\n\"n\":2}")
  (load-live-matches) ; both are written

  (define newest (rows "reports" "1" (path->string db)))
  (check-true (car newest))
  (check-equal? (length (cadr newest)) 1 "only the newest, when asked for one")
  (check-regexp-match #px"^2 \\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\dZ \\{\"report\":1, \"n\":2\\}$"
                      (car (cadr newest)))
  (check-equal? (length (cadr (rows "reports" "20" (path->string db)))) 2)

  (for ((wrong '(("reports") ("reports" "1;") ("reports" "x") ("players" "1") ())))
    (check-equal? (apply rows wrong) '(#f ())))
  (storage-stop!)
  (delete-file db))
