#lang racket/base

;; Orders a column does not hold: by size, by length, by distance.
;;
;; Inside `nix develop`:
;;   racket examples/95-sorting-by-expressions.rkt

(require polars
         (prefix-in cs: polars/selectors))

(define ledger
  (dataframe [account '("rent" "salary" "food" "refund")]
             [amount '(-950.0 2400.0 -310.5 42.0)]
             [month '(1 1 2 2)]))

(displayln (sort ledger (abs (col "amount")) #:descending #t))
(displayln (sort ledger (list "month" (* (col "amount") -1))))
(displayln (sort ledger (cs:by-name "month" "amount") #:descending #t))
(displayln (top-k ledger 2 #:by (str-len-chars "account")))

(~> ledger lazy (sort (~> (col "amount") (- 100) abs)) (head 1) collect displayln)

(with-handlers ([exn:fail? (lambda (e) (displayln (exn-message e)))])
  (sort ledger (max "amount")))
