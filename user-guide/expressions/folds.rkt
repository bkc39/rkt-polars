#lang racket/base

;; rkt-polars user guide — Expressions: Folds
;; Mirrors https://docs.pola.rs/user-guide/expressions/folds/ and folds.py.
;;
;; Inside `nix develop`:
;;   racket user-guide/expressions/folds.rkt

(require polars)

;; --- across the columns of each row --------------------------------------
(define labelled (dataframe [label '("foo" "bar" "spam")] [a '(1 2 3)] [b '(10 20 30)]))
(displayln
 (select labelled
         (alias (sum-horizontal "a" "b") "sum")
         (alias (max-horizontal "a" "b" 15) "at-least-15")))

;; --- a fold ---------------------------------------------------------------
;; API gap: no fold; a loop over the expressions builds the same one.
(displayln
 (select labelled
         (alias (for/fold ([product (lit 1)]) ([name '("a" "b")])
                  (* product (col name)))
                "product")))

;; --- one condition of several ---------------------------------------------
(define pairs (dataframe [a '(1 2 3)] [b '(0 1 2)]))
(displayln (filter pairs (all-horizontal (> (all) 1))))

;; --- text -----------------------------------------------------------------
(define mixed (dataframe [a '("a" "b" "c")] [b '(1 2 3)]))
(displayln (select mixed (concat-str "a" "b")))
(displayln (select mixed (concat-str "a" "b" #:separator "-")))
