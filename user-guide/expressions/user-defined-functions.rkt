#lang racket/base

;; rkt-polars user guide — Expressions: User-defined functions
;; Mirrors https://docs.pola.rs/user-guide/expressions/user-defined-python-functions/
;; and user_defined_functions.py.
;;
;; Inside `nix develop`:
;;   racket user-guide/expressions/user-defined-functions.rkt

(require polars)

;; --- a function of a whole column, as an expression ----------------------
(define keyed (dataframe [keys '("a" "a" "b" "b")] ["values" '(10 7 1 23)]))
(displayln
 (with-columns keyed
   (alias (- (col "values") (mean "values")) "diff")
   (alias (- (col "values") (over (mean "values") "keys")) "group-diff")))

;; --- a function of each value --------------------------------------------
;; API gap: no map_elements or map_batches; a loop over the column calls it.
(define (collatz-steps n)
  (let loop ([n n] [steps 0])
    (cond [(= n 1) steps]
          [(even? n) (loop (quotient n 2) (add1 steps))]
          [else (loop (add1 (* 3 n)) (add1 steps))])))

(define starts (dataframe [n (list 6 polars-null 27 97)]))
(define steps
  (for/list ([n (in-series (ref starts "n"))])
    (if (polars-null? n) n (collatz-steps n))))
(displayln (with-columns starts (series steps #:name "steps" #:dtype 'u32)))
