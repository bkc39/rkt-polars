#lang racket/base

;; The examples of expressions.scrbl's "User-defined functions".

(module+ test
  (require rackunit
           (only-in polars
                    - alias col dataframe dtype hstack in-series mean over polars-null
                    polars-null? ref series series->list with-columns))

  (define (cells frame name) (series->list (ref frame name)))

  (test-case "a function of a whole column is an expression"
    (define keyed (dataframe [keys '("a" "a" "b" "b")] ["values" '(10 7 1 23)]))
    (define centred
      (with-columns keyed
        (alias (- (col "values") (mean "values")) "diff")
        (alias (- (col "values") (over (mean "values") "keys")) "group-diff")))
    (check-equal? (cells centred "diff") '(-0.25 -3.25 -9.25 12.75))
    (check-equal? (cells centred "group-diff") '(1.5 -1.5 -11.0 11.0)))

  (test-case "a loop over a column calls a Racket procedure, and passes nulls on"
    (define (collatz-steps n)
      (let loop ([n n] [steps 0])
        (cond [(= n 1) steps]
              [(even? n) (loop (quotient n 2) (add1 steps))]
              [else (loop (add1 (* 3 n)) (add1 steps))])))
    (define starts (dataframe [n (list 6 polars-null 27 97)]))
    (define steps
      (for/list ([n (in-series (ref starts "n"))])
        (if (polars-null? n) n (collatz-steps n))))
    (define counted (hstack starts (series steps #:name "steps" #:dtype 'u32)))
    (check-equal? (cells counted "steps") (list 8 polars-null 111 118))
    (check-equal? (dtype (ref counted "steps")) 'uint32)))
