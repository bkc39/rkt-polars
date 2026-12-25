#lang racket/base

(module+ test
  (require rackunit
           (only-in polars
                    * alias col collect column-names dataframe dataframe->hash lazy select series
                    with-columns)
           (only-in threading ~>))

  (define frame (dataframe [a '(1 2)]))
  (define added (series '(3 4) #:name "b"))

  (test-case "with-columns adds a series, or replaces the column of its name"
    (check-equal? (dataframe->hash (with-columns frame added)) (hash "a" '(1 2) "b" '(3 4)))
    (check-equal? (column-names (with-columns frame added)) '("a" "b"))
    (check-equal? (dataframe->hash (with-columns frame (series '("x" "y") #:name "a")))
                  (hash "a" '("x" "y"))))

  (test-case "a series mixes with expressions, in a list and on a plan"
    (check-equal? (dataframe->hash (with-columns frame (list added (* (col "a") 2))))
                  (hash "a" '(2 4) "b" '(3 4)))
    (check-equal? (~> frame lazy (with-columns added) collect dataframe->hash)
                  (hash "a" '(1 2) "b" '(3 4)))
    (check-equal? (dataframe->hash (with-columns frame (alias (* (col "a") 3) "c") added))
                  (hash "a" '(1 2) "b" '(3 4) "c" '(3 6))))

  (test-case "select takes a series too"
    (check-equal? (dataframe->hash (select frame added "a")) (hash "a" '(1 2) "b" '(3 4)))
    (check-equal? (dataframe->hash (select frame (series '(3 4 5) #:name "b")))
                  (hash "b" '(3 4 5))))

  (test-case "a series of another length is refused, one value included"
    (check-exn #rx"^with-columns: .*length 3 .*height 2"
               (lambda () (with-columns frame (series '(1 2 3) #:name "b"))))
    (check-exn #rx"^with-columns: .*length 1 .*height of 2"
               (lambda () (with-columns frame (series '(1) #:name "b")))))

  (test-case "the refusal of any other value is one line"
    (check-exn #rx"^with-columns: expected a column name, index, series, or Expr, got [^\n]*$"
               (lambda () (with-columns frame (hash 1 2))))))
