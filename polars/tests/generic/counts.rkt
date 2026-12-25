#lang racket/base

(module+ test
  (require rackunit
           (only-in polars
                    col dataframe mode polars-null ref select series series->list))

  (define frame (dataframe [a (list 3 1 polars-null 3 2)]))
  (define ranked (ref frame "a"))

  (test-case "mode gives every most frequent value"
    (check-equal? (series->list (mode ranked)) '(3))
    (check-equal? (series->list (mode (series (list polars-null polars-null 1)))) (list polars-null))
    (check-equal? (series->list (mode (series '("b" "a" "b" "a")) #:maintain-order #t)) '("b" "a"))
    (check-equal? (series->list (ref (select frame (mode (col "a"))) "a")) '(3)))

  (test-case "the reference's mode examples"
    (define colors (dataframe [color '("red" "blue" "red" "green" "blue" "blue")]))
    (check-equal? (series->list (ref (select colors (mode "color" #:maintain-order #t)) "color"))
                  '("blue"))
    (check-equal? (series->list (mode (series '(1 2 2 3)))) '(2))
    (check-exn #rx"^mode: contract violation" (lambda () (mode '(1 2 2 3))))))
