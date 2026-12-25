#lang racket/base

(module+ test
  (require rackunit
           (only-in gregor date)
           (only-in polars
                    Expr-ptr? agg alias coalesce col dataframe dataframe->hash dtype
                    group-by interpolate lit over polars-null ref select series series->list
                    series-name sort unique with-columns)
           (only-in threading ~>))

  (define-check (check-column actual kind values)
    (check-equal? (dtype actual) kind)
    (check-equal? (series->list actual) values))

  (define frame
    (dataframe [g '("x" "x" "x" "y" "y")]
               [a (list 3 polars-null 3 1 2)]
               [b (list polars-null 5 polars-null 7 polars-null)]))
  (define (only e) (ref (select frame (alias e "out")) "out"))

  (test-case "unique of a column, by name or expression"
    (for ([x (in-list (list "a" (col "a")))])
      (check-pred Expr-ptr? (unique x))
      (check-column (only (unique x #:maintain-order #t)) 'int64 (list 3 polars-null 1 2)))
    (check-column (only (sort (unique "a"))) 'int64 (list polars-null 1 2 3))
    (check-equal? (dataframe->hash
                   (sort (agg (group-by frame "g") (unique "a" #:maintain-order #t)) "g"))
                  (hash "g" '("x" "y") "a" (list (list 3 polars-null) '(1 2))))
    (check-exn #rx"^with-columns: .*length 4" (lambda () (with-columns frame (unique "a")))))

  (test-case "unique of a series can keep its order, a frame's cannot"
    (define s (series (list 2 1 2 polars-null polars-null) #:name "s"))
    (check-column (unique s #:maintain-order #t) 'int64 (list 2 1 polars-null))
    (check-equal? (series-name (unique s #:maintain-order #t)) "s")
    (check-column (sort (unique s)) 'int64 (list polars-null 1 2))
    (check-exn #rx"^unique: contract violation.*column-only/c"
               (lambda () (unique frame #:maintain-order #t)))
    (check-exn #rx"^unique: contract violation" (lambda () (unique '(1 1 2)))))

  (test-case "coalesce takes the first value that is not null"
    (check-column (only (coalesce "b" "a" 0)) 'int64 '(3 5 3 7 2))
    (check-column (only (coalesce '("b" "a"))) 'int64 '(3 5 3 7 2))
    (check-column (only (coalesce "a" 1.5)) 'float64 '(3.0 1.5 3.0 1.0 2.0))
    (check-column (only (coalesce "b" (lit "z"))) 'string '("z" "5" "z" "7" "z"))
    (check-equal? (~> frame (select (coalesce "b" "a")) dataframe->hash hash-keys) '("b"))
    (check-exn #rx"^select: .*nope" (lambda () (select frame (coalesce "nope" 1))))
    (for ([bad (in-list (list (lambda () (coalesce)) (lambda () (coalesce '()))
                              (lambda () (coalesce "a" 'b))
                              (lambda () (coalesce "a" (series '(1))))))])
      (check-exn #rx"^coalesce: contract violation" bad)))

  (test-case "coalesce of a series is a series of its name"
    (define s (series (list polars-null 1 polars-null) #:name "s"))
    (define filled (coalesce s (series (list 5 6 polars-null)) 9))
    (check-column filled 'int64 '(5 1 9))
    (check-equal? (series-name filled) "s")
    (check-exn #rx"^coalesce: " (lambda () (coalesce s (series '(5 6))))))

  (test-case "interpolate fills between values"
    (define s (series (list polars-null 1 polars-null polars-null 4 polars-null) #:name "s"))
    (check-column (interpolate s) 'float64 (list polars-null 1.0 2.0 3.0 4.0 polars-null))
    (check-column (interpolate s #:method 'nearest) 'int64 (list polars-null 1 1 4 4 polars-null))
    (check-column (interpolate (series (list 20 polars-null 5)) #:method 'nearest) 'int64 '(20 5 5))
    (check-column (interpolate (series (list (date 2020 1 1) polars-null (date 2020 1 5)))) 'date
                  (list (date 2020 1 1) (date 2020 1 3) (date 2020 1 5)))
    (check-column (interpolate (series (list "a" polars-null "b"))) 'string
                  (list "a" polars-null "b"))
    (check-column (only (over (interpolate "b") "g")) 'float64
                  (list polars-null 5.0 polars-null 7.0 polars-null))
    (check-exn #rx"^interpolate: contract violation"
               (lambda () (interpolate "b" #:method 'cubic)))))
