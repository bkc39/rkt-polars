#lang racket/base

(module+ test
  (require rackunit
           (only-in gregor date datetime moment)
           (only-in racket/list take)
           (only-in threading ~>)
           (only-in polars
                    all col column-names dataframe dataframe->rows datetime-range forward-fill
                    head interpolate lazy polars-null ref series series->list sort upsample
                    with-columns)
           (only-in polars/tests/generic/test-fixtures check-column))

  (define (days . ds) (map (lambda (d) (date 2024 1 d)) ds))

  (define sales
    (dataframe [day (list (date 2024 1 30) (date 2024 1 31) (date 2024 2 3) (date 2024 3 1))]
               [shop '("a" "b" "a" "a")]
               [sold '(1 2 3 4)]
               [k '(1 2 4 9)]))

  (define (rows frame) (map vector->list (dataframe->rows frame)))
  (define (filled frame) (with-columns frame (forward-fill (all))))

  (test-case "upsample adds a row of nulls at each missing point"
    (check-equal? (rows (upsample sales "day" #:every "10d"))
                  `((,(date 2024 1 30) "a" 1 1)
                    (,(date 2024 2 9) ,polars-null ,polars-null ,polars-null)
                    (,(date 2024 2 19) ,polars-null ,polars-null ,polars-null)
                    (,(date 2024 2 29) ,polars-null ,polars-null ,polars-null)))
    (check-equal? (rows (upsample (head sales 3) "day" #:every "1d"))
                  `((,(date 2024 1 30) "a" 1 1)
                    (,(date 2024 1 31) "b" 2 2)
                    (,(date 2024 2 1) ,polars-null ,polars-null ,polars-null)
                    (,(date 2024 2 2) ,polars-null ,polars-null ,polars-null)
                    (,(date 2024 2 3) "a" 3 4)))
    (check-equal? (rows (upsample (head sales 1) "day" #:every "1y")) (rows (head sales 1))))

  (test-case "every step counts from the first row, by the calendar"
    (define ends (dataframe [day (list (date 2024 1 31) (date 2024 5 31))] [v '(1 2)]))
    (check-equal? (rows (upsample ends "day" #:every "1mo"))
                  `((,(date 2024 1 31) 1)
                    (,(date 2024 2 29) ,polars-null)
                    (,(date 2024 3 31) ,polars-null)
                    (,(date 2024 4 30) ,polars-null)
                    (,(date 2024 5 31) 2))))

  (test-case "an index of integers"
    (define grid (upsample sales "k" #:every "3i"))
    (check-equal? (column-names grid) '("k" "day" "shop" "sold"))
    (check-column (ref grid "k") 'int64 '(1 4 7))
    (check-column (ref grid "sold") 'int64 (list 1 3 polars-null))
    (for ([type (in-list '(int32 uint32 uint64))])
      (define typed (dataframe [k (series '(1 3) #:dtype type)] [v '(5 6)]))
      (define grid (upsample typed "k" #:every "1i"))
      (check-column (ref grid "k") type '(1 2 3))
      (check-column (ref grid "v") 'int64 (list 5 polars-null 6))))

  (test-case "a day of a time zone is as long as its clock says"
    (define brussels "Europe/Brussels")
    (define (noon month day) (moment 2024 month day 12 #:tz brussels))
    (define noons (dataframe [at (list (noon 3 30) (noon 4 1))] [v '(1 2)]))
    (define daily (upsample noons "at" #:every "1d"))
    (check-column (ref daily "at") (list 'datetime 'microseconds brussels)
                  (list (noon 3 30) (noon 3 31) (noon 4 1)))
    (check-column (ref daily "v") 'int64 (list 1 polars-null 2))
    (check-column (ref (upsample noons "at" #:every "24h") "at")
                  (list 'datetime 'microseconds brussels)
                  (list (noon 3 30) (moment 2024 3 31 13 #:tz brussels))))

  (test-case "each group has its own points, and its keys on every row"
    (define expected
      `((,(date 2024 1 30) "a" 1 1)
        (,(date 2024 2 9) "a" ,polars-null ,polars-null)
        (,(date 2024 2 19) "a" ,polars-null ,polars-null)
        (,(date 2024 2 29) "a" ,polars-null ,polars-null)
        (,(date 2024 1 31) "b" 2 2)))
    (for ([keys (in-list '("shop" ("shop") #"shop"))])
      (check-equal? (rows (upsample sales "day" #:every "10d" #:group-by keys
                                    #:maintain-order #t))
                    expected)
      (check-equal? (rows (sort (upsample sales "day" #:every "10d" #:group-by keys)
                                '("shop" "day")))
                    expected))
    (check-equal? (rows (upsample sales "day" #:every "10d" #:group-by '()))
                  (rows (upsample sales "day" #:every "10d")))
    (define two
      (dataframe [g '("x" "x" "y")] [k '(5 7 1)] [h '(1 1 1)] [v '(3 4 5)]))
    (check-equal? (rows (upsample two "k" #:every "1i" #:group-by '("h" "g")
                                  #:maintain-order #t))
                  `(("x" 5 1 3) ("x" 6 1 ,polars-null) ("x" 7 1 4) ("y" 1 1 5))))

  (test-case "a null key is a group"
    (define frame
      (dataframe [k '(1 2 3 5)] [g (list "x" polars-null "x" polars-null)] [v '(1 2 3 4)]))
    (check-equal? (rows (upsample frame "k" #:every "2i" #:group-by "g" #:maintain-order #t))
                  `((1 "x" 1) (3 "x" 3) (2 ,polars-null 2) (4 ,polars-null ,polars-null))))

  (test-case "a row off the grid, or with a null index, is left out"
    (define frame (dataframe [k (list polars-null 1 2 3 3)] [v '(0 1 2 3 4)]))
    (check-equal? (rows (upsample frame "k" #:every "2i")) '((1 1) (3 3) (3 4)))
    (for ([ks (in-list (list (list 1 polars-null 3) (list 1 3 polars-null)))])
      (check-exn #rx"^upsample: the index of upsample is not sorted: sort the frame by it first$"
                 (lambda () (upsample (dataframe [k ks]) "k" #:every "1i")))))

  (test-case "Polars' refusals are ordinary errors that name upsample"
    (define (refuse rx frame index every [keys '()])
      (check-exn rx (lambda () (upsample frame index #:every every #:group-by keys))))
    (define backwards (sort sales "sold" #:descending #t))
    (define unsorted #rx"^upsample: the index of upsample is not sorted: sort the frame by it first$")
    (refuse unsorted backwards "day" "1d")
    (refuse unsorted backwards "day" "1d" "shop")
    (define valueless #rx"^upsample: the index of upsample, or that of a group, has no values$")
    (refuse valueless (head sales 0) "day" "1d")
    (refuse valueless (head sales 0) "day" "1d" "shop")
    (refuse valueless (dataframe [k (series (list polars-null polars-null) #:dtype 'int64)]) "k" "1i")
    (refuse valueless (dataframe [k (list polars-null 1)] [g '("x" "y")]) "k" "1i" "g")
    (refuse #rx"^upsample: unsupported data type: str" sales "shop" "1d")
    (refuse #rx"^upsample: .*nope" sales "nope" "1d")
    (refuse #rx"^upsample: .*nope" sales "day" "1d" '("shop" "nope"))
    (refuse #rx"^upsample: .*shop" sales "day" "1d" '("shop" "shop"))
    (refuse #rx"^upsample: #:every must be a parsed integer" sales "k" "1d")
    (refuse #rx"^upsample: #:every may not be a parsed integer" sales "day" "1i")
    (refuse #rx"^upsample: interval 1ns is too small" sales "day" "1ns"))

  (test-case "a grid that no frame can hold is refused"
    (define far (dataframe [k '(0 2 1000000000000)] [g '("x" "x" "y")]))
    (check-exn #rx"^upsample: #:every gives 1000000000001 rows, more than a dataframe holds$"
               (lambda () (upsample far "k" #:every "1i")))
    (check-equal? (rows (upsample far "k" #:every "1i" #:group-by "g" #:maintain-order #t))
                  '((0 "x") (1 "x") (2 "x") (1000000000000 "y")))
    (define nanos
      (dataframe [at (series (list (datetime 2020 1 1) (datetime 2024 1 1))
                             #:dtype '(datetime nanoseconds #f))]))
    (check-exn #rx"^upsample: #:every gives [0-9]+ rows, more than a dataframe holds$"
               (lambda () (upsample nanos "at" #:every "1ns")))
    (check-exn #rx"^upsample: .*is not sorted"
               (lambda () (upsample (sort nanos "at" #:descending #t) "at" #:every "1ns")))
    (check-exn #rx"^upsample: .*is too large"
               (lambda () (upsample nanos "at" #:every "4294967296y")))
    (for ([every (in-list '("238y" "300y" "30501w"))])
      (check-equal? (rows (upsample nanos "at" #:every every)) (rows (head nanos 1))))
    (check-equal? (rows (upsample sales "day" #:every "300y")) (rows (head sales 1))))

  (test-case "a misused argument is the caller's violation"
    (for ([bad (in-list
                (list (lambda () (upsample sales "day" #:every "0d"))
                      (lambda () (upsample sales "day" #:every "-1d"))
                      (lambda () (upsample sales "day" #:every "often"))
                      (lambda () (upsample sales (col "day") #:every "1d"))
                      (lambda () (upsample (lazy sales) "day" #:every "1d"))
                      (lambda () (upsample sales "day" #:every "1d" #:group-by (col "shop")))
                      (lambda () (upsample sales "day" #:every "1d" #:maintain-order 'yes))))])
      (check-exn #rx"^upsample: contract violation" bad))
    (for ([keys (in-list '("day" #"day" ("shop" "day")))])
      (check-exn #rx"\\(not/c \"day\"\\).*in: the group-by argument of"
                 (lambda () (upsample sales "day" #:every "1d" #:group-by keys)))))

  (test-case "the reference's upsample examples"
    (define stock
      (dataframe [day (days 1 3 2 5)] [shop '("a" "a" "b" "b")] [on-hand '(9 7 4 1)]))
    (define grid (upsample stock "day" #:every "1d" #:group-by "shop" #:maintain-order #t))
    (check-equal? (rows grid)
                  (for/list ([day (in-list (days 1 2 3 2 3 4 5))]
                             [shop (in-list '("a" "a" "a" "b" "b" "b" "b"))]
                             [on-hand (in-list (list 9 polars-null 7 4 polars-null polars-null 1))])
                    (list day shop on-hand)))
    (check-column (ref (filled grid) "on-hand") 'int64 '(9 9 7 4 4 4 1))
    (check-column (ref (upsample (head stock 2) "day" #:every "2d") "on-hand") 'int64 '(9 7))
    (check-exn #rx"^upsample: the index of upsample is not sorted"
               (lambda () (upsample stock "day" #:every "1d"))))

  (test-case "the guide's resampling"
    (define readings
      (dataframe
       ["time" (datetime-range (datetime 2021 12 16) (datetime 2021 12 16 3) "30m" #:eager #t)]
       [groups '("a" "a" "a" "b" "b" "a" "a")]
       ["values" '(1.0 2.0 3.0 4.0 5.0 6.0 7.0)]))
    (define quarters (upsample readings "time" #:every "15m"))
    (check-column (ref quarters "time") '(datetime microseconds #f)
                  (take (for*/list ([hour (in-range 4)] [minute (in-list '(0 15 30 45))])
                          (datetime 2021 12 16 hour minute))
                        13))
    (define each-group '("a" "a" "a" "a" "a" "a" "b" "b" "b" "b" "a" "a" "a"))
    (define forward (filled quarters))
    (check-column (ref forward "groups") 'string each-group)
    (check-column (ref forward "values") 'float64
                  '(1.0 1.0 2.0 2.0 3.0 3.0 4.0 4.0 5.0 5.0 6.0 6.0 7.0))
    (define between (~> quarters (with-columns (interpolate (all))) filled))
    (check-column (ref between "time") '(datetime microseconds #f)
                  (series->list (ref quarters "time")))
    (check-column (ref between "groups") 'string each-group)
    (check-column (ref between "values") 'float64
                  '(1.0 1.5 2.0 2.5 3.0 3.5 4.0 4.5 5.0 5.5 6.0 6.5 7.0))))
