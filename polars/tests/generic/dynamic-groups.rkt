#lang racket/base

(module+ test
  (require rackunit
           racket/runtime-path
           (only-in gregor +days date datetime)
           (only-in racket/list range)
           (only-in racket/match match-define)
           (only-in threading ~>)
           (only-in polars
                    + - > agg alias all cast col collect column-names cum-count dataframe
                    dataframe->rows dataframe? date-range datetime-range dt-day dt-year dtype
                    filter group-by group-by-dynamic grouped? head last lazy len lit lazyframe?
                    max mean min over polars-null read-csv ref reverse rolling select series
                    series->list sort sum tail with-columns)
           (only-in polars/tests/generic/test-fixtures check-column check-floats))

  (define (days . ds) (map (lambda (d) (date 2024 1 d)) ds))
  (define jan (date 2024 1 1))
  (define feb (date 2024 2 1))
  (define mar (date 2024 3 1))
  (define apr (date 2024 4 1))

  (define sales
    (dataframe [day (list (date 2024 1 30) (date 2024 1 31) (date 2024 2 3) mar)]
               [shop '("a" "b" "a" "a")]
               [sold '(1 2 3 4)]
               [k '(1 2 4 9)]))
  (define total (sum "sold"))
  (define backwards (sort sales "sold" #:descending #t))

  (define (index-and-sold frame [index "day"])
    (list (series->list (ref frame index)) (series->list (ref frame "sold"))))

  (define (rows frame) (map vector->list (dataframe->rows frame)))

  (define (only frame e) (ref (select frame (alias e "out")) "out"))

  (test-case "group-by-dynamic aggregates windows a step apart"
    (check-equal? (~> sales (group-by-dynamic "day" #:every "1mo") (agg total) index-and-sold)
                  `((,jan ,feb ,mar) (3 3 4)))
    (check-equal? (index-and-sold
                   (~> sales
                       (group-by-dynamic "day" #:every "2d" #:period "3d" #:closed 'both
                                         #:start-by 'datapoint)
                       (agg total)))
                  (list (list (date 2024 1 30) feb (date 2024 2 3) (date 2024 2 27)
                              (date 2024 2 29))
                        '(3 3 3 4 4)))
    (check-equal? (index-and-sold
                   (~> sales
                       (group-by-dynamic "day" #:every "1w" #:start-by 'monday)
                       (agg total)))
                  (list (list (date 2024 1 29) (date 2024 2 26)) '(6 4))))

  (test-case "an offset shifts the windows, and a label names each"
    (for ([offset (in-list (list #f "0d" "1d" "-1d"))]
          [expected (in-list `(((,jan ,feb ,mar) (3 3 4))
                               ((,jan ,feb ,mar) (3 3 4))
                               ((,(date 2024 1 2) ,(date 2024 2 2)) (3 7))
                               ((,(date 2023 12 31) ,(date 2024 1 31) ,(date 2024 2 29))
                                (1 5 4))))])
      (check-equal? (~> sales (group-by-dynamic "day" #:every "1mo" #:offset offset) (agg total)
                        index-and-sold)
                    expected))
    (check-equal? (~> sales
                      (group-by-dynamic "day" #:every "3d" #:offset "1d" #:start-by 'datapoint)
                      (agg total)
                      index-and-sold)
                  (list (list (date 2024 1 30) (date 2024 2 2) (date 2024 2 29)) '(3 3 4)))
    (for ([label (in-list '(left right datapoint))]
          [labels (in-list `((,jan ,feb ,mar) (,feb ,mar ,apr)
                             (,(date 2024 1 30) ,(date 2024 2 3) ,mar)))])
      (check-equal? (~> sales (group-by-dynamic "day" #:every "1mo" #:label label) (agg total)
                        index-and-sold)
                    (list labels '(3 3 4)))))

  (test-case "#:group-by takes a key, or a list of them"
    (define (by keys)
      (~> sales (group-by-dynamic "day" #:every "1mo" #:group-by keys) (agg total)
          (sort '("shop" "day")) rows))
    (define by-shop `(("a" ,jan 1) ("a" ,feb 3) ("a" ,mar 4) ("b" ,jan 2)))
    (for ([keys (in-list (list "shop" (col "shop") '("shop")))])
      (check-equal? (by keys) by-shop))
    (check-equal? (by (list "shop" (alias (> (col "sold") 1) "more")))
                  `(("a" #f ,jan 1) ("a" #t ,feb 3) ("a" #t ,mar 4) ("b" #t ,jan 2)))
    (check-equal? (~> sales (group-by-dynamic "day" #:every "1mo" #:group-by '()) (agg total)
                      index-and-sold)
                  `((,jan ,feb ,mar) (3 3 4))))

  (test-case "#:include-boundaries adds each window's ends"
    (define bounded
      (~> sales
          (group-by-dynamic "day" #:every "1mo" #:group-by "shop" #:include-boundaries #t)
          (agg total)
          (sort '("shop" "day"))))
    (check-equal? (column-names bounded)
                  '("shop" "_lower_boundary" "_upper_boundary" "day" "sold"))
    (check-column (ref bounded "_upper_boundary") '(datetime microseconds #f)
                  (list (datetime 2024 2 1) (datetime 2024 3 1) (datetime 2024 4 1)
                        (datetime 2024 2 1)))
    (define lower
      (~> (lazy sales)
          (group-by-dynamic "day" #:every "1mo" #:include-boundaries #t)
          (agg total)
          (select (cast (col "_lower_boundary") 'date))
          collect
          (ref "_lower_boundary")))
    (check-column lower 'date (list jan feb mar)))

  (test-case "rolling aggregates the window of each row"
    (define (four-days #:offset [offset #f] #:closed [closed 'right])
      (~> sales (rolling "day" #:period "4d" #:offset offset #:closed closed) (agg total)
          index-and-sold))
    (define each-day (series->list (ref sales "day")))
    (check-equal? (four-days) (list each-day '(1 3 5 4)))
    (check-equal? (four-days #:closed 'left) (list each-day '(0 1 3 0)))
    (check-equal? (four-days #:offset "0d") (list each-day '(5 3 0 0)))
    (check-equal? (four-days #:offset "-1d") (list each-day '(3 5 3 4)))
    (check-equal? (~> sales (rolling "day" #:period "4d" #:group-by "shop") (agg total)
                      (sort '("shop" "day")) rows)
                  `(("a" ,(date 2024 1 30) 1) ("a" ,(date 2024 2 3) 3) ("a" ,mar 4)
                                              ("b" ,(date 2024 1 31) 2)))
    (check-equal? (~> sales (rolling "day" #:period "4d") (agg (col "sold")) (ref "sold")
                      series->list)
                  '((1) (1 2) (2 3) (4))))

  (test-case "an integer or a computed column is an index"
    (check-equal? (~> sales (group-by-dynamic "k" #:every "3i") (agg total) (index-and-sold "k"))
                  '((0 3 9) (3 3 4)))
    (check-equal? (~> sales (rolling "k" #:period "3i") (agg total) (index-and-sold "k"))
                  '((1 2 4 9) (1 3 5 4)))
    (define next (+ (col "k") 1))
    (check-equal? (~> sales (group-by-dynamic next #:every "3i") (agg total) (index-and-sold "k"))
                  '((0 3 9) (1 5 4)))
    (check-equal? (~> sales (rolling next #:period "3i") (agg total) (index-and-sold "k"))
                  '((2 3 5 10) (1 3 5 4)))
    (define (ks index)
      (~> sales (rolling index #:period "3i") (agg (alias (sum "k") "ks")) (ref "ks")
          series->list))
    (check-equal? (ks next) '(2 5 8 10))
    (check-equal? (ks (alias next "next")) '(1 3 6 9)))

  (test-case "a lazyframe's groups aggregate to a lazyframe"
    (for ([grouped (in-list (list (group-by-dynamic (lazy sales) "day" #:every "1mo")
                                  (rolling (lazy sales) "day" #:period "4d")))]
          [sold (in-list '((3 3 4) (1 3 5 4)))])
      (check-pred grouped? grouped)
      (define plan (agg grouped total))
      (check-pred lazyframe? plan)
      (check-equal? (~> plan collect (ref "sold") series->list) sold))
    (check-equal? (~> (lazy sales)
                      (rolling "day" #:period "4d")
                      (agg total)
                      (filter (> (col "day") (date 2024 2 1)))
                      collect
                      (ref "sold")
                      series->list)
                  '(5 4)))

  (test-case "agg takes any aggregates, or none"
    (check-equal? (column-names (agg (rolling sales "day" #:period "4d"))) '("day"))
    (check-equal? (column-names
                   (agg (group-by-dynamic sales "day" #:every "1mo" #:group-by "shop") (all)))
                  '("shop" "day" "sold" "k")))

  (test-case "a frame of no rows, or windows of no length, give no groups"
    (define none (head sales 0))
    (for ([grouped (in-list (list (group-by-dynamic none "day" #:every "1mo")
                                  (rolling none "day" #:period "4d")
                                  (group-by-dynamic sales "day" #:every "1d" #:period "0d")))])
      (define frame (agg grouped total))
      (check-equal? (map (lambda (name) (dtype (ref frame name))) (column-names frame))
                    '(date int64))
      (check-equal? (rows frame) '()))
    (define bounded
      (~> none
          (group-by-dynamic "day" #:every "1mo" #:group-by "shop" #:include-boundaries #t)
          (agg total)))
    (check-equal? (for/list ([name (in-list (column-names bounded))])
                    (list name (dtype (ref bounded name))))
                  '(("shop" string) ("_lower_boundary" (datetime microseconds #f))
                    ("_upper_boundary" (datetime microseconds #f)) ("day" date)
                    ("sold" int64))))

  (test-case "a rolling expression is each row's window"
    (define (four-days e #:offset [offset #f] #:closed [closed 'right])
      (only sales (rolling e "day" #:period "4d" #:offset offset #:closed closed)))
    (check-column (four-days total) 'int64 '(1 3 5 4))
    (check-column (four-days total #:closed 'left) 'int64 '(0 1 3 0))
    (check-column (four-days total #:offset "0d") 'int64 '(5 3 0 0))
    (check-column (four-days (len)) 'uint32 '(1 2 2 1))
    (check-column (four-days (sum (filter (col "sold") (> (col "sold") 1)))) 'int64 '(0 2 5 4))
    (check-equal? (series->list (four-days "sold")) '((1) (1 2) (2 3) (4)))
    (check-column (only sales (rolling total "k" #:period "3i")) 'int64 '(1 3 5 4))
    (check-column (only sales (rolling total (+ (col "k") 1) #:period "3i")) 'int64 '(1 3 5 4))
    (check-column (only (head sales 0) (rolling total "day" #:period "4d")) 'int64 '())
    (check-floats (only sales (- (col "sold") (rolling (mean "sold") "day" #:period "4d")))
                  '(0 0.5 0.5 0)))

  (test-case "a rolling expression runs within over and in groups"
    (define week (rolling total "day" #:period "7d"))
    (check-column (only sales (over week "shop")) 'int64 '(1 2 4 4))
    (check-equal? (~> sales (group-by "shop") (agg (alias week "week")) (sort "shop")
                      (ref "week") series->list)
                  '((1 4 4) (2)))
    (check-equal? (~> sales (group-by-dynamic "day" #:every "1mo") (agg week) (ref "sold")
                      series->list)
                  '((1 3) (3) (4)))
    (define peak (max (rolling total "day" #:period "4d")))
    (check-column (only sales (rolling peak "day" #:period "4d")) 'int64 '(1 3 5 4))
    (check-column (~> sales (rolling "day" #:period "4d") (agg peak) (ref "sold"))
                  'int64 '(1 3 5 4))
    (check-column (~> sales (group-by-dynamic "day" #:every "2d" #:period "1d") (agg peak)
                      (ref "sold"))
                  'int64 '(1 3))
    (check-column (~> sales (group-by-dynamic "day" #:every "1w" #:period "2w") (agg peak)
                      (ref "sold"))
                  'int64 '(5 4 4))
    (define daily
      (dataframe [day (for/list ([i 60]) (+days jan i))]
                 [sold (for/list ([i 60]) (modulo (* i 7) 11))]))
    (for ([reduce (in-list (list min sum))]
          [peaks (in-list '((3 9 7) (27 27 26)))])
      (check-column (~> daily
                        (group-by-dynamic "day" #:every "4w" #:period "1mo"
                                          #:start-by 'datapoint)
                        (agg (max (rolling (reduce "sold") "day" #:period "4d")))
                        (ref "sold"))
                    'int64 peaks)))

  (test-case "a window's offset need not be as long as its period"
    (for ([windows (in-list '(("1mo" "-28d" left (3 3 6 7)) ("1mo" "-28d" right (3 6 6 7))
                              ("28d" "-1mo" left (0 0 1 3)) ("28d" "-1mo" right (0 0 3 3))
                              ("1w" "-7d" right (1 3 6 4))))])
      (match-define (list period offset closed sold) windows)
      (check-column (~> sales (rolling "day" #:period period #:offset offset #:closed closed)
                        (agg total) (ref "sold"))
                    'int64 sold)
      (define each (rolling total "day" #:period period #:offset offset #:closed closed))
      (check-column (only sales each) 'int64 sold)
      (check-column (only sales (over each (lit 1))) 'int64 sold)))

  (test-case "one rolling expression serves twice in a plan"
    (define four-days (rolling total "day" #:period "4d"))
    (define reused
      (~> sales
          (with-columns (alias four-days "x") (alias (+ four-days 1) "y"))
          (filter (> (col "sold") 1))
          (with-columns (alias four-days "z"))))
    (for ([name (in-list '("x" "y" "z"))]
          [values (in-list '((3 5 4) (4 6 5) (2 5 4)))])
      (check-equal? (series->list (ref reused name)) values)))

  (test-case "an index out of order is refused, and so is one with nulls"
    (define gap (dataframe [day (list (date 2024 1 1) polars-null)] [shop '("a" "a")]
                           [sold '(1 2)]))
    (for ([reason (in-list '("the index of group-by-dynamic is not sorted"
                             "the index is not sorted within each group"
                             "the index of rolling is not sorted"
                             "the index is not sorted within each group"
                             "the index of group-by-dynamic has nulls"
                             "the index of rolling has nulls"))]
          [grouped
           (in-list
            (list (group-by-dynamic backwards "day" #:every "1mo")
                  (group-by-dynamic backwards "day" #:every "1mo" #:group-by "shop")
                  (rolling backwards "day" #:period "4d")
                  (rolling backwards "day" #:period "4d" #:group-by "shop")
                  (group-by-dynamic gap "day" #:every "1mo" #:group-by "shop")
                  (rolling gap "day" #:period "4d" #:group-by "shop")))])
      (check-exn (regexp (string-append "^agg: .*" reason)) (lambda () (agg grouped total))))
    (check-exn #rx"^select: .*the index of rolling is not sorted"
               (lambda () (select backwards (rolling total "day" #:period "4d")))))

  (test-case "Polars' other refusals are ordinary errors that name the caller"
    (define (refuse rx grouped . aggs)
      (check-exn rx (lambda () (apply agg (grouped) aggs))))
    (refuse #rx"^agg: .*nope" (lambda () (group-by-dynamic sales "nope" #:every "1d")) total)
    (refuse #rx"^agg: .*nope" (lambda () (rolling sales "nope" #:period "1d")) total)
    (refuse #rx"^group-by-dynamic: .*nope"
            (lambda () (group-by-dynamic sales (+ (col "nope") 1) #:every "1d"))
            total)
    (refuse #rx"^rolling: .*nope" (lambda () (rolling sales (+ (col "nope") 1) #:period "1d")) total)
    (refuse #rx"^agg: .*#:every must be a parsed integer"
            (lambda () (group-by-dynamic sales "k" #:every "3d"))
            total)
    (refuse #rx"^agg: .*#:period may not be a parsed integer"
            (lambda () (rolling sales "day" #:period "3i"))
            total)
    (refuse #rx"^agg: .*#:offset may not be a parsed integer"
            (lambda () (group-by-dynamic sales "day" #:every "3d" #:offset "1i"))
            total)
    (refuse #rx"^agg: .*cannot mix month, week, day, and sub-daily units"
            (lambda () (group-by-dynamic sales "day" #:every "1mo3d"))
            total)
    (refuse #rx"^agg: .*more than one"
            (lambda () (rolling sales "day" #:period "1d" #:group-by "day"))
            total)
    (check-exn #rx"^select: .*nope"
               (lambda () (select sales (rolling total "nope" #:period "1d"))))
    (check-exn #rx"^select: .*#:period may not be a parsed integer"
               (lambda () (select sales (over (rolling total "day" #:period "3i") "shop"))))
    (check-exn #rx"^select: .*#:offset must be a parsed integer"
               (lambda ()
                 (select sales
                         (over (rolling total "k" #:period "3i" #:offset "1d") "shop"))))
    (refuse #rx"^agg: .*#:period must be a parsed integer"
            (lambda () (group-by sales "shop"))
            (rolling total "k" #:period "3d")))

  (test-case "a duration too long or too short for the index is an error"
    (check-exn #rx"^agg: .*#:every must be at least 1.s for this index column, got 1ns"
               (lambda () (agg (group-by-dynamic sales "day" #:every "1ns") total)))
    (for ([every (in-list '("18446744073709551616d" "9223372036854775808d" "9223372036854775807d"
                            "9223372036854775807w" "3074457345618258603q" "2562048h"
                            "9223372036854775807ns1ns" "4294967296y" "51539607552mo"
                            "51539607553mo" "270000y"))])
      (check-exn #rx"is too large"
                 (lambda () (agg (group-by-dynamic sales "day" #:every every) total))))
    (define nanos
      (dataframe [at (series (list (datetime 2020 1 1) (datetime 2024 1 1))
                             #:dtype '(datetime nanoseconds #f))]
                 [sold '(1 2)]))
    (define (sums grouped) (series->list (ref (agg grouped total) "sold")))
    (check-equal? (sums (group-by-dynamic nanos "at" #:every "200y")) '(3))
    (check-equal? (sums (rolling nanos "at" #:period "200y")) '(1 3))
    (for ([long (in-list '("300y" "600y" "110000d" "16000w"))])
      (define rx #rx"^agg: .*(too long for the unit of|past the range of)")
      (check-exn rx (lambda () (sums (group-by-dynamic nanos "at" #:every long)))))
    (for ([long (in-list '("400y" "150000d" "21000w"))])
      (check-exn #rx"^agg: .*too long for the unit of the column"
                 (lambda () (sums (rolling nanos "at" #:period long))))))

  (test-case "a misused argument is the caller's violation"
    (for ([bad (in-list (list (lambda () (group-by-dynamic sales "day" #:every "0d"))
                              (lambda () (group-by-dynamic sales "day" #:every "-1d"))
                              (lambda () (group-by-dynamic sales "day" #:every ""))
                              (lambda () (group-by-dynamic sales "day" #:every "1 month"))
                              (lambda () (group-by-dynamic sales "day" #:every "1d-2h"))
                              (lambda () (group-by-dynamic sales "day" #:every 1))
                              (lambda () (group-by-dynamic sales "day" #:every "1d" #:label 'top))
                              (lambda ()
                                (group-by-dynamic sales "day" #:every "1d" #:start-by 'noon))
                              (lambda ()
                                (group-by-dynamic sales "day" #:every "1d" #:closed 'open))
                              (lambda () (group-by-dynamic (col "sold") "day" #:every "1d"))))])
      (check-exn #rx"^group-by-dynamic: contract violation" bad))
    (check-exn #rx"in: the #:period argument of"
               (lambda () (group-by-dynamic sales "day" #:every "1d" #:period "-1d")))
    (for ([bad (in-list (list (lambda () (rolling sales "day" #:period "0d"))
                              (lambda () (rolling total "day" #:period "-1d"))
                              (lambda () (rolling sales "day" #:period "1d" #:offset "late"))
                              (lambda () (rolling (ref sales "sold") "day" #:period "1d"))))])
      (check-exn #rx"^rolling: contract violation" bad))
    (check-exn #rx"expected: frame-only/c.*\n  in: the group-by argument of"
               (lambda () (rolling total "day" #:period "1d" #:group-by "shop"))))

  (test-case "the reference's group-by-dynamic examples"
    (define till (dataframe [day (days 1 2 4 8 9)] [shop '("a" "b" "a" "a" "b")]
                            [sold '(1 2 3 4 5)]))
    (check-equal? (~> till (group-by-dynamic "day" #:every "3d") (agg total) index-and-sold)
                  (list (cons (date 2023 12 31) (days 3 6 9)) '(3 3 4 5)))
    (check-equal? (~> till (group-by-dynamic "day" #:every "3d" #:start-by 'datapoint) (agg total)
                      index-and-sold)
                  (list (days 1 4 7) '(3 3 9)))
    (check-equal? (~> till
                      (group-by-dynamic "day" #:every "1w" #:group-by "shop"
                                        #:include-boundaries #t)
                      (agg total)
                      (sort '("shop" "day"))
                      rows)
                  (for/list ([shop (in-list '("a" "a" "b" "b"))] [day (in-list '(1 8 1 8))]
                             [sold (in-list '(4 4 2 5))])
                    (define end (if (eqv? day 1) 8 15))
                    (list shop (datetime 2024 1 day) (datetime 2024 1 end) (date 2024 1 day)
                          sold)))
    (check-equal? (index-and-sold
                   (~> till
                       (group-by-dynamic "day" #:every "1w" #:period "2d" #:offset "1d"
                                         #:closed 'both #:label 'right)
                       (agg total)))
                  (list (days 4 11) '(5 5)))
    (check-exn #rx"^agg: .*the index of group-by-dynamic is not sorted"
               (lambda ()
                 (~> till (sort "sold" #:descending #t) (group-by-dynamic "day" #:every "1w")
                     (agg total))))
    (check-exn #rx"^group-by-dynamic: contract violation"
               (lambda () (group-by-dynamic till "day" #:every "0d"))))

  (test-case "the reference's rolling examples"
    (define till (dataframe [day (days 1 2 4 8 9)] [shop '("a" "b" "a" "a" "b")]
                            [sold '(1 2 3 4 5)]))
    (check-equal? (~> till (rolling "day" #:period "3d") (agg total) index-and-sold)
                  (list (days 1 2 4 8 9) '(1 3 5 4 9)))
    (check-equal? (~> till
                      (rolling "day" #:period "3d" #:offset "0d" #:closed 'left
                               #:group-by "shop")
                      (agg total)
                      (sort '("shop" "day"))
                      (ref "sold")
                      series->list)
                  '(1 3 4 2 5))
    (define three (rolling total "day" #:period "3d"))
    (check-column (only till three) 'int64 '(1 3 5 4 9))
    (check-floats (only till (- (col "sold") (rolling (mean "sold") "day" #:period "3d")))
                  '(0 0.5 0.5 0 0.5))
    (check-column (only till (over (rolling total "day" #:period "7d") "shop")) 'int64
                  '(1 2 4 7 5))
    (check-equal? (series->list (only till (rolling "sold" "day" #:period "3d" #:offset "-1d"
                                             #:closed 'both)))
                  '((1 2) (1 2 3) (3) (4 5) (4 5)))
    (check-exn #rx"^rolling: contract violation"
               (lambda () (rolling total "day" #:period "3d" #:group-by "shop"))))

  (define-runtime-path stock-path "../../scribblings/data/apple_stock.csv")

  (test-case "the guide's yearly means"
    (define by-date (sort (read-csv stock-path #:try-parse-dates #t) "Date"))
    (define yearly
      (~> by-date
          (group-by-dynamic "Date" #:every "1y")
          (agg (mean "Close"))
          (with-columns (~> (col "Date") dt-year (alias "year")))))
    (check-column (ref yearly "Date") 'date (for/list ([year (in-range 1981 2015)]) (date year)))
    (check-column (ref yearly "year") 'int32 (range 1981 2015))
    (check-floats (head (ref yearly "Close") 5) '(23.5625 11 30.543333 27.583333 18.166667))
    (check-floats (tail (ref yearly "Close") 3) '(560.965 464.955 522.06))
    (define labelled
      (~> by-date
          (group-by-dynamic "Date" #:every "1y" #:label 'datapoint)
          (agg (mean "Close"))
          (head 3)))
    (check-column (ref labelled "Date") 'date
                  (list (date 1981 2 23) (date 1982 7 8) (date 1983 1 3)))
    (check-floats (ref labelled "Close") '(23.5625 11 30.543333)))

  (test-case "the guide's expressions in windows"
    (define days-2021
      (dataframe ["time" (date-range (date 2021 1 1) (date 2021 12 31) "1d" #:eager #t)]))
    (define months
      (~> days-2021
          (group-by-dynamic "time" #:every "1mo" #:period "1mo" #:closed 'left)
          (agg (~> (col "time") cum-count reverse (head 3) (alias "day/eom"))
               (~> (last "time") dt-day (alias "days_in_month")))))
    (define lengths '(31 28 31 30 31 30 31 31 30 31 30 31))
    (check-column (ref months "time") 'date
                  (for/list ([month (in-range 1 13)]) (date 2021 month)))
    (check-column (ref months "day/eom") '(list uint32)
                  (for/list ([n (in-list lengths)]) (list n (- n 1) (- n 2))))
    (check-column (ref months "days_in_month") 'int8 lengths))

  (test-case "the guide's rolling windows and combined groups"
    (check-equal? (~> (dataframe [day (list (date 2021 1 6) (date 2021 1 10))] [sold '(3 4)])
                      (rolling "day" #:period "5d")
                      (agg total)
                      rows)
                  (list (list (date 2021 1 6) 3) (list (date 2021 1 10) 7)))
    (define half-hours
      (dataframe
       ["time" (datetime-range (datetime 2021 12 16) (datetime 2021 12 16 3) "30m" #:eager #t)]
       ["groups" '("a" "a" "a" "b" "b" "a" "a")]))
    (check-equal? (~> half-hours
                      (group-by-dynamic "time" #:every "1h" #:closed 'both #:group-by "groups"
                                        #:include-boundaries #t)
                      (agg (len))
                      (sort '("groups" "time"))
                      rows)
                  (for/list ([group (in-list '("a" "a" "a" "a" "b" "b"))]
                             [hour (in-list '(0 1 2 3 1 2))]
                             [n (in-list '(3 1 2 1 2 1))])
                    (define start (datetime 2021 12 16 hour))
                    (list group start (datetime 2021 12 16 (add1 hour)) start n)))))
