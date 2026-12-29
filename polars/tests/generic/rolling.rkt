#lang racket/base

(module+ test
  (require rackunit
           (only-in gregor date datetime)
           (only-in gregor/time time)
           (only-in racket/list make-list)
           (only-in threading ~>)
           (only-in polars
                    agg alias col dataframe dtype explain group-by lazy lit max over polars-null ref
                    rolling-kurtosis rolling-max rolling-mean rolling-median rolling-min
                    rolling-quantile rolling-rank rolling-skew rolling-std rolling-sum rolling-var
                    select series series->list series-name sort sum with-columns)
           (only-in polars/tests/generic/test-fixtures check-column check-floats))

  (define none polars-null)

  (define (only frame e) (ref (select frame (alias e "out")) "out"))

  (define x (series '(1 2 3 4 5) #:name "x"))
  (define visits (series '(1 4 2 9 3) #:name "visits"))
  (define k (series '(1 2 3 5 9)))
  (define days (series (for/list ([d (in-list '(1 2 3 5 9))]) (date 2024 1 d))))

  (test-case "a window of rows ends at each row and needs all of them"
    (check-floats (rolling-mean x 2) (list none 1.5 2.5 3.5 4.5))
    (check-column (rolling-sum x 2) 'int64 (list none 3 5 7 9))
    (check-column (rolling-min x 2) 'int64 (list none 1 2 3 4))
    (check-column (rolling-max x 2) 'int64 (list none 2 3 4 5))
    (check-floats (rolling-median visits 3) (list none none 2 4 3))
    (check-floats (rolling-std x 2) (cons none (make-list 4 0.7071067811865476)))
    (check-floats (rolling-var x 2) (cons none (make-list 4 1/2)))
    (check-equal? (series-name (rolling-mean x 2)) "x"))

  (test-case "min-samples keeps a short window, and center puts its row in the middle"
    (check-column (rolling-sum x 4 #:min-samples 1 #:center #t) 'int64 '(3 6 10 14 12))
    (check-column (rolling-sum x 3 #:center #t) 'int64 (list none 6 9 12 none))
    (check-column (rolling-sum x 2 #:min-samples 0) 'int64 '(1 3 5 7 9))
    (check-floats (rolling-mean x 3 #:center #t) (list none 2 3 4 none))
    (check-floats (rolling-median x 3 #:center #t) (list none 2 3 4 none)))

  (test-case "a window longer than the column holds every row"
    (for ([values (in-list `((1 4 2) (1 ,none 2)))] [median (in-list '(2 1.5))])
      (define ys (series values))
      (check-floats (rolling-median ys 4294967295 #:min-samples 1 #:center #t)
                    (make-list 3 median))
      (check-floats (rolling-median ys 4294967295) (make-list 3 none))))

  (test-case "a null counts for no sample"
    (define holed (series (list 1 none 3 4 none)))
    (check-floats (rolling-mean holed 2) (list none none none 3.5 none))
    (check-floats (rolling-mean holed 2 #:min-samples 1) '(1 1 3 3.5 4))
    (check-column (rolling-sum holed 2 #:min-samples 1) 'int64 '(1 1 3 7 4))
    (check-column (rolling-rank holed 2 #:min-samples 1 #:method 'min) 'uint32
                  (list 1 none 1 2 none))
    (check-column (rolling-rank holed 0) 'float64 (make-list 5 none))
    (check-column (rolling-rank holed 0 #:method 'dense) 'uint32 (make-list 5 none)))

  (test-case "an empty column stays empty, in the dtype of a full one"
    (define empty-ints (series '() #:dtype 'int64))
    (check-column (rolling-sum empty-ints 3) 'int64 '())
    (for ([roll (in-list (list rolling-mean rolling-median rolling-std rolling-var rolling-rank
                               rolling-skew rolling-kurtosis))])
      (check-column (roll empty-ints 3) 'float64 '()))
    (check-column (rolling-rank empty-ints 3 #:method 'dense) 'uint32 '())
    (check-column (rolling-sum empty-ints "2i" #:by empty-ints) 'int64 '())
    (define empty-dates (series '() #:dtype 'date))
    (for ([roll (in-list (list rolling-mean rolling-median))])
      (check-column (roll empty-dates 2) '(datetime microseconds #f) '())))

  (test-case "a rolling result has Polars' dtype"
    (define dates (series (list (date 2024 1 1) (date 2024 1 3))))
    (check-column (rolling-sum (series '(#t #f #t)) 2) 'uint32 (list none 1 1))
    (check-column (rolling-mean dates 2) '(datetime microseconds #f)
                  (list none (datetime 2024 1 2)))
    (check-column (rolling-max dates 2) 'date (list none (date 2024 1 3)))
    (for ([roll (in-list (list rolling-mean rolling-median))])
      (check-equal? (dtype (roll (series '(1.0 2.0) #:dtype 'float32) 2)) 'float32))
    (check-column (rolling-mean (series '("a" "b")) 1) 'float64 (list none none))
    (check-exn #rx"^rolling-sum: .*str" (lambda () (rolling-sum (series '("a" "b")) 1)))
    (check-exn #rx"^rolling-rank: .*str" (lambda () (rolling-rank (series '("a" "b")) 1))))

  (test-case "weights multiply the rows of each window"
    (check-floats (rolling-mean visits 3 #:weights '(1 2 1)) (list none none 2.75 4.25 5.75))
    (check-floats (rolling-sum x 3 #:weights '(1 2 3)) (list none none 14 20 26))
    (check-floats (rolling-min x 3 #:weights '(1 2 3)) (list none none 1 2 3))
    (check-floats (rolling-max x 3 #:weights '(1 2 3)) (list none none 9 12 15))
    (check-floats (rolling-var x 3 #:weights '(1 2 3))
                  (list* none none (make-list 3 0.5555555555555571)))
    (check-floats (rolling-std x 3 #:weights '(1 2 3))
                  (list* none none (make-list 3 0.745355992499931)))
    (check-floats (rolling-mean x 3 #:weights '(1 2 3) #:min-samples 1)
                  '(1 1.6 2.3333333333333335 3.3333333333333335 4.333333333333333))
    (check-floats (rolling-mean x 3 #:weights '(1 2 3) #:min-samples 1 #:center #t)
                  '(1.6 2.3333333333333335 3.3333333333333335 4.333333333333333
                        4.666666666666667)))

  (test-case "a weighted median or quantile takes full windows"
    (define ys (series '(1 4 2 8 5)))
    (define medians '(1.8333333333333335 5.333333333333333 4.5))
    (check-floats (rolling-median ys 3 #:weights '(1 2 3)) (list* none none medians))
    (check-floats (rolling-median ys 3 #:weights '(1 2 3) #:center #t)
                  `(,none ,@medians ,none))
    (check-floats (rolling-median ys 4 #:weights '(1 2 3 1) #:center #t)
                  (list none none 2.0 5.5 none))
    (check-floats (rolling-quantile ys 0.4 3 #:interpolation 'linear #:weights '(1 2 3))
                  (list none none 1.6666666666666665 4.8 4.0))
    (for ([center (in-list '(#t #f))])
      (check-floats (rolling-median (series '(1 2)) 3 #:weights '(1 1 1) #:center center)
                    (list none none))))

  (test-case "a weighted mean, median or quantile of dates and times is one"
    (define dates (series (for/list ([d (in-list '(1 2 4 8))]) (date 2024 3 d))))
    (define medians (list none (datetime 2024 3 1 12) (datetime 2024 3 3) (datetime 2024 3 6)))
    (check-column (rolling-mean dates 2 #:weights '(1 2)) '(datetime microseconds #f)
                  (list none (datetime 2024 3 1 16) (datetime 2024 3 3 8) (datetime 2024 3 6 16)))
    (for ([rolled (in-list (list (rolling-median dates 2) (rolling-median dates 2 #:weights '(1 2))
                                 (rolling-quantile dates 1/2 2 #:interpolation 'linear
                                                   #:weights '(1 2))))])
      (check-column rolled '(datetime microseconds #f) medians))
    (check-column (rolling-mean (series (list (time 1) (time 2) (time 4))) 2 #:weights '(1 2))
                  'time (list none (time 1 40) (time 3 20))))

  (test-case "weights refuse nulls, text, and dates in any other reduction"
    (check-exn #rx"^rolling-mean: .*weights take a column without nulls"
               (lambda () (rolling-mean (series (list 1 none 3)) 2 #:weights '(1 1))))
    (check-exn #rx"^rolling-median: .*weights take a column without nulls"
               (lambda () (rolling-median (series (list 1 none 3)) 2 #:weights '(1 1))))
    (check-exn #rx"^rolling-mean: .*weights take numbers.*got dtype `str`"
               (lambda () (rolling-mean (series '("a" "b")) 2 #:weights '(1 1))))
    (for ([roll (in-list (list rolling-sum rolling-min rolling-max rolling-std rolling-var))])
      (check-exn #rx"weights take numbers, and dates and times only in a mean.*got dtype `date`"
                 (lambda () (roll days 2 #:weights '(1 1))))))

  (test-case "a quantile interpolates between the values of its window"
    (define ys (series '(1 4 2 9)))
    (for ([interpolation (in-list '(nearest linear lower higher midpoint equiprobable))]
          [values (in-list '((2 4) (1.6 3.2) (1 2) (2 4) (1.5 3) (1 2)))])
      (check-floats (rolling-quantile ys 0.3 3 #:interpolation interpolation)
                    (list* none none values)))
    (define at (series '(1 2 3 4)))
    (check-floats (rolling-quantile ys 0.3 "3i" #:by at) '(1 1 2 4))
    (check-floats (rolling-quantile ys 0.3 "3i" #:by at #:interpolation 'linear)
                  '(1 1.9 1.6 3.2)))

  (test-case "a rank is of the row's own value among its window's"
    (define ys (series '(2 2 1 3 2)))
    (define by (series '(1 2 3 4 5)))
    (check-column (rolling-rank ys 3) 'float64 (list none none 1.0 3.0 2.0))
    (check-column (rolling-rank ys 3 #:center #t) 'float64 (list none 2.5 1.0 3.0 none))
    (check-column (rolling-rank ys "3i" #:by by) 'float64 '(1.0 1.5 1.0 3.0 2.0))
    (for ([method (in-list '(min max dense))]
          [ranks (in-list '((1 1 1 3 2) (1 2 1 3 2) (1 1 1 3 2)))])
      (check-column (rolling-rank ys 3 #:method method) 'uint32 (list none none 1 3 2))
      (check-column (rolling-rank ys "3i" #:by by #:method method) 'uint32 ranks))
    (define (random-ranks seed)
      (series->list (rolling-rank (series '(5 5 5 5 5 5)) 6 #:min-samples 1
                                  #:method 'random #:seed seed)))
    (check-equal? (random-ranks 7) (random-ranks 7))
    (for ([rank (in-list (random-ranks #f))] [most (in-naturals 1)])
      (check-true (<= 1 rank most)))
    (check-column (rolling-rank ys 4294967295 #:min-samples 1 #:method 'min) 'uint32
                  '(1 1 1 4 2)))

  (test-case "a rank by a column keeps its dtype where no row has a rank"
    (define no-rows (series '() #:dtype 'int64))
    (define grouped
      (dataframe [g '(1 1 2 2)] [y '(2 1 5 7)] [at (series (list none none 1 2))]))
    (for ([method (in-list '(average min max dense random))]
          [kind (in-list '(float64 uint32 uint32 uint32 uint32))])
      (define (ranks y k) (rolling-rank y "2i" #:by k #:method method))
      (check-column (ranks no-rows no-rows) kind '())
      (check-column (ranks x (series (make-list 5 none) #:dtype 'int64)) kind (make-list 5 none)))
    (check-column (only grouped (over (rolling-rank "y" "2i" #:by "at") "g")) 'float64
                  (list none none 1.0 2.0))
    (check-column (only grouped (over (rolling-rank "y" "2i" #:by "at" #:method 'min) "g")) 'uint32
                  (list none none 1 2)))

  (test-case "skew and kurtosis take a bias, and kurtosis a definition"
    (define ys (series '(1 4 2 9)))
    (check-floats (rolling-skew ys 3) (list none none 0.3818017741606063 0.47033046033698594))
    (check-floats (rolling-skew ys 3 #:bias #f)
                  (list none none 0.9352195295828245 1.1520696383139373))
    (check-floats (rolling-skew ys 3 #:center #t #:min-samples 1)
                  '(0 0.3818017741606063 0.47033046033698594 0))
    (define (kurtosis fisher bias)
      (rolling-kurtosis ys 4 #:fisher fisher #:bias bias))
    (check-floats (rolling-kurtosis ys 4) (list none none none -1))
    (check-floats (kurtosis #f #t) (list none none none 2))
    (check-floats (kurtosis #t #f) (list none none none 1.5))
    (check-floats (kurtosis #f #f) (list none none none 4.5))
    (check-exn #rx"^rolling-skew: " (lambda () (rolling-skew (series '("a")) 1))))

  (test-case "with by a window is a duration before each row's own time"
    (for ([by (in-list (list k days))] [window (in-list '("2i" "2d"))])
      (check-floats (rolling-mean x window #:by by) '(1 1.5 2.5 4 5))
      (check-column (rolling-sum x window #:by by) 'int64 '(1 3 5 4 5))
      (check-column (rolling-min x window #:by by) 'int64 '(1 1 2 4 5))
      (check-column (rolling-max x window #:by by) 'int64 '(1 2 3 4 5))
      (check-floats (rolling-median x window #:by by) '(1 1.5 2.5 4 5))
      (check-floats (rolling-std x window #:by by)
                    (list none 0.7071067811865476 0.7071067811865476 none none))
      (check-floats (rolling-var x window #:by by) (list none 0.5 0.5 none none))
      (check-column (rolling-sum x window #:by by #:min-samples 2) 'int64
                    (list none 3 5 none none))))

  (test-case "closed chooses the ends of a window with by"
    (check-column (rolling-sum x 2 #:closed 'right) 'int64 (list none 3 5 7 9))
    (for ([closed (in-list '(right left both none))]
          [sums (in-list '((1 3 5 4 5) (0 1 3 3 0) (1 3 6 7 5) (0 1 2 0 0)))]
          [means (in-list `((1 1.5 2.5 4 5) (,none 1 1.5 3 ,none) (1 1.5 2 3.5 5)
                                            (,none 1 2 ,none ,none)))])
      (check-column (rolling-sum x "2i" #:by k #:closed closed) 'int64 sums)
      (check-floats (rolling-mean x "2i" #:by k #:closed closed) means)))

  (test-case "a window over one value spreads it over the rows"
    (define d (dataframe ["x" '(1 2 3)] ["k" '(1 2 3)] ["g" '(1 1 2)]))
    (define total (sum "x"))
    (define (spread e) (ref (with-columns d (alias e "out")) "out"))
    (for ([e (in-list (list (rolling-median total 1) (rolling-quantile total 1/2 1)
                            (rolling-mean total 1 #:weights '(2)) (rolling-median (lit 6) 1)))])
      (check-column (spread e) 'float64 '(6.0 6.0 6.0)))
    (check-column (spread (rolling-rank total 1 #:method 'min)) 'uint32 '(1 1 1))
    (check-column (spread (rolling-rank total "1i" #:by (max "k"))) 'float64 '(1.0 1.0 1.0))
    (check-column (only d (over (rolling-median total 1) "g")) 'float64 '(3.0 3.0 3.0))
    (check-column (~> (group-by d "g") (agg (rolling-median total 1)) (ref "x"))
                  'float64 '(3.0 3.0)))

  (test-case "a plan names the function"
    (define d (lazy (dataframe ["x" '(1 2)] ["k" '(1 2)])))
    (check-regexp-match #rx"rolling_quantile" (explain (select d (rolling-median "x" 2))))
    (check-regexp-match #rx"rolling_rank_by"
                        (explain (select d (rolling-rank "x" "2i" #:by "k")))))

  (test-case "the by column may be unsorted, repeat itself and hold nulls"
    (check-column (rolling-sum x "2i" #:by (series '(5 4 3 2 1))) 'int64 '(3 5 7 9 5))
    (check-column (rolling-sum x "1i" #:by (series '(1 1 2 2 3))) 'int64 '(3 3 7 7 5))
    (check-column (rolling-sum (series '(1 2 3 5)) "2i" #:by (series (list none 1 none 2)))
                  'int64 (list none 2 none 7)))

  (test-case "Polars refuses a by column or a window it cannot measure"
    (for ([reason (in-list '("the #:by column must be as long" "the window must be strictly positive"
                             "strictly positive" "'2i', not '2d'" "expected leading integer"
                             "unsupported data type"))]
          [window (in-list '("2i" "0i" "-2i" "2d" "often" "2i"))]
          [by (in-list (list (series '(1 2)) k k k k (series '("a" "b" "c" "d" "e"))))])
      (check-exn (regexp (string-append "^rolling-mean: .*" (regexp-quote reason)))
                 (lambda () (rolling-mean x window #:by by))))
    (check-exn #rx"^rolling-rank: .*#:closed 'right or 'both"
               (lambda () (rolling-rank x "2i" #:by k #:closed 'left))))

  (define shops
    (dataframe [shop '("a" "a" "b" "b")]
               [day (list (date 2024 1 1) (date 2024 1 2) (date 2024 1 1) (date 2024 1 5))]
               [sold '(1 2 3 5)]))

  (test-case "a rolling expression takes names or expressions, and runs within over"
    (for ([e (in-list (list (rolling-sum "sold" "2d" #:by "day")
                            (rolling-sum (col "sold") "2d" #:by (col "day"))))])
      (check-column (only shops (over e "shop")) 'int64 '(1 3 3 5)))
    (check-column (only shops (over (rolling-sum "sold" 2) "shop")) 'int64 (list none 3 none 8))
    (check-floats (only shops (over (rolling-sum "sold" 2 #:weights '(1 2)) "shop"))
                  (list none 5 none 13))
    (check-floats (only shops (over (rolling-median "sold" 2 #:weights '(1 2)) "shop"))
                  (list none 1.5 none 4)))

  (test-case "a rolling expression aggregates to a list for each group"
    (define grouped
      (~> shops
          (group-by "shop")
          (agg (alias (rolling-sum "sold" 2) "rows")
               (alias (rolling-sum "sold" "2d" #:by "day") "days"))
          (sort "shop")))
    (check-equal? (series->list (ref grouped "rows")) (list (list none 3) (list none 8)))
    (check-equal? (series->list (ref grouped "days")) '((1 3) (3 5))))

  (define-check (check-violations name thunks)
    (for ([bad (in-list thunks)])
      (check-exn (regexp (string-append "^" name ": contract violation")) bad)))

  (test-case "a misused argument is the caller's violation"
    (check-violations
     "rolling-mean"
     (list (lambda () (rolling-mean x "2d"))
           (lambda () (rolling-mean x 2 #:by k))
           (lambda () (rolling-mean x 2 #:closed 'left))
           (lambda () (rolling-mean x "2i" #:by k #:center #t))
           (lambda () (rolling-mean x "2i" #:by k #:weights '(1 1)))
           (lambda () (rolling-mean x 2 #:min-samples 3))
           (lambda () (rolling-mean x 2 #:weights '(1)))
           (lambda () (rolling-mean x 2 #:weights '(1 +nan.0)))
           (lambda () (rolling-mean x 0 #:weights '()))
           (lambda () (rolling-mean x -1))
           (lambda () (rolling-mean x "2i" #:by "k"))
           (lambda () (rolling-mean "x" "2i" #:by k))))
    (check-violations "rolling-median"
                      (list (lambda ()
                              (rolling-median x 2 #:weights '(1 1) #:min-samples 1))))
    (check-violations "rolling-quantile" (list (lambda () (rolling-quantile x 1.5 2))
                                               (lambda () (rolling-quantile x +nan.0 2))))
    (check-violations "rolling-rank" (list (lambda () (rolling-rank x 2 #:method 'ordinal))
                                           (lambda () (rolling-rank x "2i"))))
    (check-violations "rolling-skew" (list (lambda () (rolling-skew x "2i"))
                                           (lambda () (rolling-skew x 2 #:min-samples 3))))
    (check-violations "rolling-kurtosis" (list (lambda () (rolling-kurtosis x "2i"))))
    (check-exn #rx"a window that is a duration takes #:by" (lambda () (rolling-mean x "2d")))
    (check-exn #rx"with #:by the window is a duration" (lambda () (rolling-mean x 2 #:by k)))
    (check-exn #rx"#:closed takes #:by" (lambda () (rolling-mean x 2 #:closed 'left))))

  (test-case "the reference's rolling examples"
    (check-floats (rolling-mean visits 3) (list none none 2.3333333333333335 5 4.666666666666667))
    (check-floats (rolling-mean visits 3 #:center #t)
                  (list none 2.3333333333333335 5 4.666666666666667 none))
    (check-floats (rolling-mean visits 3 #:min-samples 1)
                  '(1 2.5 2.3333333333333335 5 4.666666666666667))
    (check-floats (rolling-mean visits 3 #:weights '(1 2 1)) (list none none 2.75 4.25 5.75))
    (define stall
      (dataframe [day (for/list ([d (in-list '(1 2 4 5 9))]) (date 2024 3 d))]
                 [sold '(3 5 2 8 4)]))
    (define summed
      (with-columns stall (alias (rolling-sum "sold" "3d" #:by "day") "3-days")
        (alias (rolling-max "sold" "3d" #:by "day" #:closed 'left) "before")))
    (check-column (ref summed "3-days") 'int64 '(3 8 7 10 4))
    (check-column (ref summed "before") 'int64 (list none 3 5 5 none))
    (define trailing
      (select stall (alias (rolling-min "sold" 2) "min") (alias (rolling-median "sold" 3) "median")))
    (check-column (ref trailing "min") 'int64 (list none 3 2 2 4))
    (check-floats (ref trailing "median") (list none none 3 5 4))
    (check-column (rolling-sum (ref stall "sold") "3d" #:by (ref stall "day") #:min-samples 2)
                  'int64 (list none 8 7 10 none))
    (check-exn #rx"^rolling-mean: .*a window that is a duration takes #:by"
               (lambda () (rolling-mean visits "3d")))
    (check-exn #rx"^rolling-mean: .*#:weights has a number for each row of the window"
               (lambda () (rolling-mean visits 3 #:weights '(1 2))))
    (check-floats (rolling-quantile visits 0.25 3) (list none none 2 4 3))
    (check-floats (rolling-quantile visits 0.25 3 #:interpolation 'linear)
                  (list none none 1.5 3 2.5))
    (check-floats (rolling-std visits 3)
                  (list none none 1.5275252316519468 3.605551275463989 3.7859388972001824))
    (check-floats (rolling-var visits 3 #:ddof 0)
                  (list none none 1.5555555555555556 8.666666666666666 9.555555555555555))
    (check-column (rolling-rank visits 3) 'float64 (list none none 2.0 3.0 2.0))
    (define twos (series '(2 2 2)))
    (check-column (rolling-rank twos 3 #:min-samples 1 #:method 'dense) 'uint32 '(1 1 1))
    (check-column (rolling-rank twos 3 #:min-samples 1 #:method 'random #:seed 1) 'uint32 '(1 2 1))
    (check-floats (rolling-skew visits 3)
                  (list none none 0.3818017741606063 0.47033046033698594 0.6520121170440463))
    (check-floats (rolling-skew visits 3 #:bias #f)
                  (list none none 0.9352195295828245 1.1520696383139373 1.5970969928697363))
    (check-floats (rolling-kurtosis visits 4) (list none none none -1 -0.839476813317479))
    (check-floats (rolling-kurtosis visits 4 #:fisher #f #:bias #f)
                  (list none none none 4.5 5.703923900118908))))
