#lang racket/base

(module+ test
  (require rackunit
           (only-in gregor date)
           (only-in threading ~>)
           (only-in polars
                    agg alias col dataframe dtype ewm-mean ewm-mean-by ewm-std ewm-var group-by
                    over polars-null ref select series series->list series-name sort)
           (only-in polars/tests/generic/test-fixtures check-column check-floats))

  (define none polars-null)
  (define x (series '(1 2 3 5) #:name "x"))
  (define days (series (for/list ([d (in-list '(1 2 3 5))]) (date 2024 1 d))))

  (define (only frame e) (ref (select frame (alias e "out")) "out"))

  (test-case "each spelling of one decay gives one mean"
    (for ([smoothed (in-list (list (ewm-mean x #:com 1) (ewm-mean x #:span 3)
                                   (ewm-mean x #:half-life 1) (ewm-mean x #:alpha 1/2)))])
      (check-floats smoothed '(1 1.6666666666666665 2.4285714285714284 3.8)))
    (check-floats (ewm-mean x #:com 1 #:span #f #:half-life #f #:alpha #f)
                  '(1 1.6666666666666665 2.4285714285714284 3.8))
    (check-floats (ewm-mean x #:com 0) '(1 2 3 5))
    (check-floats (ewm-mean x #:alpha 1) '(1 2 3 5))
    (check-equal? (series-name (ewm-mean x #:com 1)) "x"))

  (test-case "adjust, min-samples and ignore-nulls are Python's"
    (check-floats (ewm-mean x #:com 1 #:adjust #f) '(1 1.5 2.25 3.625))
    (check-floats (ewm-mean x #:com 1 #:min-samples 3) (list none none 2.4285714285714284 3.8))
    (define holed (series (list 1 none 3 5)))
    (check-floats (ewm-mean holed #:com 1) (list 1 none 2.6 4.076923076923077))
    (check-floats (ewm-mean holed #:com 1 #:ignore-nulls #t)
                  (list 1 none 2.333333333333333 3.8571428571428568)))

  (test-case "a std and a var take a bias"
    (check-floats (ewm-std x #:com 1)
                  (list none 0.7071067811865476 0.9636241116594315 1.7443787268988187))
    (check-floats (ewm-var x #:com 1) (list none 0.5 0.9285714285714286 3.042857142857143))
    (check-floats (ewm-std x #:com 1 #:bias #t)
                  '(0 0.4714045207910317 0.7284313590846836 1.3759844960366863))
    (check-floats (ewm-var x #:com 1 #:bias #t)
                  '(0 0.22222222222222224 0.5306122448979592 1.8933333333333335))
    (check-floats (ewm-var x #:com 1 #:adjust #f) (list none 0.5 1.1 3.4047619047619047))
    (check-floats (ewm-std x #:com 0) (list none none none none)))

  (test-case "an ewm result is a float, and an empty column stays empty"
    (check-equal? (dtype (ewm-mean (series '(1 2) #:dtype 'float32) #:com 1)) 'float32)
    (define no-rows (series '() #:dtype 'int64))
    (for ([smoothed (in-list (list (ewm-mean no-rows #:com 1) (ewm-std no-rows #:com 1)
                                   (ewm-var no-rows #:com 1)
                                   (ewm-mean-by no-rows no-rows #:half-life "1i")))])
      (check-column smoothed 'float64 '())))

  (test-case "ewm-mean-by decays by the time between rows"
    (define ks (series '(1 2 3 5)))
    (check-floats (ewm-mean-by x days #:half-life "1d") '(1 1.5 2.25 4.3125))
    (check-floats (ewm-mean-by x ks #:half-life "1i") '(1 1.5 2.25 4.3125))
    (check-floats (ewm-mean-by x (series '(5 3 2 1)) #:half-life "1i") '(1.5 3 4 5))
    (define holed (series (list 1 none 3 5)))
    (check-floats (ewm-mean-by holed ks #:half-life "1i") (list 1 none 2.5 4.375))
    (check-floats (ewm-mean-by x holed #:half-life "1i") (list 1 none 2.5 4.375)))

  (test-case "Polars refuses a half-life or a by column it cannot use"
    (for ([reason (in-list '("#:half-life cannot be negative" "expected #:half-life to be a constant"
                             "expected leading integer" "have different lengths"))]
          [by (in-list (list days days days (series '(1 2))))]
          [half-life (in-list '("-1d" "1mo" "often" "1i"))])
      (check-exn (regexp (string-append "^ewm-mean-by: .*" (regexp-quote reason)))
                 (lambda () (ewm-mean-by x by #:half-life half-life)))))

  (test-case "an ewm expression runs within over and inside agg"
    (define shops
      (dataframe [shop '("a" "a" "b" "b")]
                 [day (list (date 2024 1 1) (date 2024 1 2) (date 2024 1 1) (date 2024 1 2))]
                 [sold '(1 2 3 5)]))
    (check-floats (only shops (over (ewm-mean "sold" #:com 1) "shop"))
                  '(1 1.6666666666666665 3 4.333333333333333))
    (check-floats (only shops (over (ewm-mean-by "sold" (col "day") #:half-life "1d") "shop"))
                  '(1 1.5 3 4))
    (define grouped
      (~> shops
          (group-by "shop")
          (agg (alias (ewm-mean "sold" #:com 1) "smooth"))
          (sort "shop")))
    (check-equal? (map length (series->list (ref grouped "smooth"))) '(2 2)))

  (test-case "a misused argument is the caller's violation"
    (for ([bad (in-list (list (lambda () (ewm-mean x))
                              (lambda () (ewm-mean x #:com #f))
                              (lambda () (ewm-mean x #:com 1 #:span 3))
                              (lambda () (ewm-mean x #:com -1))
                              (lambda () (ewm-mean x #:com +inf.0))
                              (lambda () (ewm-mean x #:span 0.5))
                              (lambda () (ewm-mean x #:half-life 0))
                              (lambda () (ewm-mean x #:alpha 0))
                              (lambda () (ewm-mean x #:alpha 1.5))
                              (lambda () (ewm-mean x #:com 1 #:min-samples -1))))])
      (check-exn #rx"^ewm-mean: contract violation" bad))
    (check-exn #rx"exactly one of #:com, #:span, #:half-life and #:alpha"
               (lambda () (ewm-std x)))
    (check-exn #rx"^ewm-mean-by: contract violation"
               (lambda () (ewm-mean-by x "day" #:half-life "1d"))))

  (test-case "the reference's ewm examples"
    (define visits (series '(1 4 2 9 3) #:name "visits"))
    (define smooth '(1 3 2.428571428571429 5.933333333333334 4.419354838709678))
    (check-floats (ewm-mean visits #:com 1) smooth)
    (check-floats (ewm-mean visits #:alpha 0.5) smooth)
    (check-floats (ewm-mean visits #:span 3 #:adjust #f) '(1 2.5 2.25 5.625 4.3125))
    (check-floats (ewm-mean (series (list 1 none 3)) #:half-life 1 #:ignore-nulls #t)
                  (list 1 none 2.333333333333333))
    (check-floats (ewm-std visits #:com 1 #:min-samples 3)
                  (list none none 1.3887301496588271 4.254409477236529 3.4318244935950193))
    (check-floats (ewm-var visits #:com 1 #:bias #t)
                  '(0 2 1.1020408163265305 11.262222222222222 7.598335067637878))
    (check-exn #rx"^ewm-mean: contract violation" (lambda () (ewm-mean visits #:com 1 #:span 3)))
    (define stall
      (dataframe [day (for/list ([d (in-list '(1 2 4 5 9))]) (date 2024 3 d))]
                 [sold '(3 5 2 8 4)]))
    (check-floats (only stall (ewm-mean-by "sold" "day" #:half-life "2d"))
                  '(3 3.585786437626905 2.7928932188134525 4.318019484660536 4.079504871165134))))
