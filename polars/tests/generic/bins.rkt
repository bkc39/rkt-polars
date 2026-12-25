#lang racket/base

(module+ test
  (require rackunit
           (only-in threading ~>)
           (only-in polars
                    agg alias col count cut dataframe dataframe->hash dtype group-by over
                    polars-null qcut ref select series series->list series-name sort
                    struct-field with-columns))

  (define none polars-null)

  (define-check (check-column actual kind values)
    (check-equal? (dtype actual) kind)
    (check-equal? (series->list actual) values))

  (define people (dataframe [age (list 5 18 40 90 none)]))
  (define (only frame e) (ref (select frame (alias e "out")) "out"))
  (define (field-values s name) (series->list (struct-field s name)))

  (test-case "cut puts each value in the bin its right end closes"
    (define bins '(enum |(-inf, 18]| |(18, 65]| |(65, inf]|))
    (define labels (list "(-inf, 18]" "(-inf, 18]" "(18, 65]" "(65, inf]" none))
    (check-column (only people (cut "age" '(18 65))) bins labels)
    (check-column (only people (cut (col "age") '(65 18))) bins labels)
    (check-column (only people (cut "age" '(18 65) #:left-closed #t))
                  '(enum |[-inf, 18)| |[18, 65)| |[65, inf)|)
                  (list "[-inf, 18)" "[18, 65)" "[18, 65)" "[65, inf)" none))
    (check-column (only people (cut "age" '())) '(enum |(-inf, inf]|)
                  (append (build-list 4 (lambda (_) "(-inf, inf]")) (list none)))
    (check-column (cut (series '(1.0 +nan.0)) '(1/2)) '(enum |(-inf, 0.5]| |(0.5, inf]|)
                  (list "(0.5, inf]" none)))

  (test-case "cut names its bins, and an Enum of them sorts in their order"
    (define banded (cut (ref people "age") '(18 65) #:labels '("child" "adult" "senior")))
    (check-column banded '(enum child adult senior) (list "child" "child" "adult" "senior" none))
    (check-equal? (series-name banded) "age")
    (check-equal? (series->list (sort (cut (series '(70 3 30)) '(18 65)
                                           #:labels '("child" "adult" "senior"))))
                  '("child" "adult" "senior")))

  (test-case "include-breaks gives each bin's right end beside its label"
    (for ([binned (in-list (list (cut (ref people "age") '(18 65) #:include-breaks #t
                                      #:labels '("a" "b" "c"))
                                 (qcut (ref people "age") '(0 1) #:include-breaks #t
                                       #:labels '("a" "b" "c"))))]
          [breaks (in-list (list (list 18.0 18.0 65.0 +inf.0 none)
                                 (list 5.0 90.0 90.0 90.0 none)))]
          [labels (in-list (list (list "a" "a" "b" "c" none) (list "a" "b" "b" "b" none)))])
      (check-equal? (field-values binned "breakpoint") breaks)
      (check-equal? (field-values binned "category") labels)))

  (test-case "qcut takes quantiles or a number of bins"
    (define ages (ref people "age"))
    (define halves (list "low" "low" "high" "high" none))
    (check-column (qcut ages 2 #:labels '("low" "high")) 'categorical halves)
    (check-column (qcut ages '(1/2) #:labels '("low" "high")) 'categorical halves)
    (check-column (qcut ages 2) 'categorical
                  (list "(-inf, 29]" "(-inf, 29]" "(29, inf]" "(29, inf]" none))
    (check-column (qcut ages 1) 'categorical
                  (append (build-list 4 (lambda (_) "(-inf, inf]")) (list none))))

  (test-case "a binned expression groups, and is cut within each group by over"
    (define tall (dataframe [team '("a" "a" "b" "b")] [cm '(150 190 170 210)]))
    (check-equal? (dataframe->hash
                   (~> (group-by tall (alias (cut "cm" '(180) #:labels '("short" "tall")) "band"))
                       (agg (alias (count "cm") "people"))
                       (sort "band")))
                  (hash "band" #("short" "tall") "people" #(2 2)))
    (check-equal? (series->list (only tall (over (qcut "cm" 2 #:labels '("lo" "hi")) "team")))
                  '("lo" "hi" "lo" "hi")))

  (test-case "qcut refuses quantiles at one value unless allowed"
    (define ones (series '(1 1 1 1)))
    (define (refused) (qcut ones '(0.25 0.5)))
    (check-exn #rx"^qcut: .*quantiles are not unique while #:allow-duplicates is #f" refused)
    (check-column (qcut ones '(0.25 0.5) #:allow-duplicates #t) 'categorical
                  (build-list 4 (lambda (_) "(-inf, 1]")))
    (check-column (qcut ones '(0.25 0.5) #:allow-duplicates #t #:labels '("a" "b" "a"))
                  'categorical '("a" "a" "a" "a")))

  (test-case "a misused argument is the caller's violation"
    (for ([bad (in-list (list (lambda () (cut "age" 18))
                              (lambda () (cut "age" '(18 18.0)))
                              (lambda () (cut "age" '(+nan.0)))
                              (lambda () (cut "age" '(+inf.0)))
                              (lambda () (cut "age" (list (expt 10 400))))
                              (lambda () (cut "age" '(18) #:labels '("a")))
                              (lambda () (cut "age" '(18) #:labels '("a" "a")))
                              (lambda () (cut "age" '(18) #:labels '(a b)))))])
      (check-exn #rx"^cut: contract violation" bad))
    (for ([bad (in-list (list (lambda () (qcut "age" 0))
                              (lambda () (qcut "age" 70000))
                              (lambda () (qcut "age" '(1.5)))
                              (lambda () (qcut "age" '(+nan.0)))
                              (lambda () (qcut "age" 3 #:labels '("a" "b")))
                              (lambda () (qcut "age" '(1/2) #:labels '("a")))))])
      (check-exn #rx"^qcut: contract violation" bad)))

  (test-case "the reference's cut and qcut examples"
    (define guests (dataframe [who '("Ada" "Bo" "Cy" "Di")] [age '(12 34 65 71)]))
    (define banded
      (with-columns guests
        (alias (cut "age" '(18 65)) "bin")
        (alias (cut "age" '(18 65) #:labels '("child" "adult" "senior") #:left-closed #t)
               "band")))
    (check-equal? (series->list (ref banded "bin"))
                  '("(-inf, 18]" "(18, 65]" "(18, 65]" "(65, inf]"))
    (check-equal? (series->list (ref banded "band")) '("child" "adult" "senior" "senior"))
    (check-equal? (series->list (cut (series '(12 71)) '(18) #:include-breaks #t))
                  (list (hash "breakpoint" 18.0 "category" "(-inf, 18]")
                        (hash "breakpoint" +inf.0 "category" "(18, inf]")))
    (check-exn #rx"^cut: contract violation"
               (lambda () (cut "age" '(18 65) #:labels '("young" "old"))))
    (define scores (series '(55 61 70 88) #:name "score"))
    (check-equal? (series->list (qcut scores 2 #:labels '("lower" "upper")))
                  '("lower" "lower" "upper" "upper"))
    (check-equal? (series->list (qcut scores '(0.25 0.75)))
                  '("(-inf, 59.5]" "(59.5, 74.5]" "(59.5, 74.5]" "(74.5, inf]"))
    (check-exn #rx"^qcut: .*not unique" (lambda () (qcut (series '(1 1 1 2)) 4)))
    (check-equal? (series->list (qcut (series '(1 1 1 2)) 4 #:allow-duplicates #t))
                  '("(-inf, 1]" "(-inf, 1]" "(-inf, 1]" "(1.25, inf]"))))
