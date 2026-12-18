#lang racket/base

(module+ test
  (require rackunit
           racket/match
           racket/runtime-path
           (only-in racket/list append-map remove-duplicates splitf-at)
           (only-in polars polars-null)
           (only-in polars/tests/generic/frame-table columns-of make-runner)
           (only-in polars/tests/test-helpers contract-violation-of read-manual who-prefix))

  (define-runtime-path reference-path "../../scribblings/reference.scrbl")

  (define N polars-null)

  (define (definitions form)
    (match form
      [(list 'define (? symbol? name) value) (list (list name value))]
      [(list 'define-enum name _ ...) (list (list name #f))]
      [(list parts ...) (append-map definitions parts)]
      [_ '()]))

  (define-values (earlier section)
    (splitf-at (definitions (read-manual reference-path))
               (match-lambda
                 [(list 'readings (list 'dataframe (list 'station _ ...) _ ...)) #f]
                 [_ #t])))

  (define run
    (make-runner
     (append (map (match-lambda [(list name _) (list name #f)]) earlier)
             (filter (match-lambda [(list name _) (memq name '(readings hot codes))])
                     (remove-duplicates section #:key car)))))

  (test-case "the reference and example 79 give what they show for arrays"
    (for ([row (in-list
                `([(select readings "station"
                           (alias (arr-len "temps") "n")
                           (alias (arr-max "temps") "max")
                           (alias (arr-mean "temps") "mean"))
                   (("station" string ("Oslo" "Rome" "Bern"))
                    ("n" uint32 (3 3 ,N))
                    ("max" int64 (7 25 ,N))
                    ("mean" float64 (5.0 23.0 ,N)))]
                  [(select readings
                           (alias (arr-sum "temps") "sum")
                           (alias (arr-min "temps") "min")
                           (alias (arr-n-unique "temps") "distinct"))
                   (("sum" int64 (10 69 ,N))
                    ("min" int64 (3 21 ,N))
                    ("distinct" uint32 (3 3 ,N)))]
                  [(select readings
                           (alias (arr-get "temps" 1) "second")
                           (alias (arr-first "temps") "first")
                           (alias (arr-last "temps") "last"))
                   (("second" int64 (7 25 ,N))
                    ("first" int64 (3 21 ,N))
                    ("last" int64 (,N 23 ,N)))]
                  [(select readings
                           (alias (arr-head "temps" 2) "head")
                           (alias (arr-tail "temps" 1) "tail")
                           (alias (arr-slice "temps" 1) "rest"))
                   (("head" (list int64) ((3 7) (21 25) ,N))
                    ("tail" (list int64) ((,N) (23) ,N))
                    ("rest" (list int64) ((7 ,N) (25 23) ,N)))]
                  [(select (drop-nulls readings) (arr-head "temps" 2 #:as-array #t))
                   (("temps" (array int64 2) (#(3 7) #(21 25))))]
                  [(select readings
                           (alias (arr-sort "temps" #:descending #t #:nulls-last #t) "sorted")
                           (alias (arr-reverse "temps") "reversed")
                           (alias (arr-unique "temps" #:maintain-order #t) "distinct"))
                   (("sorted" (array int64 3) (#(7 3 ,N) #(25 23 21) ,N))
                    ("reversed" (array int64 3) (#(,N 7 3) #(23 25 21) ,N))
                    ("distinct" (list int64) ((3 7 ,N) (21 25 23) ,N)))]
                  [(select readings
                           (alias (arr-contains "temps" 21) "has 21")
                           (alias (arr-any hot) "any")
                           (alias (arr-all hot) "all"))
                   (("has 21" boolean (#f #t ,N))
                    ("any" boolean (#f #t ,N))
                    ("all" boolean (#f #t ,N)))]
                  [(select codes (arr-join "c" "-") (alias (arr-join "c" "-" #:ignore-nulls #f) "strict"))
                   (("c" string ("a-b" "c" ,N))
                    ("strict" string ("a-b" ,N ,N)))]
                  [(select readings (arr-eval "temps" (+ (/ (* (element) 9) 5.0) 32)))
                   (("temps" (array float64 3) (#(37.4 44.6 ,N) #(69.80000000000001 77.0 73.4) ,N)))]
                  [(select readings (arr-eval "temps" (filter (element) (> (element) 5)) #:as-list #t))
                   (("temps" (list int64) ((7) (21 25 23) ,N)))]
                  [(select readings (~> (col "temps") arr->list (list->array 3)))
                   (("temps" (array int64 3) (#(3 7 ,N) #(21 25 23) ,N)))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run form)) expected))))

  (test-case "the reference's array errors name the verb that ran the plan, or the caller"
    (for ([e (in-list '((arr-len "station") (arr-get "temps" 3) (arr-contains "temps" "21")
                        (arr-sort "station") (arr-join "temps" "-") (arr-eval "temps" (sum (element)))
                        (list->array "temps" 3)))])
      (check-exn (regexp (who-prefix 'select)) (lambda () (run `(select readings ,e)))
                 (format "~s" e)))
    (check-exn (contract-violation-of 'arr-head)
               (lambda () (run '(arr-head "temps" "n" #:as-array #t))))))
