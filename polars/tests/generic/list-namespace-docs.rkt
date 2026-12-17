#lang racket/base

(module+ test
  (require rackunit
           racket/match
           racket/runtime-path
           (only-in racket/list append-map splitf-at)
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

  ;; The section's definitions as the manual's evaluator reads them: a name bound earlier
  ;; in the reference cannot head a bare dataframe clause.
  (define-values (earlier section)
    (splitf-at (definitions (read-manual reference-path))
               (match-lambda [(list name _) (not (eq? name 'weather))])))

  (define run
    (make-runner
     (append (map (match-lambda [(list name _) (list name #f)]) earlier)
             (filter (match-lambda [(list name _) (memq name '(weather warm posts))]) section))))

  (test-case "the reference and example 78 give what they show"
    (for ([row (in-list
                `([(select weather "city"
                           (alias (list-len "temps") "n")
                           (alias (list-max "temps") "max")
                           (alias (list-mean "temps") "mean"))
                   (("city" string ("Oslo" "Rome" "Bern"))
                    ("n" uint32 (3 2 0))
                    ("max" int64 (7 25 ,N))
                    ("mean" float64 (5.0 23.0 ,N)))]
                  [(select weather
                           (alias (list-sum "temps") "sum")
                           (alias (list-min "temps") "min")
                           (alias (list-n-unique "temps") "distinct"))
                   (("sum" int64 (10 46 0))
                    ("min" int64 (3 21 ,N))
                    ("distinct" uint32 (3 2 0)))]
                  [(select weather
                           (alias (list-get "temps" 1 #:null-on-oob #t) "second")
                           (alias (list-first "temps") "first")
                           (alias (list-last "temps") "last"))
                   (("second" int64 (7 25 ,N))
                    ("first" int64 (3 21 ,N))
                    ("last" int64 (,N 25 ,N)))]
                  [(select weather
                           (alias (list-head "temps" 2) "head")
                           (alias (list-tail "temps" 1) "tail")
                           (alias (list-slice "temps" 1) "rest"))
                   (("head" (list int64) ((3 7) (21 25) ()))
                    ("tail" (list int64) ((,N) (25) ()))
                    ("rest" (list int64) ((7 ,N) (25) ())))]
                  [(select weather
                           (alias (list-sort "temps" #:descending #t #:nulls-last #t) "sorted")
                           (alias (list-reverse "temps") "reversed")
                           (alias (list-drop-nulls "temps") "clean"))
                   (("sorted" (list int64) ((7 3 ,N) (25 21) ()))
                    ("reversed" (list int64) ((,N 7 3) (25 21) ()))
                    ("clean" (list int64) ((3 7) (21 25) ())))]
                  [(select weather
                           (alias (list-contains "temps" 21) "has 21")
                           (alias (list-any warm) "any")
                           (alias (list-all warm) "all"))
                   (("has 21" boolean (#f #t #f))
                    ("any" boolean (#f #t #f))
                    ("all" boolean (#f #t #t)))]
                  [(select posts
                           (alias (list-join "tags" "-") "joined")
                           (alias (list-join "tags" "-" #:ignore-nulls #f) "strict")
                           (alias (list-unique "tags" #:maintain-order #t) "distinct")
                           (alias (list-n-unique "tags") "n"))
                   (("joined" string ("b-a-b" "c" ,N))
                    ("strict" string ("b-a-b" ,N ,N))
                    ("distinct" (list string) (("b" "a") ("c" ,N) ,N))
                    ("n" uint32 (2 2 ,N)))]
                  [(select posts (~> (col "tags") list-sort (list-join ",")))
                   (("tags" string ("a,b,b" "c" ,N)))]
                  [(select weather (list-eval "temps" (+ (/ (* (element) 9) 5.0) 32)))
                   (("temps" (list float64) ((37.4 44.6 ,N) (69.80000000000001 77.0) ())))]
                  [(select weather (list-eval "temps" (rank (element) #:descending #t)))
                   (("temps" (list float64) ((2.0 1.0 ,N) (2.0 1.0) ())))]
                  [(select weather (list-eval "temps" (filter (element) (> (element) 5))))
                   (("temps" (list int64) ((7) (21 25) ())))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run form)) expected))))

  (test-case "list-tail on a plain list drops elements, as the reference shows"
    (check-equal? (run '(list-tail '(1 2 3) 1)) '(2 3)))

  (test-case "the reference's errors name the verb that ran the plan"
    (for ([e (in-list '((list-len "city")
                        (list-get "temps" 0)
                        (list-contains "temps" "21")
                        (list-sort "city")
                        (list-join "temps" "-")
                        (element)
                        (list-eval "temps" (col "city"))))])
      (check-exn (regexp (who-prefix 'select)) (lambda () (run `(select weather ,e)))
                 (format "~s" e)))
    (check-exn (contract-violation-of 'list-head) (lambda () (run '(list-head "temps" -1))))))
