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

  (define-runtime-path guide-path "../../scribblings/guide/expressions.scrbl")

  (define run-guide
    (make-runner
     (filter (match-lambda [(list name _) (memq name '(weather result result2 families ages
                                                                weather-by-day rank-pct
                                                                favourites))])
             (definitions (read-manual guide-path)))
     #:require '(gregor)))

  (test-case "the guide's lists section gives what Python's lists_and_arrays.py does"
    (for ([row (in-list
                `([(dataframe
                    [names '(("Anne" "Averill" "Adams") ("Brandon" "Brooke" "Borden" "Branson")
                             ("Camila" "Campbell") ("Dennis" "Doyle"))]
                    [children_ages '((5 7) () () (8 11 18))]
                    [medical_appointments (list '() '() '() (list (datetime 2022 5 22 16 30)))])
                   (("names" (list string) (("Anne" "Averill" "Adams")
                                            ("Brandon" "Brooke" "Borden" "Branson")
                                            ("Camila" "Campbell")
                                            ("Dennis" "Doyle")))
                    ("children_ages" (list int64) ((5 7) () () (8 11 18)))
                    ("medical_appointments" (list (datetime microseconds #f))
                                            (() () () (,(run-guide '(datetime 2022 5 22 16 30))))))]
                  [(dataframe
                    [bit_flags '(#(#t #t #t #t #f) #(#f #t #t #t #t)) #:dtype '(array bool 5)]
                    [tic_tac_toe '(#(#(" " "x" "o") #(" " "x" " ") #("o" "x" " "))
                                   #(#("o" "x" "x") #(" " "o" "x") #(" " " " "o")))
                                 #:dtype '(array (array str 3) 3)])
                   (("bit_flags" (array boolean 5) (#(#t #t #t #t #f) #(#f #t #t #t #t)))
                    ("tic_tac_toe" (array (array string 3) 3)
                                   (#(#(" " "x" "o") #(" " "x" " ") #("o" "x" " "))
                                    #(#("o" "x" "x") #(" " "o" "x") #(" " " " "o")))))]
                  [(select (explode weather "temperatures" #:empty-as-null #f) "temperatures")
                   (("temperatures" string
                                    ("20" "5" "5" "E1" "7" "13" "19" "9" "6" "20"
                                     "18" "8" "16" "11" "23" "E2" "8" "E2" "E2" "E2" "90" "70" "40"
                                     "19" "24" "E9" "16" "6" "12" "10" "22"
                                     "E2" "E0" "15" "7" "8" "10" "E1" "24" "17" "13" "6"
                                     "14" "8" "E0" "16" "22" "24" "E1")))]
                  [(select (with-columns weather
                             (~> "temperatures" (list-head 3) (alias "head"))
                             (~> "temperatures" (list-tail 3) (alias "tail"))
                             (~> "temperatures" (list-slice -3 2) (alias "two_next_to_last")))
                           "head" "tail" "two_next_to_last")
                   (("head" (list string)
                            (("20" "5" "5") ("18" "8" "16") ("19" "24" "E9") ("E2" "E0" "15")
                             ("14" "8" "E0")))
                    ("tail" (list string)
                            (("9" "6" "20") ("90" "70" "40") ("12" "10" "22") ("17" "13" "6")
                             ("22" "24" "E1")))
                    ("two_next_to_last" (list string)
                                        (("9" "6") ("90" "70") ("12" "10") ("17" "13")
                                         ("22" "24"))))]
                  [(select result "errors") (("errors" uint32 (1 4 1 3 2)))]
                  [(select result2 "errors") (("errors" uint32 (1 4 1 3 2)))]
                  [(select families
                           (~> "children"
                               (list-eval (~> (element)
                                              (sort-by #:by (struct-field (element) "age")
                                                       #:descending #t)
                                              (struct-field "name")))
                               (alias "names_by_age"))
                           (alias (list-min ages) "min_age")
                           (alias (list-max ages) "max_age"))
                   (("names_by_age" (list string)
                                    (("Averill" "Anne") ("Brandon" "Branson" "Brooke") ("Camila")
                                     ("Dina" "Doyle" "Dennis")))
                    ("min_age" int64 (5 9 19 8))
                    ("max_age" int64 (7 12 19 18)))]
                  [(~> weather-by-day
                       (with-columns (alias (concat-list (exclude (all) "station")) "all_temps"))
                       (select (~> "all_temps" (list-eval rank-pct) (alias "temps_rank"))))
                   (("temps_rank" (list float64)
                                  ((0.33 1.0 0.67) (0.83 0.83 0.33) (1.0 0.67 0.33)
                                   (0.67 1.0 0.33) (0.33 1.0 0.67) (0.67 1.0 0.33)
                                   (0.33 1.0 0.67) (1.0 0.67 0.33) (1.0 0.67 0.33)
                                   (0.33 0.67 1.0))))]
                  [(select favourites
                           (alias (arr-join "first_last" " ") "name")
                           (arr-sort "fav_numbers")
                           (alias (arr-max "fav_numbers") "largest_fav")
                           (alias (arr-sum "fav_numbers") "summed")
                           (alias (arr-contains "fav_numbers" 3) "likes_3"))
                   (("name" string ("Anne Adams" "Brandon Branson" "Camila Campbell"
                                    "Dennis Doyle"))
                    ("fav_numbers" (array int32 3) (#(0 1 42) #(2 3 5) #(13 21 34) #(3 7 73)))
                    ("largest_fav" int32 (42 5 34 73))
                    ("summed" int32 (43 10 68 83))
                    ("likes_3" boolean (#f #t #f #t)))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run-guide form)) expected))))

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
