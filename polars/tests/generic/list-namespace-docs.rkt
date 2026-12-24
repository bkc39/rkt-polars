#lang racket/base

(module+ test
  (require rackunit
           racket/match
           racket/runtime-path
           (only-in polars polars-null)
           (only-in polars/tests/generic/frame-table
                    columns-of make-runner manual-definitions manual-runner)
           (only-in polars/tests/test-helpers contract-violation-of raised-by who-prefix))

  (define N polars-null)

  (define run (manual-runner 'weather 'city '(weather warm posts)))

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
                   (("temps" (list int64) ((7) (21 25) ())))]
                  [(select weather
                           (alias (list-median "temps") "median")
                           (alias (list-std "temps") "std")
                           (alias (list-var "temps" #:ddof 0) "var"))
                   (("median" float64 (5.0 23.0 ,N))
                    ("std" float64 (2.8284271247461903 2.8284271247461903 ,N))
                    ("var" float64 (4.0 4.0 ,N)))]
                  [(select weather
                           (alias (list-arg-min "temps") "min")
                           (alias (list-arg-max "temps") "max"))
                   (("min" uint32 (0 0 ,N))
                    ("max" uint32 (1 1 ,N)))]
                  [(select weather
                           (alias (list-shift "temps") "shifted")
                           (alias (list-shift "temps" -1) "back"))
                   (("shifted" (list int64) ((,N 3 7) (,N 21) ()))
                    ("back" (list int64) ((7 ,N ,N) (25 ,N) ())))]
                  [(select weather
                           (alias (list-diff "temps") "diff")
                           (alias (list-diff "temps" #:null-behavior 'drop) "dropped"))
                   (("diff" (list int64) ((,N 4 ,N) (,N 4) ()))
                    ("dropped" (list int64) ((4 ,N) (4) ())))]
                  [(select weather
                           (alias (list-agg "temps" (- (max (element)) (min (element)))) "range")
                           (alias (list-filter "temps" (> (element) 5)) "warm"))
                   (("range" int64 (4 4 ,N))
                    ("warm" (list int64) ((7) (21 25) ())))]
                  [(select weather (~> "temps"
                                       (list-filter (> (element) 21))
                                       (list-item #:allow-empty #t)))
                   (("temps" int64 (,N 25 ,N)))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run form)) expected))))

  (define-runtime-path guide-path "../../scribblings/guide/expressions.scrbl")

  (define run-guide
    (make-runner (manual-definitions guide-path '(weather-text weather result result2 families
                                                   weather-by-day rank-pct favourites))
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
                           (~> "children"
                               (list-agg (min (struct-field (element) "age")))
                               (alias "min_age"))
                           (~> "children"
                               (list-agg (max (struct-field (element) "age")))
                               (alias "max_age")))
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

  (test-case "a namespace function on a series gives a series, as the reference shows"
    (check-equal? (columns-of (run '(list-len (series '((1 2) ()) #:name "v"))))
                  '(("v" uint32 (2 0))))
    (check-exn (raised-by 'list-len "expected List data type for list operation, got: Int64")
               (lambda () (run '(list-len (series '(1 2)))))))

  (test-case "list-tail on a plain list drops elements, as the reference shows"
    (check-equal? (run '(list-tail '(1 2 3) 1)) '(2 3)))

  (test-case "the reference's errors name the verb that ran the plan"
    (for ([e (in-list '((list-len "city")
                        (list-get "temps" 0)
                        (list-contains "temps" "21")
                        (list-sort "city")
                        (list-join "temps" "-")
                        (element)
                        (list-eval "temps" (col "city"))
                        (list-arg-min "city")
                        (list-item "temps")
                        (list-filter "temps" (element))))])
      (check-exn (regexp (who-prefix 'select)) (lambda () (run `(select weather ,e)))
                 (format "~s" e)))
    (for ([form (in-list '((list-head "temps" -1)
                           (list-std "temps" #:ddof -1)
                           (list-shift "temps" 1.5)))])
      (check-exn (contract-violation-of (car form)) (lambda () (run form)) (format "~s" form)))))
