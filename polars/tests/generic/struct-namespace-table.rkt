#lang racket/base

(require racket/runtime-path
         (only-in racket/match match-lambda)
         (only-in polars/tests/generic/frame-table make-runner read-record))

(provide cases fixtures recorded run)

(define-runtime-path expected-file "../../scribblings/data/struct-namespace-expected.rktd")

(define recorded (read-record expected-file))

(define fixtures
  '([N polars-null]
    [people (dataframe [person (list (hash "age" 31 "name" "Ann") (hash "age" N "name" "Bob") N)
                               #:dtype '(struct [age i64] [name str])])]
    [wide (dataframe
           [s (list (hash "l" '(1 2) "st" (hash "x" 1) "f" +nan.0 "d" (date 2024 1 2) "c" "p"
                          "e" "y" "a" (vector 1 2) "b" #t "z" (moment 2020 1 1 #:tz "Europe/London")
                          "du" (microseconds 5000) "u" 18446744073709551615)
                    (hash "l" N "st" N "f" -0.0 "d" N "c" N "e" N "a" N "b" N "z" N "du" N "u" N)
                    N)
              #:dtype '(struct [l (list i64)] [st (struct [x i64])] [f f64] [d date]
                               [c categorical] [e (enum x y)] [a (array i64 2)] [b bool]
                               [z (datetime microseconds "Europe/London")]
                               [du (duration microseconds)] [u u64])])]
    [clash (dataframe [a '(9 8)] [s (list (hash "a" 1) (hash "a" 2))])]
    [star (dataframe [s (list (hash "*" 1))])]
    [binary (select (dataframe [b '("x")]) (alias (as-struct (cast "b" 'binary)) "s"))]
    [array-after-null (dataframe [s (list (hash "k" N) (hash "k" (vector 3 4)))
                                    #:dtype '(struct [k (array i64 2)])])]
    [list-of-structs (dataframe [v (list (list (hash "a" 1)) N) #:dtype '(list (struct [a i64]))])]
    [zero-fields (dataframe [s (list (hash) (hash)) #:dtype '(struct)])]
    [unicode (dataframe [s (list (hash "é" 1 "λ" "x"))])]
    [flat (dataframe [v '(1 2)])]
    [lists (dataframe [v (list (list (hash "a" 1)) (list (hash "a" 2) (hash "a" 3)))])]
    [no-rows (dataframe [s '() #:dtype '(struct [age i64] [name str])])]
    [keyed (dataframe [g '("a" "b" "a")]
                      [s (list (hash "g" 1 "x" 2) (hash "g" 3 "x" 4) (hash "g" 5 "x" N))])]
    [stacked (vstack people people)]
    [masked (join (dataframe [k '(1 2)])
                  (dataframe [k '(1)] [s (list (hash "a" 1 "b" "x"))])
                  #:on '("k") #:how 'left)]))

(define selection-cases
  '([field-name (select people (struct-field "person" "name"))]
    [field-two (select people (struct-field "person" "name" "age"))]
    [field-list (select people (struct-field "person" '("name" "age")))]
    [field-star (select people (struct-field "person" "*"))]
    [field-regex (select people (struct-field "person" "^n.*$"))]
    [field-regexp (select people (struct-field "person" #rx"^n"))]
    [field-overlap (select people (struct-field "person" "^.*e$" "age"))]
    [field-none (select people (struct-field "person" "^zz$"))]
    [field-index-0 (select people (struct-field "person" 0))]
    [field-index-minus-1 (select people (struct-field "person" -1))]
    [field-height-raises (select people (struct-field "person" "height")) "height"]
    [field-name-and-missing-raises (select people (struct-field "person" "name" "zz")) "\"zz\""]
    [field-index-5-raises (select people (struct-field "person" 5))
                          "cannot get the 5-th column when schema has 2 columns"]
    [field-on-flat-raises (select flat (struct-field "v" "a")) "a"]
    [star-on-flat-raises (select flat (struct-field "v" "*"))
                         "struct.field operation not supported for dtype `i64`"]
    [field-on-list-of-structs-raises (select list-of-structs (struct-field "v" "a")) "a"]
    [field-in-list-eval (select list-of-structs (list-eval "v" (struct-field (element) "a")))]
    [unnest-people (select people (struct-unnest "person"))]
    [unnest-wide (select wide (struct-unnest "s"))]
    [unnest-zero-fields (select zero-fields (struct-unnest "s"))]
    [unnest-no-rows (select no-rows (struct-unnest "s"))]
    [unnest-stacked (select stacked (struct-unnest "person"))]
    [unnest-on-flat-raises (select flat (struct-unnest "v"))
                           "struct.field operation not supported for dtype `i64`"]
    [rename-two (select people (struct-rename-fields "person" '("years" "who")))]
    [rename-wide (select wide (struct-rename-fields "s" '("A" "B" "C" "D" "E" "F" "G" "H" "I"
                                                          "J" "K")))]
    [rename-on-flat-raises (select flat (struct-rename-fields "v" '("a")))
                           "invalid series dtype: expected `Struct`, got `i64`"]
    [json-people (select people (struct-json-encode "person"))]
    [json-wide (select wide (struct-json-encode "s"))]
    [json-zero-fields (select zero-fields (struct-json-encode "s"))]
    [json-on-flat (select flat (struct-json-encode "v"))]
    [json-on-list (select lists (struct-json-encode "v"))]
    [json-no-rows (select no-rows (struct-json-encode "s"))]
    [json-unicode-keys (select unicode (struct-json-encode "s"))]))

;; The faults of #436 (S2, S3) and #425 (S1) that this leg leaves standing, recorded from
;; Python: fixing one turns its case red.
(define inherited-cases
  (append
   '([json-array-after-null (select array-after-null (struct-json-encode "s"))])
   (map (match-lambda [(list name form) (list name form "polars panicked")])
        '([json-binary-panics (select binary (struct-json-encode "s"))]
          [star-field-named-star-panics (select star (struct-field "s" "*"))]
          [unnest-field-named-star-panics (select star (struct-unnest "s"))]))))

(define context-cases
  '([clash-in-select-raises (select clash "a" (struct-field "s" "a"))
                            "projections contained duplicate output name 'a'"]
    [unnest-clash-in-select-raises (select clash "a" (struct-unnest "s"))
                                   "projections contained duplicate output name 'a'"]
    [clash-in-with-columns (with-columns clash (struct-field "s" "a"))]
    [unnest-in-with-columns (with-columns people (struct-unnest "person"))]
    [field-in-filter (filter people (> (struct-field "person" "age") 30))]
    [field-in-agg (sort (agg (group-by keyed "g") (struct-field "s" "x")) "g")]
    [star-in-agg-raises (agg (group-by keyed "g") (struct-unnest "s"))
                        "column with name 'g' has more than one occurrence"]
    [series-unnest-people (struct-unnest (ref people "person"))]
    [series-unnest-zero-fields (struct-unnest (ref zero-fields "s"))]
    [series-unnest-no-rows (struct-unnest (ref no-rows "s"))]))

(define cases (append selection-cases inherited-cases context-cases))

(define run
  (make-runner fixtures #:require '((only gregor date moment) (only gregor/period microseconds))))
