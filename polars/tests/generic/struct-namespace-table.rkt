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
                  #:on '("k") #:how 'left)]
    [points (dataframe [p (list (hash "x" 1 "y" "a") N (hash "x" 3 "y" N))
                          #:dtype '(struct [x i64] [y str])]
                       [w '(10 20 30)])]
    [deep (dataframe [p (list (hash "q" (hash "r" 1)) N (hash "q" N))
                        #:dtype '(struct [q (struct [r i64])])])]
    [colliding (dataframe [p (list (hash "x" 1 "a_x" 2)) #:dtype '(struct [x i64] [a_x i64])])]
    [all-null (dataframe [p (list N N) #:dtype '(struct [x i64])])]))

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
    [json-unicode-keys (select unicode (struct-json-encode "s"))]
    [with-fields-add-replace
     (select points (struct-with-fields "p"
                                        (alias (* (field "x") 2) "z")
                                        (alias (field "y") "label")
                                        (alias (+ (field "x") 10) "x")))]
    [with-fields-unaliased-replace (select points (struct-with-fields "p" (* (field "x") 2)))]
    [with-fields-none (select points (struct-with-fields "p"))]
    [with-fields-spliced
     (select points
             (struct-with-fields "p" (list (alias (field "x") "a") (alias (field "y") "b"))))]
    [with-fields-frame-column (select points (struct-with-fields "p" "w"))]
    [with-fields-frame-regex (select points (struct-with-fields "p" "^w$"))]
    [with-fields-column-and-field
     (select points (struct-with-fields "p" (alias (+ (col "w") (field "x")) "s")))]
    [with-fields-literal (select points (struct-with-fields "p" (alias (lit 5) "k")))]
    [with-fields-aggregate-broadcasts
     (select points (struct-with-fields "p" (alias (sum (field "x")) "s")))]
    [with-fields-names-cast (select points (struct-with-fields "p" (cast (field "x" "y") 'str)))]
    [with-fields-names-list-cast
     (select points (struct-with-fields "p" (cast (field '("x" "y")) 'str)))]
    [with-fields-named-as-column (select points (struct-with-fields "p" (alias (field "x") "p")))]
    [with-fields-nested-add
     (select deep (struct-with-fields "p" (struct-with-fields (field "q")
                                                              (alias (+ (field "r") 1) "s"))))]
    [with-fields-nested-lift
     (select deep (struct-with-fields "p" (alias (struct-field (field "q") "r") "rr")))]
    [with-fields-all-null (select all-null (struct-with-fields "p" (alias (* (field "x") 2) "z")))]
    [with-fields-zero-fields (select zero-fields (struct-with-fields "s" (alias (lit "v") "k")))]
    [with-fields-no-rows (select no-rows (struct-with-fields "s" (alias (* (field "age") 2) "z")))]
    [with-fields-stacked (select stacked (struct-with-fields "person" (alias (field "age") "a")))]
    [with-fields-masked (select masked (struct-with-fields "s" (alias (sum (field "a")) "t")))]
    [with-fields-wide
     (select wide (struct-with-fields "s" (alias (field "z") "z2") (alias (field "e") "e2")))]
    [with-fields-on-as-struct
     (select points (struct-with-fields (as-struct "w") (alias (+ (field "w") 1) "v")))]
    [with-fields-missing-field-raises
     (select points (struct-with-fields "p" (field "nope")))
     "field `nope` does not exist on struct with fields [\"x\", \"y\"]"]
    [with-fields-star-is-a-name-raises (select points (struct-with-fields "p" (field "*")))
                                       "field `*` does not exist"]
    [with-fields-regex-is-a-name-raises (select points (struct-with-fields "p" (field "^x$")))
                                        "field `^x$` does not exist"]
    [with-fields-string-is-a-column-raises (select points (struct-with-fields "p" "y"))
                                           "unable to find column \"y\""]
    [with-fields-duplicate-raises
     (select points (struct-with-fields "p" (alias (lit 1) "z") (alias (lit 2) "z")))
     "field with name `z` has more than one occurrence"]
    [with-fields-nested-scope-raises
     (select deep (struct-with-fields "p" (struct-with-fields (field "q") (alias (field "q") "s"))))
     "field `q` does not exist on struct with fields [\"r\"]"]
    [with-fields-nested-prefix-raises
     (select deep (struct-with-fields
                   "p" (name-prefix-fields (struct-with-fields (field "q") (alias (field "r") "rr"))
                                           "a_")))
     "field not found: r"]
    [with-fields-on-flat-raises (select flat (struct-with-fields "v" (alias (lit 1) "k")))
                                "struct.with_fields operation not supported for dtype `i64`"]
    [with-fields-missing-column-raises (select points (struct-with-fields "zz" (field "x")))
                                       "unable to find column \"zz\""]
    [field-outside-select-raises (select points (field "x"))
                                 "`field` called outside of struct-with-fields"]
    [field-outside-list-eval-raises (select lists (list-eval "v" (field "a")))
                                    "`field` called outside of struct-with-fields"]
    [field-beside-struct-field-raises (select points (+ (struct-field "p" "x") (field "x")))
                                      "`field` called outside of struct-with-fields"]
    [prefix-fields (select points (name-prefix-fields "p" "a_"))]
    [suffix-fields (select points (name-suffix-fields "p" "_b"))]
    [prefix-empty (select points (name-prefix-fields "p" ""))]
    [prefix-nested (select deep (name-prefix-fields "p" "a_"))]
    [suffix-nested (select deep (name-suffix-fields "p" "_b"))]
    [prefix-twice (select points (name-prefix-fields (name-prefix-fields "p" "a_") "b_"))]
    [prefix-then-suffix (select points (name-suffix-fields (name-prefix-fields "p" "a_") "_b"))]
    [prefix-unicode (select points (name-prefix-fields "p" "é"))]
    [prefix-collides (select colliding (name-prefix-fields "p" "a_"))]
    [prefix-after-alias (select points (name-prefix-fields (alias (col "p") "pp") "a_"))]
    [prefix-then-unnest (select points (struct-unnest (name-prefix-fields "p" "a_")))]
    [prefix-then-with-fields
     (select points (struct-with-fields (name-prefix-fields "p" "a_") (alias (field "a_x") "k")))]
    [prefix-zero-fields (select zero-fields (name-prefix-fields "s" "a_"))]
    [prefix-no-rows (select no-rows (name-prefix-fields "s" "a_"))]
    [prefix-stacked (select stacked (name-prefix-fields "person" "a_"))]
    [prefix-on-flat-raises
     (select flat (name-prefix-fields "v" "a_"))
     "prefix_fields operation not supported for dtype `i64` (expected: Struct)"]
    [suffix-on-flat-raises (select flat (name-suffix-fields "v" "_b"))
                           "suffix_fields operation not supported for dtype `i64`"]
    [prefix-on-list-raises (select lists (name-prefix-fields "v" "a_")) "dtype `list[struct[1]]`"]))

;; Known Python faults: #436.
(define inherited-cases
  (map (match-lambda [(list name form) (list name form "polars panicked")])
       '([json-binary-panics (select binary (struct-json-encode "s"))]
         [star-field-named-star-panics (select star (struct-field "s" "*"))]
         [unnest-field-named-star-panics (select star (struct-unnest "s"))])))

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
    [series-unnest-no-rows (struct-unnest (ref no-rows "s"))]
    [with-fields-in-with-columns
     (with-columns points (struct-with-fields "p" (alias (field "x") "z")))]
    [with-fields-in-filter
     (filter points (> (struct-field (struct-with-fields "p" (alias (field "x") "z")) "z") 1))]
    [with-fields-in-agg
     (sort (agg (group-by points "w") (struct-with-fields "p" (alias (field "x") "z"))) "w")]
    [prefix-in-with-columns (with-columns points (name-prefix-fields "p" "a_"))]
    [prefix-in-agg (sort (agg (group-by points "w") (name-prefix-fields "p" "a_")) "w")]
    [field-outside-with-columns-raises (with-columns points (field "x"))
                                       "`field` called outside of struct-with-fields"]
    [field-outside-filter-raises (filter points (> (field "x") 1))
                                 "`field` called outside of struct-with-fields"]
    [field-outside-agg-raises (agg (group-by points "w") (field "x"))
                              "`field` called outside of struct-with-fields"]))

(define cases (append selection-cases inherited-cases context-cases))

(define run
  (make-runner fixtures #:require '((only gregor date moment) (only gregor/period microseconds))))
