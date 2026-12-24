#lang racket/base

(require racket/runtime-path
         (only-in racket/list append-map)
         (only-in racket/match match* match-define match-lambda)
         (only-in polars/tests/generic/frame-table make-runner read-record))

(provide cases fixtures list-functions recorded run wrong-dtype-text)

(define-runtime-path expected-file "../../scribblings/data/list-namespace-expected.rktd")

(define recorded (read-record expected-file))

(define fixtures
  '([main (dataframe [v (list (list 3 1 polars-null 3) '() polars-null '(2))]
                     [i '(0 0 0 -1)]
                     [n (list 2 1 1 polars-null)]
                     [k '(3 1 2 2)])]
    [bools (dataframe [b (list '(#t #f) '(#f) '() polars-null (list polars-null))])]
    [tags (dataframe [t (list '("b" "a" "b") (list "c" polars-null) polars-null '()
                              (list polars-null))]
                     [sep (list "-" polars-null "+" "/" "/")])]
    [floats (dataframe [v (list (list +nan.0 1.0 polars-null) '(+inf.0 -inf.0) '(-0.0 0.5)
                                '(+nan.0) '())])]
    [small (dataframe [a (list '(127 127) '(-128 -1) polars-null) #:dtype '(list i8)]
                      [u (list '(4294967295 2) '(1) polars-null) #:dtype '(list u32)]
                      [f (list '(0.1 1.5) '() polars-null) #:dtype '(list f32)])]
    [dates (dataframe [v (list (list (date 2024 3 1) (date 2023 1 2) polars-null) '()
                               polars-null)])]
    [enums (dataframe [v (list '("a" "c") (list "b" polars-null) polars-null)
                         #:dtype '(list (enum c a b))])]
    [cats (dataframe [v '(("tern" "heron") ("auk" "tern")) #:dtype '(list categorical)])]
    [deep (dataframe [v (list (list '(1) '(2 3) polars-null) polars-null '(()) '())]
                     [s (list (list (hash "a" 2) (hash "a" 1) (hash "a" 2)) polars-null
                              (list (hash "a" 3)) '())])]
    [filled (dataframe [v '(((1) (2)) ((2)))]
                       [s (list (list (hash "a" 1) (hash "a" 2)) (list (hash "a" 2)))])]
    [nulls (dataframe [v (list (list polars-null polars-null) '() polars-null)
                         #:dtype '(list null)])]
    [arrays (dataframe [v (list '(1 2) polars-null) #:dtype '(array i64 2)])]
    [flat (dataframe [v '(1 2)])]
    [no-rows (dataframe [v '() #:dtype '(list i64)] [n '() #:dtype 'i64])]
    [one-row (dataframe [v '((1 2 3))]
                        [t '(("a" "b"))]
                        [n (list polars-null) #:dtype 'i64])]
    [stacked (vstack (dataframe [v '((1 2 3) (4 5 6))] [n '(1 2)])
                     (dataframe [v '((7 8 9))] [n (list polars-null) #:dtype 'i64]))]
    [all-null-first (vstack (dataframe [v (list polars-null polars-null) #:dtype '(list i64)]
                                       [n '(1 2)])
                            (dataframe [v '((1 2 3) (4 5 6))] [n '(1 2)]))]
    [singles (dataframe [v (list '(1) (list polars-null) polars-null)])]
    [empty-first (dataframe [v '(() (1))])]
    [short (dataframe [v '((1 2) (1 2 3 5))])]
    [no-lists (dataframe [v (list polars-null polars-null) #:dtype '(list u32)])]
    [keyed (dataframe [g '("a" "b" "a")] [v (list '(2 1) '(3) (list polars-null 4))])]))

(define (case-name name frame [suffix ""])
  (string->symbol (format "~a-~a~a" name frame suffix)))

(define reduction-cases
  (append-map
   (match-lambda
     [(list name frames ...)
      (define verb (string->symbol (format "list-~a" name)))
      (for/list ([frame (in-list frames)])
        (list (case-name name frame) `(select ,frame (,verb "v"))))])
   '([len main floats dates nulls no-rows deep]
     [sum main floats nulls no-rows]
     [mean main floats dates nulls no-rows deep]
     [min main floats dates nulls no-rows]
     [max main floats dates nulls no-rows]
     [n-unique main floats dates nulls no-rows deep]
     [median main floats dates nulls no-rows deep]
     [arg-min main floats dates nulls no-rows deep]
     [arg-max main floats dates nulls no-rows deep]
     [std main floats dates]
     [var main floats])))

(define selection-cases
  '([sum-bool (select bools (list-sum "b"))]
    [sum-int8 (select small (list-sum "a"))]
    [sum-uint32-wraps (select small (list-sum "u"))]
    [sum-strings-raises (select tags (list-sum "t"))
                        "`sum` operation not supported for dtype `str`"]
    [sum-lists-raises (select deep (list-sum "v"))
                      "`sum` operation not supported for dtype `list[i64]`"]
    [mean-float32 (select small (list-mean "f"))]
    [mean-strings (select tags (list-mean "t"))]
    [min-enum (select enums (list-min "v"))]
    [min-strings (select tags (list-min "t"))]
    [min-lists-raises (select deep (list-min "v"))
                      "`min` operation not supported for dtype `list[i64]`"]
    [max-lists-raises (select deep (list-max "v"))
                      "`max` operation not supported for dtype `list[i64]`"]
    [get-0-raises (select main (list-get "v" 0)) "get index is out of bounds"]
    [get-0-oob (select main (list-get "v" 0 #:null-on-oob #t))]
    [get-minus-1-oob (select main (list-get "v" -1 #:null-on-oob #t))]
    [get-far-oob (select main (list-get "v" 9 #:null-on-oob #t))]
    [get-column (select main (list-get "v" "i" #:null-on-oob #t))]
    [get-column-raises (select main (list-get "v" "i")) "get index is out of bounds"]
    [get-null-index (select main (list-get "v" (- (col "n") 2) #:null-on-oob #t))]
    [get-deep (select deep (list-get "v" 1 #:null-on-oob #t))]
    [get-only-null-lists (select nulls (list-get "v" 0 #:null-on-oob #t))]
    [get-index-length-raises
     (select main (list-get "v" (head (col "i") 2) #:null-on-oob #t))
     "`list.get` expression got an index array of length 2 while the list has 4 elements"]
    [first (select main (list-first "v"))]
    [last (select main (list-last "v"))]
    [first-empty (select no-rows (list-first "v"))]
    [head-default (select main (list-head "v"))]
    [head-0 (select main (list-head "v" 0))]
    [head-2 (select main (list-head "v" 2))]
    [head-100 (select main (list-head "v" 100))]
    [head-column (select main (list-head "v" "n"))]
    [head-expression (select main (list-head "v" (+ (col "i") 1)))]
    [head-deep (select deep (list-head "v" 1))]
    [tail-default (select main (list-tail "v"))]
    [tail-0 (select main (list-tail "v" 0))]
    [tail-2 (select main (list-tail "v" 2))]
    [tail-100 (select main (list-tail "v" 100))]
    [tail-column (select main (list-tail "v" "n"))]
    [tail-expression (select main (list-tail "v" (+ (col "i") 1)))]
    [slice-1 (select main (list-slice "v" 1))]
    [slice-minus-3 (select main (list-slice "v" -3))]
    [slice-minus-2-1 (select main (list-slice "v" -2 1))]
    [slice-before-start (select main (list-slice "v" -9 7))]
    [slice-past-end (select main (list-slice "v" 9 1))]
    [slice-int64-min (select main (list-slice "v" (- (expt 2 63))))]
    [slice-columns (select main (list-slice "v" "i" "n"))]
    [slice-column-literal (select main (list-slice "v" "i" 1))]
    [slice-literal-column (select main (list-slice "v" 1 "n"))]
    [contains-3 (select main (list-contains "v" 3))]
    [contains-3.0 (select main (list-contains "v" 3.0))]
    [contains-3.5 (select main (list-contains "v" 3.5))]
    [contains-2^40 (select main (list-contains "v" (expt 2 40)))]
    [contains-null (select main (list-contains "v" polars-null))]
    [contains-null-unequal (select main (list-contains "v" polars-null #:nulls-equal #f))]
    [contains-3-unequal (select main (list-contains "v" 3 #:nulls-equal #f))]
    [contains-column (select main (list-contains "v" (col "k")))]
    [contains-string (select tags (list-contains "t" "b"))]
    [contains-nan (select floats (list-contains "v" +nan.0))]
    [contains-float32 (select small (list-contains "f" 0.1))]
    [contains-int8 (select small (list-contains "a" 127))]
    [contains-categorical (select cats (list-contains "v" "tern"))]
    [contains-enum (select enums (list-contains "v" "a"))]
    [contains-enum-outside-raises (select enums (list-contains "v" "z"))
                                  "1 of 1 value is not in the enum: z"]
    [contains-string-on-integers-raises
     (select main (list-contains "v" "k"))
     "'list.contains' cannot check for List(Int64) values in String data"]
    [contains-boolean-on-integers-raises
     (select main (list-contains "v" #t))
     "'list.contains' cannot check for List(Int64) values in Boolean data"]
    [contains-list (select filled (list-contains "v" (cast (concat-list 1) '(list i64))))]
    [contains-struct
     (select filled (list-contains "s" (cast (as-struct (alias (lit 1) "a")) '(struct [a i64]))))]
    [any (select bools (list-any "b"))]
    [any-keep-nulls (select bools (list-any "b" #:ignore-nulls #f))]
    [any-main (select main (list-any "v"))]
    [any-nulls (select nulls (list-any "v"))]
    [any-strings-raises (select tags (list-any "t"))
                        "casting from Utf8View to Boolean not supported"]
    [all (select bools (list-all "b"))]
    [all-keep-nulls (select bools (list-all "b" #:ignore-nulls #f))]
    [all-main (select main (list-all "v"))]
    [all-nulls (select nulls (list-all "v"))]
    [all-strings-raises (select tags (list-all "t"))
                        "casting from Utf8View to Boolean not supported"]
    [sort-main (select main (list-sort "v"))]
    [sort-descending (select main (list-sort "v" #:descending #t))]
    [sort-nulls-last (select main (list-sort "v" #:nulls-last #t))]
    [sort-descending-nulls-last (select main (list-sort "v" #:descending #t #:nulls-last #t))]
    [sort-strings (select tags (list-sort "t"))]
    [sort-floats (select floats (list-sort "v"))]
    [sort-enums (select enums (list-sort "v"))]
    [sort-categoricals (select cats (list-sort "v"))]
    [sort-lists (select deep (list-sort "v"))]
    [sort-structs (select deep (list-sort "s"))]
    [reverse-main (select main (list-reverse "v"))]
    [reverse-tags (select tags (list-reverse "t"))]
    [reverse-deep (select deep (list-reverse "v"))]
    [reverse-nulls (select nulls (list-reverse "v"))]
    [unique-stable-main (select main (list-unique "v" #:maintain-order #t))]
    [unique-stable-tags (select tags (list-unique "t" #:maintain-order #t))]
    [unique-stable-deep (select deep (list-unique "v" #:maintain-order #t))]
    [unique-stable-nulls (select nulls (list-unique "v" #:maintain-order #t))]
    [unique-sorted (select main (~> "v" list-unique list-sort))]
    [drop-nulls-main (select main (list-drop-nulls "v"))]
    [drop-nulls-tags (select tags (list-drop-nulls "t"))]
    [drop-nulls-deep (select deep (list-drop-nulls "v"))]
    [drop-nulls-nulls (select nulls (list-drop-nulls "v"))]
    [join-default (select tags (list-join "t" "-"))]
    [join-keep-nulls (select tags (list-join "t" "-" #:ignore-nulls #f))]
    [join-column (select tags (list-join "t" (col "sep")))]
    [join-null (select tags (list-join "t" (cast (lit polars-null) 'str)))]
    [join-empty (select tags (list-join "t" ""))]
    [join-integers-raises (select main (list-join "v" "-"))
                          "attempted list join with non-string dtype: list[i64]"]
    [join-enum-raises (select enums (list-join "v" "-"))
                      "attempted list join with non-string dtype: list[enum]"]
    [eval-double (select main (list-eval "v" (* (element) 2)))]
    [eval-rank (select main (list-eval "v" (rank (element))))]
    [eval-filter (select main (list-eval "v" (filter (element) (> (element) 1))))]
    [eval-cum-sum (select main (list-eval "v" (cum-sum (element))))]
    [eval-sum (select main (list-eval "v" (sum (element))))]
    [eval-cast (select main (list-eval "v" (cast (element) 'str)))]
    [eval-literal (select main (list-eval "v" (lit 5)))]
    [eval-implode (select main (list-eval "v" (implode (element))))]
    [eval-alias (select main (list-eval "v" (alias (element) "x")))]
    [eval-when (select main (list-eval "v" (~> (when (> (element) 1))
                                               (then "big")
                                               (otherwise "small"))))]
    [eval-as-struct
     (select main (list-eval "v" (as-struct (alias (element) "a") (alias (* (element) 2) "b"))))]
    [eval-uppercase (select tags (list-eval "t" (str-to-uppercase (element))))]
    [eval-year (select dates (list-eval "v" (dt-year (element))))]
    [eval-sort-by (select main (list-eval "v" (sort-by (element) #:by (* (element) -1))))]
    [eval-is-in (select main (list-eval "v" (is-in (element) '(1 2))))]
    [eval-nested (select deep (list-eval "v" (list-eval (element) (* (element) 2))))]
    [eval-no-rows (select no-rows (list-eval "v" (* (element) 2)))]
    [eval-column-raises (select main (list-eval "v" (col "k")))
                        "named columns are not allowed in `eval` functions"]
    [eval-all-raises (select main (list-eval "v" (all)))
                     "named columns are not allowed in `eval` functions"]
    [eval-regexp-raises (select main (list-eval "v" (col #rx"^k$")))
                        "named columns are not allowed in `eval` functions"]
    [eval-nested-column-raises (select main (list-eval "v" (+ (element) (sum "k"))))
                               "named columns are not allowed in `eval` functions"]
    [eval-nested-flat-raises (select main (list-eval "v" (list-eval (element) (element))))
                             "list.eval operation not supported for dtype `i64`"]
    [std-ddof-0 (select main (list-std "v" #:ddof 0))]
    [var-ddof-0 (select main (list-var "v" #:ddof 0))]
    [std-ddof-4 (select main (list-std "v" #:ddof 4))]
    [std-ddof-0-one-null (select singles (list-std "v" #:ddof 0))]
    [agg-std-ddof-0-one-null (select singles (list-agg "v" (std (element) #:ddof 0)))]
    [std-int8 (select small (list-std "a"))]
    [std-float32 (select small (list-std "f"))]
    [var-dates-raises (select dates (list-var "v")) "variance of type date is not supported"]
    [arg-min-enum (select enums (list-arg-min "v"))]
    [arg-max-enum (select enums (list-arg-max "v"))]
    [arg-min-strings (select tags (list-arg-min "t"))]
    [arg-max-strings (select tags (list-arg-max "t"))]
    [arg-min-categorical (select cats (list-arg-min "v"))]
    [shift-default (select main (list-shift "v"))]
    [shift-minus-1 (select main (list-shift "v" -1))]
    [shift-0 (select main (list-shift "v" 0))]
    [shift-100 (select main (list-shift "v" 100))]
    [shift-column (select main (list-shift "v" "n"))]
    [shift-negative-column (select main (list-shift "v" "i"))]
    [shift-null (select main (list-shift "v" (cast (lit polars-null) 'i64)))]
    [shift-length-raises (select main (list-shift "v" (head (col "i") 2)))
                         "arguments for `list.shift` have different lengths (4 != 2)"]
    [shift-strings (select tags (list-shift "t"))]
    [diff-default (select main (list-diff "v"))]
    [diff-drop (select main (list-diff "v" #:null-behavior 'drop))]
    [diff-2 (select main (list-diff "v" #:n 2))]
    [diff-minus-1 (select main (list-diff "v" #:n -1))]
    [diff-0 (select main (list-diff "v" #:n 0))]
    [diff-dates (select dates (list-diff "v"))]
    [diff-uint32 (select small (list-diff "u"))]
    [diff-strings-raises (select tags (list-diff "t"))
                         "sub operation not supported for dtypes `str` and `str`"]
    [diff-enum-raises (select enums (list-diff "v"))
                      "`subtract` operation not supported for dtype `enum`"]
    [item-raises (select main (list-item "v"))
                 "aggregation 'item' expected a single value, got 4 values"]
    [item-allow-empty-raises (select main (list-item "v" #:allow-empty #t))
                             "expected no or a single value, got 4 values"]
    [item-singletons (select singles (list-item "v"))]
    [item-empty-raises (select empty-first (list-item "v")) "expected a single value, got none"]
    [item-empty-allowed (select empty-first (list-item "v" #:allow-empty #t))]
    [filter-greater (select main (list-filter "v" (> (element) 1)))]
    [filter-not-null (select main (list-filter "v" (is-not-null (element))))]
    [filter-true (select main (list-filter "v" (lit #t)))]
    [filter-false (select main (list-filter "v" (lit #f)))]
    [filter-equals-max (select main (list-filter "v" (= (element) (max (element)))))]
    [filter-integer-raises (select main (list-filter "v" (element)))
                           "invalid series dtype: expected `Boolean`, got `i64`"]
    [filter-column-raises (select main (list-filter "v" (col "k")))
                          "named columns are not allowed in `eval` functions"]
    [agg-min-element (select main (list-agg "v" (min (element))))]
    [agg-sum-element (select main (list-agg "v" (sum (element))))]
    [agg-min-plus-max (select main (list-agg "v" (+ (min (element)) (max (element)))))]
    [agg-element (select main (list-agg "v" (element)))]
    [agg-when (select main (list-agg "v" (~> (when (> (sum (element)) 5))
                                             (then "big")
                                             (otherwise "small"))))]
    [over-len (select keyed (over (list-len "v") "g"))]
    [over-sum (select keyed (over (list-sum "v") "g"))]
    [over-sort (select keyed (over (list-sort "v") "g"))]
    [over-eval (select keyed (over (list-eval "v" (* (element) 2)) "g"))]
    [over-median (select keyed (over (list-median "v") "g"))]
    [over-shift (select keyed (over (list-shift "v") "g"))]
    [over-agg (select keyed (over (list-agg "v" (sum (element))) "g"))]))

(define list-functions
  '([len (list-len "v") not-list]
    [sum (list-sum "v") flat-sum]
    [mean (list-mean "v") flat-sum]
    [min (list-min "v") not-list]
    [max (list-max "v") not-list]
    [n-unique (list-n-unique "v") no-agg]
    [get (list-get "v" 0) not-list]
    [first (list-first "v") not-list]
    [last (list-last "v") not-list]
    [head (list-head "v") not-list]
    [tail (list-tail "v") not-list]
    [slice (list-slice "v" 1) not-list]
    [contains (list-contains "v" 1) not-list]
    [any (list-any "v") no-agg]
    [all (list-all "v") no-agg]
    [sort (list-sort "v") not-list]
    [reverse (list-reverse "v") no-eval]
    [unique (list-unique "v") no-eval]
    [drop-nulls (list-drop-nulls "v") no-eval]
    [join (list-join "v" "-") no-join]
    [eval (list-eval "v" (element)) no-eval]
    [median (list-median "v") flat-sum]
    [std (list-std "v") not-list]
    [var (list-var "v") not-list]
    [arg-min (list-arg-min "v") not-list]
    [arg-max (list-arg-max "v") not-list]
    [shift (list-shift "v") not-list]
    [diff (list-diff "v") no-diff]
    [item (list-item "v") no-agg]
    [agg (list-agg "v" (min (element))) no-agg]
    [filter (list-filter "v" (> (element) 1)) no-eval]))

(define (wrong-dtype-text reason frame)
  (match* (reason frame)
    [('not-list 'flat) "expected List data type for list operation, got: Int64"]
    [('not-list 'arrays) "expected List data type for list operation, got: Array(Int64, 2)"]
    [('flat-sum 'flat) "expected List or Array type, got dtype: i64"]
    [('flat-sum 'arrays) "invalid series dtype: expected `List`, got `array[i64, 2]`"]
    [('no-agg _) "list.agg operation not supported for dtype `"]
    [('no-eval _) "list.eval operation not supported for dtype `"]
    [('no-diff _) "list.diff operation not supported for dtype `"]
    [('no-join _) "attempted list to_struct on non-list dtype: "]))

(define wrong-dtype-cases
  (for*/list ([frame (in-list '(flat arrays))]
              [row (in-list list-functions)])
    (match-define (list name form reason) row)
    (list (case-name name frame "-raises")
          `(select ,frame ,form)
          (wrong-dtype-text reason frame))))

(define context-cases
  '([agg-len (sort (agg (group-by keyed "g") (list-len "v")) "g")]
    [agg-sum (sort (agg (group-by keyed "g") (list-sum "v")) "g")]
    [agg-sort (sort (agg (group-by keyed "g") (list-sort "v")) "g")]
    [agg-eval (sort (agg (group-by keyed "g") (list-eval "v" (* (element) 2))) "g")]
    [agg-median (sort (agg (group-by keyed "g") (list-median "v")) "g")]
    [agg-shift (sort (agg (group-by keyed "g") (list-shift "v")) "g")]
    [agg-agg (sort (agg (group-by keyed "g") (list-agg "v" (sum (element)))) "g")]
    [agg-filter (sort (agg (group-by keyed "g") (list-filter "v" (> (element) 1))) "g")]
    [agg-diff (sort (agg (group-by keyed "g") (list-diff "v")) "g")]
    [filter-len (filter main (> (list-len "v") 1))]
    [filter-sum (filter main (> (list-sum "v") 1))]
    [filter-sort (filter main (= (list-first (list-sort "v")) 2))]
    [filter-eval (filter main (list-any (list-eval "v" (> (element) 2))))]
    [key-len (sort (agg (group-by keyed (alias (list-len "v") "n")) (count "g")) "n")]
    [key-sum (sort (agg (group-by keyed (alias (list-sum "v") "n")) (count "g")) "n")]
    [key-sort (sort (agg (group-by keyed (alias (list-sort "v") "n")) (count "g")) '("g" "n"))]
    [key-eval (sort (agg (group-by keyed (alias (list-eval "v" (* (element) 2)) "n")) (count "g"))
                    '("g" "n"))]))

(define cases
  (append reduction-cases selection-cases wrong-dtype-cases context-cases))

(define run (make-runner fixtures #:require '((only gregor date))))
