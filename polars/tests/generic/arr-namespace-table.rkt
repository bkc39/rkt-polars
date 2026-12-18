#lang racket/base

(require racket/runtime-path
         (only-in racket/list append-map)
         (only-in racket/match match-define match-lambda)
         (only-in polars/tests/generic/frame-table make-runner read-record))

(provide arr-functions cases fixtures recorded run wrong-dtype-text)

(define-runtime-path expected-file "../../scribblings/data/arr-namespace-expected.rktd")

(define recorded (read-record expected-file))

(define fixtures
  '([N polars-null]
    [main (dataframe [v (list (vector 3 1 N) (vector 2 2 5) N (vector N N N))
                        #:dtype '(array i64 3)]
                     [i '(0 -1 0 5)]
                     [n (list 2 1 1 N)]
                     [k (list 3 2 1 N)])]
    [bools (dataframe [b (list (vector #t #f) (vector #f #f) N (vector N #t) (vector N N))
                         #:dtype '(array bool 2)])]
    [tags (dataframe [t (list (vector "b" "a") (vector "c" N) N (vector N N))
                        #:dtype '(array str 2)]
                     [sep (list "-" N "+" "/")])]
    [floats (dataframe [v (list (vector +nan.0 1.0) (vector +inf.0 -inf.0) (vector -0.0 0.5)
                                (vector +nan.0 +nan.0) N)
                          #:dtype '(array f64 2)])]
    [small (dataframe [a (list (vector 127 127) (vector -128 -1) N) #:dtype '(array i8 2)]
                      [u (list (vector 4294967295 2) (vector 1 1) N) #:dtype '(array u32 2)]
                      [f (list (vector 0.1 1.5) (vector 2.5 0.5) N) #:dtype '(array f32 2)])]
    [dates (dataframe [v (list (vector (date 2024 3 1) (date 2023 1 2))
                               (vector N (date 2020 1 1))
                               N)
                         #:dtype '(array date 2)])]
    [cats (dataframe [v (list (vector "tern" "heron") (vector "auk" "tern"))
                        #:dtype '(array categorical 2)])]
    [enums (dataframe [v (list (vector "a" "c") (vector "b" N) N) #:dtype '(array (enum c a b) 2)])]
    [deep (dataframe [l (list (vector '(1) '(2 3)) (vector '() N) N) #:dtype '(array (list i64) 2)]
                     [a (list (vector (vector 1 2) (vector 3 4)) (vector N (vector 5 6)) N)
                        #:dtype '(array (array i64 2) 2)]
                     [s (list (vector (hash "a" 1) (hash "a" 2)) (vector N (hash "a" 3)) N)
                        #:dtype '(array (struct [a i64]) 2)])]
    [nulls (dataframe [v (list (vector N N) N) #:dtype '(array null 2)])]
    [width0 (dataframe [v (list (vector) (vector)) #:dtype '(array i64 0)])]
    [full (dataframe [v (list (vector 1 2 3) (vector 4 5 6)) #:dtype '(array i64 3)])]
    [lists (dataframe [v (list '(1 2) N)]
                      [l (list '(1 2 3) N)]
                      [d (list (list (date 2024 1 2) N (date 2023 1 1)) N)])]
    [short (dataframe [l '((1 2) (3 4 5))])]
    [empty-lists (dataframe [l '(() ()) #:dtype '(list i64)])]
    [flat (dataframe [v '(1 2)])]
    [one-row (dataframe [v (list (vector 1 2)) #:dtype '(array i64 2)])]
    [width0-nested (let ([chunk (dataframe [v (list (vector)) #:dtype '(array (array i64 2) 0)])])
                     (vstack chunk chunk))]
    [no-rows (dataframe [v '() #:dtype '(array i64 3)] [l '() #:dtype '(list i64)])]
    [all-null (dataframe [v (list N N) #:dtype '(array i64 2)])]
    [keyed (dataframe [g '("a" "b" "a")]
                      [v (list (vector 2 1) (vector 3 N) (vector N 4)) #:dtype '(array i64 2)])]
    [stacked (vstack (dataframe [v (list (vector 1 2 3) (vector 4 5 6)) #:dtype '(array i64 3)]
                                [n '(1 2)])
                     (dataframe [v (list (vector 7 8 9)) #:dtype '(array i64 3)]
                                [n (list N) #:dtype 'i64]))]
    [masked (join (dataframe [k '(1 2)])
                  (dataframe [k '(1)] [v (list (vector 1 2)) #:dtype '(array i64 2)])
                  #:on '("k") #:how 'left)]
    [dated (dataframe [v (list (vector (date 2024 1 2) (date 2023 1 1))) #:dtype '(array date 2)])]
    [enumed (dataframe [v (list (vector "a" "c")) #:dtype '(array (enum c a b) 2)])]
    [null-lists (dataframe [v (list (list N) N) #:dtype '(list null)])]))

(define (case-name name frame [suffix ""])
  (string->symbol (format "~a-~a~a" name frame suffix)))

(define reduction-cases
  (append
   (for*/list ([name (in-list '(len sum mean min max n-unique))]
               [frame (in-list '(main floats no-rows all-null))])
     (list (case-name name frame) `(select ,frame (,(string->symbol (format "arr-~a" name)) "v"))))
   (for/list ([name (in-list '(len mean n-unique))])
     (list (case-name name 'width0)
           `(select width0 (,(string->symbol (format "arr-~a" name)) "v"))))))

(define selection-cases
  '([sum-bool (select bools (arr-sum "b"))]
    [sum-int8 (select small (arr-sum "a"))]
    [sum-uint32-wraps (select small (arr-sum "u"))]
    [mean-float32 (select small (arr-mean "f"))]
    [mean-strings (select tags (arr-mean "t"))]
    [mean-dates-float (select dates (arr-mean "v"))]
    [n-unique-tags (select tags (arr-n-unique "t"))]
    [get-1 (select main (arr-get "v" 1))]
    [get-3-raises (select main (arr-get "v" 3))
                  "get index 3 is out of bounds for array of width 3"]
    [get-3-oob (select main (arr-get "v" 3 #:null-on-oob #t))]
    [get-column-oob (select main (arr-get "v" "i" #:null-on-oob #t))]
    [get-column-null-raises (select main (arr-get "v" "n")) "get index is out of bounds"]
    [get-minus-1 (select main (arr-get "v" -1))]
    [get-deep (select deep (arr-get "l" 1))]
    [first (select main (arr-first "v"))]
    [last (select main (arr-last "v"))]
    [first-width0 (select width0 (arr-first "v"))]
    [last-all-null (select all-null (arr-last "v"))]
    [head-default (select main (arr-head "v"))]
    [tail-default (select main (arr-tail "v"))]
    [head-0 (select main (arr-head "v" 0))]
    [head-2 (select main (arr-head "v" 2))]
    [head-9 (select main (arr-head "v" 9))]
    [head-column (select main (arr-head "v" "n"))]
    [tail-0 (select main (arr-tail "v" 0))]
    [tail-2 (select main (arr-tail "v" 2))]
    [tail-9 (select main (arr-tail "v" 9))]
    [tail-column (select main (arr-tail "v" "n"))]
    [slice-1 (select main (arr-slice "v" 1))]
    [slice-minus-2-1 (select main (arr-slice "v" -2 1))]
    [slice-minus-9-7 (select main (arr-slice "v" -9 7))]
    [slice-9-1 (select main (arr-slice "v" 9 1))]
    [slice-columns (select main (arr-slice "v" "i" "n"))]
    [as-array-head-2 (select full (arr-head "v" 2 #:as-array #t))]
    [as-array-head-9 (select full (arr-head "v" 9 #:as-array #t))]
    [as-array-head-0 (select full (arr-head "v" 0 #:as-array #t))]
    [as-array-tail-2 (select full (arr-tail "v" 2 #:as-array #t))]
    [as-array-slice-1 (select full (arr-slice "v" 1 #:as-array #t))]
    [as-array-slice-9-1 (select full (arr-slice "v" 9 1 #:as-array #t))]
    [as-array-width0 (select width0 (arr-head "v" 1 #:as-array #t))]
    [contains-2 (select main (arr-contains "v" 2))]
    [contains-column (select main (arr-contains "v" (col "k")))]
    [contains-null (select main (arr-contains "v" polars-null))]
    [contains-null-unequal (select main (arr-contains "v" polars-null #:nulls-equal #f))]
    [contains-string-raises (select main (arr-contains "v" "x"))
                            "'arr.contains' cannot check for Array(Int64, 3) values in String data"]
    [contains-nan (select floats (arr-contains "v" +nan.0))]
    [contains-categorical (select cats (arr-contains "v" "tern"))]
    [contains-enum (select enums (arr-contains "v" "a"))]
    [contains-enum-outside-raises (select enums (arr-contains "v" "z"))
                                  "1 of 1 value is not in the enum: z"]
    [any (select bools (arr-any "b"))]
    [any-keep-nulls (select bools (arr-any "b" #:ignore-nulls #f))]
    [all (select bools (arr-all "b"))]
    [all-keep-nulls (select bools (arr-all "b" #:ignore-nulls #f))]
    [any-strings-raises (select tags (arr-any "t"))
                        "casting from Utf8View to Boolean not supported"]
    [all-strings-raises (select tags (arr-all "t"))
                        "casting from Utf8View to Boolean not supported"]
    [sort-main (select main (arr-sort "v"))]
    [sort-descending (select main (arr-sort "v" #:descending #t))]
    [sort-nulls-last (select main (arr-sort "v" #:nulls-last #t))]
    [sort-descending-nulls-last (select main (arr-sort "v" #:descending #t #:nulls-last #t))]
    [sort-strings (select tags (arr-sort "t"))]
    [sort-dates (select dates (arr-sort "v"))]
    [sort-categoricals (select cats (arr-sort "v"))]
    [reverse-main (select main (arr-reverse "v"))]
    [reverse-tags (select tags (arr-reverse "t"))]
    [unique-main (select main (list-sort (arr-unique "v")))]
    [unique-stable (select main (arr-unique "v" #:maintain-order #t))]
    [unique-tags (select tags (arr-unique "t" #:maintain-order #t))]
    [join-default (select tags (arr-join "t" "-"))]
    [join-keep-nulls (select tags (arr-join "t" "-" #:ignore-nulls #f))]
    [join-column (select tags (arr-join "t" (col "sep")))]
    [join-integers-raises (select main (arr-join "v" "-"))
                          "`array.join` operation not supported for dtype `i64`"]
    [join-categorical-raises (select cats (arr-join "v" "-"))
                             "`array.join` operation not supported for dtype `cat`"]
    [eval-double (select main (arr-eval "v" (* (element) 2)))]
    [eval-rank (select main (arr-eval "v" (rank (element))))]
    [eval-cum-sum (select main (arr-eval "v" (cum-sum (element))))]
    [eval-cast (select main (arr-eval "v" (cast (element) 'str)))]
    [eval-filter (select main (arr-eval "v" (filter (element) (> (element) 1)) #:as-list #t))]
    [eval-sum (select main (arr-eval "v" (sum (element)) #:as-list #t))]
    [eval-implode (select main (arr-eval "v" (implode (element)) #:as-list #t))]
    [eval-sum-raises (select main (arr-eval "v" (sum (element))))
                     "`array.eval` is not allowed with non-length preserving expressions"]
    [eval-literal-raises (select main (arr-eval "v" (lit 5)))
                         "`array.eval` is not allowed with non-length preserving expressions"]
    [eval-column-raises (select main (arr-eval "v" (col "k")))
                        "named columns are not allowed in `eval` functions"]
    [to-list (select main (arr->list "v"))]
    [to-list-deep (select deep (arr->list "a"))]
    [to-array-3 (select lists (list->array "l" 3))]
    [to-array-0 (select empty-lists (list->array "l" 0))]
    [to-array-wrong-width-raises (select short (list->array "l" 2))
                                 "not all elements have the specified width 2"]
    [to-array-dates (select lists (list->array "d" 3))]
    [to-array-no-rows (select no-rows (list->array "l" 3))]
    [to-array-on-array-raises (select main (list->array "v" 3))
                              "expected List data type for list operation, got: Array(Int64, 3)"]
    [over-len (select keyed (over (arr-len "v") "g"))]
    [over-sum (select keyed (over (arr-sum "v") "g"))]
    [over-sort (select keyed (over (arr-sort "v") "g"))]
    [over-eval (select keyed (over (arr-eval "v" (* (element) 2)) "g"))]))

(define arr-functions
  '([len (arr-len "v")]
    [sum (arr-sum "v")]
    [mean (arr-mean "v")]
    [min (arr-min "v")]
    [max (arr-max "v")]
    [n-unique (arr-n-unique "v")]
    [get (arr-get "v" 0)]
    [first (arr-first "v")]
    [last (arr-last "v")]
    [head (arr-head "v")]
    [tail (arr-tail "v")]
    [slice (arr-slice "v" 1)]
    [contains (arr-contains "v" 1)]
    [any (arr-any "v")]
    [all (arr-all "v")]
    [sort (arr-sort "v")]
    [reverse (arr-reverse "v")]
    [unique (arr-unique "v")]
    [join (arr-join "v" "-")]
    [eval (arr-eval "v" (element))]
    [to-list (arr->list "v")]))

(define (wrong-dtype-text frame)
  (format "expected Array datatype for array operation, got: ~a"
          (if (eq? frame 'flat) "Int64" "List(Int64)")))

(define wrong-dtype-cases
  (for*/list ([frame (in-list '(flat lists))]
              [row (in-list arr-functions)])
    (match-define (list name form) row)
    (list (case-name name frame "-raises") `(select ,frame ,form) (wrong-dtype-text frame))))

;; Known Python faults: #436.
(define inherited-cases
  (append
   (map (match-lambda [(list name form) (list name form "polars panicked")])
        '([min-strings-panics (select tags (arr-min "t"))]
          [max-dates-panics (select dates (arr-max "v"))]
          [sum-width0-panics (select width0 (arr-sum "v"))]
          [min-width0-panics (select width0 (arr-min "v"))]
          [max-width0-panics (select width0 (arr-max "v"))]
          [head-as-array-null-row-panics (select main (arr-head "v" 1 #:as-array #t))]
          [head-as-array-all-null-panics (select all-null (arr-head "v" 1 #:as-array #t))]
          [contains-list-null-row-panics
           (select deep (arr-contains "l" (cast (concat-list 1) '(list i64))))]
          [get-int64-min-panics (select main (arr-get "v" (- (expt 2 63)) #:null-on-oob #t))]
          [reverse-width0-nested-stacked-panics (select width0-nested (arr-reverse "v"))]))
   '([get-index-series-one-row
      (select one-row (arr-get "v" (explode (concat-list (lit 0) (lit 1)))))])))

(define context-cases
  '([agg-len (sort (agg (group-by keyed "g") (arr-len "v")) "g")]
    [agg-sum (sort (agg (group-by keyed "g") (arr-sum "v")) "g")]
    [agg-sort (sort (agg (group-by keyed "g") (arr-sort "v")) "g")]
    [agg-eval (sort (agg (group-by keyed "g") (arr-eval "v" (* (element) 2))) "g")]
    [agg-contains (sort (agg (group-by keyed "g") (arr-contains "v" 4)) "g")]
    [filter-sum (filter main (> (arr-sum "v") 4))]
    [filter-contains (filter main (arr-contains "v" 1))]
    [filter-first (filter main (= (arr-first (arr-sort "v")) 2))]
    [key-sum (sort (agg (group-by keyed (alias (arr-sum "v") "n")) (count "g")) "n")]
    [key-sort (sort (agg (group-by keyed (alias (arr-sort "v") "n")) (count "g")) '("g" "n"))]))

(define cases
  (append reduction-cases selection-cases wrong-dtype-cases inherited-cases context-cases))

(define run (make-runner fixtures #:require '((only gregor date))))
