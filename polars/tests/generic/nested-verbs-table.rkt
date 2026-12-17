#lang racket/base

(require racket/runtime-path
         (only-in racket/file file->value)
         (only-in racket/match match)
         (only-in polars column-names dataframe dataframe? dtype ref series->list series-name)
         (only-in polars/tests/generic/nested-fixtures record-value))

(provide cases columns-of fixtures recorded recorded-columns run)

(define-runtime-path expected-file "../../scribblings/data/nested-verbs-expected.rktd")

(define recorded
  (make-immutable-hasheq (file->value expected-file)))

(define fixtures
  '([rows (dataframe [g '("a" "b" "c" "d")] [v (list '(1 2) '() polars-null '(3))])]
    [pair (dataframe [a (list '(1 2) '() polars-null '(3))]
                     [k '(1 2 3 4)]
                     [b (list '("x" "y") '() polars-null '("z"))])]
    [arrays (dataframe [k '(1 2)] [x (list '(1 2) polars-null) #:dtype '(array i64 2)])]
    [array-list (dataframe [x '((1 2) (3 4)) #:dtype '(array i64 2)] [l '((5 6) (7 8))])]
    [deep (dataframe [ll (list '((1) (2 3)) polars-null '(()))]
                     [ls (list (list (hash "a" 1) (hash "a" 2)) polars-null (list (hash "a" 3)))])]
    [no-rows (dataframe [g '() #:dtype 'str] [v '() #:dtype '(list i64)] [i '() #:dtype 'i64])]
    [uneven (dataframe [a '((1 2))] [b '((1))])]
    [groups (dataframe [g '("a" "b" "a")] [v '((1 2) (3) (4))])]
    [paired (dataframe [a (list polars-null '(1) '())] [b (list '() '(1) polars-null)])]
    [widthless (dataframe [g '(1 2 3)] [v (list '() polars-null '()) #:dtype '(array i64 0)])]
    [people (dataframe [name '("Ann" "Bob")]
                       [home (list (hash "city" "Oslo" "zip" 1) polars-null)]
                       [age '(30 40)])]
    [structs (dataframe [s (list (hash "a" 1 "t" (hash "b" 2)))] [u (list (hash "c" 3))] [k '(4)])]
    [selfish (dataframe [s (list (hash "b" 2 "s" 1))])]
    [fieldless (dataframe [k '(1 2)] [s (list (hash) (hash))])]
    [clash (dataframe [a '(1)] [s (list (hash "a" 2))])]
    [keyed (dataframe [k '("a" "b" "a")] [v '(3 1 2)])]
    [points (dataframe [x '(1 2)] [y (list 3 polars-null)] [z '("p" "q")])]
    [missing (dataframe [x (list polars-null 1)] [y (list polars-null 2)])]
    [lists (dataframe [a '((1 2) (3))] [b (list '(4) polars-null)])]
    [mixed (dataframe [i '(1 2)] [f '(0.5 1.5)] [s '("a" "b")] [t '(#t #f)])]
    [shapes (dataframe [r '((1 2) (3 4)) #:dtype '(array i64 2)]
                       [q (list '(5 6) polars-null) #:dtype '(array i64 2)]
                       [ll '(((1)) ((2)))]
                       [l '((1) (2))]
                       [i '(1 2)])]))

;; explode-pairs-wrong-rows and explode-keeps-wrong-row, and their -tf twins, hold the wrong rows of
;; #428, recorded from Python, so its fix turns them red.
(define cases
  '([explode-frame-tt (explode rows "v" #:empty-as-null #t #:keep-nulls #t)]
    [explode-frame-tf (explode rows "v" #:empty-as-null #t #:keep-nulls #f)]
    [explode-frame-ft (explode rows "v" #:empty-as-null #f #:keep-nulls #t)]
    [explode-frame-ff (explode rows "v" #:empty-as-null #f #:keep-nulls #f)]
    [explode-expr-tt (select rows (explode "v" #:empty-as-null #t #:keep-nulls #t))]
    [explode-expr-tf (select rows (explode "v" #:empty-as-null #t #:keep-nulls #f))]
    [explode-expr-ft (select rows (explode (col "v") #:empty-as-null #f #:keep-nulls #t))]
    [explode-expr-ff (select rows (explode (col "v") #:empty-as-null #f #:keep-nulls #f))]
    [explode-series-tt (explode (ref rows "v") #:empty-as-null #t #:keep-nulls #t)]
    [explode-series-tf (explode (ref rows "v") #:empty-as-null #t #:keep-nulls #f)]
    [explode-series-ft (explode (ref rows "v") #:empty-as-null #f #:keep-nulls #t)]
    [explode-series-ff (explode (ref rows "v") #:empty-as-null #f #:keep-nulls #f)]
    [explode-default (explode rows "v")]
    [explode-several (explode pair "a" "b")]
    [explode-several-reversed (explode pair "b" "a")]
    [explode-duplicates (explode pair "a" "b" "a")]
    [explode-list (explode pair '("a" "b"))]
    [explode-regexp (explode pair "^[ab]$")]
    [explode-star (explode (select pair "a" "b") "*")]
    [explode-all (explode (select pair "a" "b") (all))]
    [explode-exclude (explode pair (exclude (all) "k"))]
    [explode-dtype (explode (select pair "a" "k") (col '(list i64)))]
    [explode-index (explode pair 0 2) explode-several]
    [explode-array (explode arrays "x")]
    [explode-array-beside-list (explode array-list "x" "l")]
    [explode-list-list (select (explode deep "ll") "ll")]
    [explode-list-struct (select (explode deep "ls") "ls")]
    [explode-no-rows (explode no-rows "v")]
    [explode-flat (explode rows "g") "str"]
    [explode-flat-no-rows (explode no-rows "i")]
    [explode-flat-expr (select rows (explode "g"))]
    [explode-flat-series (explode (ref rows "g"))]
    [explode-in-agg (sort (agg (group-by groups "g") (explode "v")) "g")]
    [explode-uneven (explode uneven "a" "b") "element count"]
    [explode-missing (explode rows "zz") "\"zz\""]
    [explode-none (explode rows '()) "no columns"]
    [explode-no-match (explode rows "^z.*$") "no columns"]
    [explode-not-selector (explode rows (alias (col "v") "q")) "col(\"v\").alias(\"q\")"]
    [explode-pairs-wrong-rows (explode paired "a" "b" #:empty-as-null #f)]
    [explode-pairs-wrong-rows-tf (explode paired "a" "b" #:keep-nulls #f)]
    [explode-keeps-wrong-row (explode widthless "v" #:empty-as-null #f)]
    [explode-keeps-wrong-row-tf (explode widthless "v" #:keep-nulls #f)]
    [unnest-null-row (unnest people "home")]
    [unnest-every (unnest structs)]
    [unnest-every-of-none (unnest keyed)]
    [unnest-no-columns (unnest structs '())]
    [unnest-no-match (unnest structs "^z.*$")]
    [unnest-several (unnest structs "u" "s")]
    [unnest-dtype (unnest structs (col '(struct [c i64])))]
    [unnest-index (unnest structs 1) unnest-dtype]
    [unnest-separator (unnest people "home" #:separator "_")]
    [unnest-empty-separator (unnest people #:separator "")]
    [unnest-one-level (unnest structs "s")]
    [unnest-own-name (unnest selfish "s")]
    [unnest-fieldless (unnest fieldless "s")]
    [unnest-fieldless-alone (unnest (select fieldless "s") "s")]
    [unnest-clash (unnest clash "s") "'a'"]
    [unnest-clash-separator (unnest clash "s" #:separator ".")]
    [unnest-flat (unnest structs "k") "'k'"]
    [unnest-missing (unnest structs "zz") "\"zz\""]
    [implode-select (select keyed (implode "v"))]
    [implode-unordered (select keyed (~> (implode "v" #:maintain-order #f) explode sort))]
    [implode-broadcasts (select keyed "k" (implode "v"))]
    [implode-no-rows (select (head keyed 0) (implode "v"))]
    [implode-list (select lists (implode "a"))]
    [implode-agg (sort (agg (group-by keyed "k") (implode "v")) "k")]
    [implode-agg-sorted (sort (agg (group-by keyed "k") (~> (col "v") sort implode)) "k")]
    [implode-over (select keyed "k" (over (implode "v") "k"))]
    [implode-series (implode (ref keyed "v"))]
    [implode-series-no-rows (implode (ref (head keyed 0) "v"))]
    [struct-two (select points (as-struct "x" "y"))]
    [struct-alias (select points (alias (as-struct "x" "y") "pt"))]
    [struct-named-fields (select points (as-struct (alias "x" "a") (alias (+ (col "y") 1) "b")))]
    [struct-all (select points (as-struct (all)))]
    [struct-regexp (select points (as-struct "^[xy]$"))]
    [struct-dtype (select points (as-struct (col 'i64)))]
    [struct-list (select points (as-struct '("x" "y")))]
    [struct-literal (select points (as-struct "x" 9))]
    [struct-boolean (select points (as-struct "x" #t))]
    [struct-float (select points (as-struct "x" 1.5))]
    [struct-null (select points (as-struct "x" polars-null))]
    [struct-literals-only (select points (as-struct 9))]
    [struct-aggregate (select points (as-struct "x" (sum "y")))]
    [struct-all-null (select missing (as-struct "x" "y"))]
    [struct-cast (select points (cast (as-struct "x" "y") '(struct [x f64] [y i64])))]
    [struct-agg (sort (agg (group-by keyed "k") (alias (as-struct "v" "k") "s")) "k")]
    [struct-group-key (~> points
                          (group-by (alias (as-struct "x" "z") "s"))
                          (agg (sum "y"))
                          (sort "y"))]
    [struct-nested (select points (as-struct "x" (alias (as-struct "y") "t")))]
    [struct-duplicate (select points (as-struct "x" (alias "y" "x"))) "'x'"]
    [struct-heights (select keyed (as-struct "v" (head (col "k") 2))) "field length = 2"]
    [struct-later-list (select points (as-struct "x" '("y" "z"))) struct-all]
    [concat-lists (select lists (concat-list "a" "b"))]
    [concat-list-scalar (select lists (concat-list "a" 9))]
    [concat-list-null-scalar (select lists (concat-list "a" polars-null))]
    [concat-scalars (select points (concat-list "x" "y" 0))]
    [concat-scalars-alias (with-columns points (alias (concat-list "x" "y" 0) "xs"))]
    [concat-one-scalar (select points (concat-list "x"))]
    [concat-list-argument (select points (concat-list '("x" "y")))]
    [concat-all (select lists (concat-list (all)))]
    [concat-int-float (select mixed (concat-list "i" "f"))]
    [concat-int-string (select mixed (concat-list "i" "s"))]
    [concat-int-boolean (select mixed (concat-list "i" "t"))]
    [concat-one-list (select lists (concat-list "a"))]
    [concat-one-array (select shapes (concat-list "r"))]
    [concat-arrays (select shapes (concat-list "r" "q"))]
    [concat-array-int (select shapes (concat-list "r" "i")) "array[i64, 2]"]
    [concat-array-list (select shapes (concat-list "r" "l")) "array[i64, 2]"]
    [concat-depths (select shapes (concat-list "ll" "l")) "list[i64]"]
    [concat-agg (sort (agg (group-by groups "g") (alias (concat-list "v" 0) "l")) "g")]
    [concat-agg-aggregates (~> keyed
                               (group-by "k")
                               (agg (alias (concat-list (min "v") (max "v")) "l"))
                               (sort "k"))]))

(define (columns-of x)
  (define (column name s)
    (list name (dtype s) (series->list s)))
  (if (dataframe? x)
      (for/list ([name (in-list (column-names x))]) (column name (ref x name)))
      (list (column (series-name x) x))))

(define (recorded-columns name)
  (match (hash-ref recorded name)
    [(list (list names dtypes cells) ...)
     (for/list ([name (in-list names)] [d (in-list dtypes)] [vs (in-list cells)])
       (list name d (for/list ([v (in-list vs)]) (record-value v d))))]
    [_ #f]))

(define-namespace-anchor anchor)

(define table-namespace
  (parameterize ([current-namespace (namespace-anchor->empty-namespace anchor)])
    (namespace-require 'racket/base)
    (namespace-require 'polars)
    (for ([fixture (in-list fixtures)])
      (eval `(define ,@fixture)))
    (current-namespace)))

(define (run form)
  (eval form table-namespace))
