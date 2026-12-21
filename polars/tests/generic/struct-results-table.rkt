#lang racket/base

(require racket/runtime-path
         (only-in polars/tests/generic/frame-table make-runner read-record))

(provide cases fixtures recorded run)

(define-runtime-path expected-file "../../scribblings/data/struct-results-expected.rktd")

(define recorded (read-record expected-file))

(define fixtures
  '([N polars-null]
    [colors (dataframe [color '("red" "blue" "red" "green" "blue" "blue")])]
    [ints (dataframe [x (list 1 1 2 1 N 1 3 3)])]
    [lead-nulls (dataframe [x (list N N 1 N) #:dtype 'i64])]
    [nulls (dataframe [x (list N N) #:dtype 'i64])]
    [nothing (dataframe [x '() #:dtype 'i64])]
    [letters (dataframe [x '("a" "a" "b")])]
    [floats (dataframe [x (list +nan.0 +nan.0 0.0 -0.0)])]
    [neg-zero (dataframe [x (list -0.0 0.0)])]
    [bools (dataframe [x '(#t #f #t)])]
    [cats (dataframe [x '("a" "b" "a") #:dtype 'categorical])]
    [enums (dataframe [x '("a" "b" "a") #:dtype '(enum b a z)])]
    [lists (dataframe [x (list '(1 2) '(1 2) '(1 2) '() '() N) #:dtype '(list i64)])]
    [structs (dataframe [x (list (hash "a" 1) (hash "a" 1) (hash "a" 1) (hash "a" N)
                                 (hash "a" N) N)
                           #:dtype '(struct [a i64])])]
    [arrays (dataframe [x (list (vector 1 2) (vector 1 2) N) #:dtype '(array i64 2)])]
    [zero-fields (dataframe [x (list (hash) N (hash)) #:dtype '(struct)])]
    [keyed (dataframe [g '(1 1 1 2)] [x '(1 1 2 3)])]
    [groups (dataframe [g '(1 2 1 2)] [x '(5 5 5 6)])]
    [count-named (dataframe ["count" '(1 1 2)])]
    [value-named (dataframe [value '(1 1 2)])]
    [sliced (slice (dataframe [x '(1 1 2 2 2)]) 1 3)]
    [stacked (vstack (dataframe [x '(1 1)]) (dataframe [x '(1 2)]))]
    [votes (dataframe [url (list "http://vote.com/ballon_dor?candidate=messi&ref=python"
                                 "http://vote.com/ballon_dor?candidate=weghorst&ref=polars"
                                 "http://vote.com/ballon_dor?error=404&ref=rust" N)])]
    [words (dataframe [s (list "ab" "a" "" N)])]
    [pairs (dataframe [s (list "a1 b2" "x" N)])]
    [nul-words (dataframe [s (list "a\u0000b")])]
    [unicode-words (dataframe [s '("é1")])]
    [upper-words (dataframe [s '("AB")])]
    [no-words (dataframe [s '() #:dtype 'str])]
    [null-words (dataframe [s (list N N) #:dtype 'str])]
    [nums (dataframe [s '(1)])]
    [cat-words (dataframe [s '("a1") #:dtype 'categorical])]
    [stacked-words (vstack (dataframe [s '("a1")]) (dataframe [s (list "b2" N)]))]
    [keyed-words (dataframe [g '(1 1 2)] [s (list "a1" "b2" N)])]
    [ns (dataframe [n (list '(0 1) '(0 1 2) '(5) N '())])]
    [nested-ns (dataframe [n (list '((1) (2)) '((3)))])]
    [struct-ns (dataframe [n (list (list (hash "x" 1)) N) #:dtype '(list (struct [x i64]))])]
    [gappy-ns (dataframe [n (list (list N 1) (list N)) #:dtype '(list i64)])]
    [no-ns (dataframe [n '() #:dtype '(list i64)])]
    [null-ns (dataframe [n (list N N) #:dtype '(list i64)])]
    [cat-ns (dataframe [n (list '("a" "b")) #:dtype '(list categorical)])]
    [null-dtype-ns (dataframe [n (list (list N) (list N N)) #:dtype '(list null)])]
    [array-ns (dataframe [n (list (list (vector 1 2)) N) #:dtype '(list (array i64 2))])]
    [keyed-ns (dataframe [g '(1 1)] [n (list '(1) '(2 3))])]
    [sliced-ns (slice (dataframe [n (list '(9 9 9) '(1 2) '(3))]) 1 2)]
    [stacked-ns (vstack (dataframe [n (list '(1 2))]) (dataframe [n (list '(3) N)]))]
    [fixed (dataframe [n (list (vector 1 2)) #:dtype '(array i64 2)])]))

(define cases
  '([vc-sorted (select colors (value-counts "color" #:sort #t))]
    [vc-normalize (select colors (value-counts "color" #:sort #t #:normalize #t))]
    [vc-name (select colors (value-counts "color" #:sort #t #:name "n"))]
    [vc-name-empty (select colors (value-counts "color" #:sort #t #:name ""))]
    [vc-normalize-name (select colors (value-counts "color" #:sort #t #:normalize #t
                                                    #:name "share"))]
    [vc-parallel (select colors (value-counts "color" #:sort #t #:parallel #t))]
    [vc-all-null (select nulls (value-counts "x"))]
    [vc-empty (select nothing (value-counts "x"))]
    [vc-empty-normalize (select nothing (value-counts "x" #:normalize #t))]
    [vc-neg-zero (select neg-zero (value-counts "x"))]
    [vc-bools (select bools (value-counts "x" #:sort #t))]
    [vc-categorical (select cats (value-counts "x" #:sort #t))]
    [vc-enum (select enums (value-counts "x" #:sort #t))]
    [vc-lists (select lists (value-counts "x" #:sort #t))]
    [vc-structs (select structs (value-counts "x" #:sort #t))]
    [vc-arrays (select arrays (value-counts "x" #:sort #t))]
    [vc-zero-fields (select zero-fields (value-counts "x" #:sort #t))]
    [vc-stacked (select stacked (value-counts "x" #:sort #t))]
    [vc-expression (select colors (value-counts (str-to-uppercase "color") #:sort #t))]
    [vc-alias-before (select colors (value-counts (alias (col "color") "c") #:sort #t))]
    [vc-alias-after (select colors (alias (value-counts "color" #:sort #t) "v"))]
    [vc-literal (select colors (value-counts (lit 1)))]
    [vc-name-clash-raises (select colors (value-counts "color" #:name "color"))
                          "change #:name to fix"]
    [vc-count-column-raises (select count-named (value-counts "count"))
                            "`value-counts` on a column or series named"]
    [vc-over-raises (select groups (over (value-counts "x") "g"))
                    "the length of the window expression did not match that of the group"]
    [rle-ints (select ints (rle "x"))]
    [rle-lead-nulls (select lead-nulls (rle "x"))]
    [rle-all-null (select nulls (rle "x"))]
    [rle-empty (select nothing (rle "x"))]
    [rle-strings (select letters (rle "x"))]
    [rle-floats (select floats (rle "x"))]
    [rle-neg-zero (select neg-zero (rle "x"))]
    [rle-categorical (select cats (rle "x"))]
    [rle-lists (select lists (rle "x"))]
    [rle-structs (select structs (rle "x"))]
    [rle-arrays (select arrays (rle "x"))]
    [rle-zero-fields (select zero-fields (rle "x"))]
    [rle-stacked (select stacked (rle "x"))]
    [rle-sliced (select sliced (rle "x"))]
    [rle-literal (select colors (rle (lit 5)))]
    [rle-column-named-value (select value-named (rle "value"))]
    [rle-over-raises (select groups (over (rle "x") "g"))
                     "the length of the window expression did not match that of the group"]
    [rle-id-ints (select ints (rle-id "x"))]
    [rle-id-lead-nulls (select lead-nulls (rle-id "x"))]
    [rle-id-empty (select nothing (rle-id "x"))]
    [rle-id-floats (select floats (rle-id "x"))]
    [rle-id-lists (select lists (rle-id "x"))]
    [rle-id-structs (select structs (rle-id "x"))]
    [rle-id-zero-fields (select zero-fields (rle-id "x"))]
    [rle-id-stacked (select stacked (rle-id "x"))]
    [rle-id-over (select groups (over (rle-id "x") "g"))]
    [eg-named
     (select votes (str-extract-groups "url" "candidate=(?<candidate>\\w+)&ref=(?<ref>\\w+)"))]
    [eg-unnamed (select votes (str-extract-groups "url" "candidate=(\\w+)&ref=(\\w+)"))]
    [eg-mixed (select votes (str-extract-groups "url" "candidate=(\\w+)&ref=(?<ref>\\w+)"))]
    [eg-p-named (select votes (str-extract-groups "url" "candidate=(?P<c>\\w+)"))]
    [eg-no-groups (select votes (str-extract-groups "url" "candidate=\\w+"))]
    [eg-non-capturing (select votes (str-extract-groups "url" "(?:candidate)=(\\w+)"))]
    [eg-optional-group (select words (str-extract-groups "s" "(a)(b)?"))]
    [eg-empty-match (select words (str-extract-groups "s" "(x*)"))]
    [eg-first-match-only (select pairs (str-extract-groups "s" "(\\w)(\\d)"))]
    [eg-empty-frame (select no-words (str-extract-groups "s" "(?<a>\\d)(\\w)"))]
    [eg-all-null (select null-words (str-extract-groups "s" "(\\d)"))]
    [eg-unicode-name (select unicode-words (str-extract-groups "s" "(?<é>\\w)(\\d)"))]
    [eg-case-insensitive (select upper-words (str-extract-groups "s" "(?i)(a)(b)"))]
    [eg-nul-pattern (select nul-words (str-extract-groups "s" "(a\u0000b)"))]
    [eg-stacked (select stacked-words (str-extract-groups "s" "(\\w)(\\d)"))]
    [eg-literal (select nums (str-extract-groups (lit "x1") "(\\d)"))]
    [eg-unnest (select votes (struct-unnest (str-extract-groups "url" "ref=(?<ref>\\w+)")))]
    [eg-invalid-raises (select votes (str-extract-groups "url" "("))
                       "unclosed group" str-extract-groups]
    [eg-duplicate-name-raises (select votes (str-extract-groups "url" "(?<a>\\w)(?<a>\\w)"))
                              "duplicate capture group name" str-extract-groups]
    [eg-lookahead-raises (select votes (str-extract-groups "url" "(?=a)(\\w)"))
                         "look-around" str-extract-groups]
    [eg-too-big-raises (select votes (str-extract-groups "url" "(a{100000}){100000}"))
                       "exceeds size limit" str-extract-groups]
    [eg-on-int-raises (select nums (str-extract-groups "s" "(\\d)"))
                      "invalid series dtype: expected `String`, got `i64`"]
    [eg-on-categorical-raises (select cat-words (str-extract-groups "s" "(\\d)"))
                              "expected `String`, got `cat`"]
    [ls-fields (select ns (list->struct "n" #:fields '("a" "b")))]
    [ls-fields-three (select ns (list->struct "n" #:fields '("a" "b" "c")))]
    [ls-fields-one (select ns (list->struct "n" #:fields '("a")))]
    [ls-fields-none (select ns (list->struct "n" #:fields '()))]
    [ls-fields-empty-name (select ns (list->struct "n" #:fields '("")))]
    [ls-upper-bound (select ns (list->struct "n" #:upper-bound 3))]
    [ls-upper-bound-zero (select ns (list->struct "n" #:upper-bound 0))]
    [ls-procedure (select ns (list->struct "n" #:fields (lambda (i) (format "n~a" i))
                                           #:upper-bound 2))]
    [ls-nested-inner (select nested-ns (list->struct "n" #:fields '("a" "b")))]
    [ls-struct-inner (select struct-ns (list->struct "n" #:fields '("a")))]
    [ls-null-elements (select gappy-ns (list->struct "n" #:fields '("a" "b")))]
    [ls-empty-frame (select no-ns (list->struct "n" #:fields '("a")))]
    [ls-all-null-rows (select null-ns (list->struct "n" #:fields '("a")))]
    [ls-categorical-inner (select cat-ns (list->struct "n" #:fields '("a" "b")))]
    [ls-null-dtype-inner (select null-dtype-ns (list->struct "n" #:fields '("a" "b")))]
    [ls-array-inner (select array-ns (list->struct "n" #:fields '("a" "b")))]
    [ls-stacked (select stacked-ns (list->struct "n" #:fields '("a" "b")))]
    [ls-sliced (select sliced-ns (list->struct "n" #:fields '("a" "b")))]
    [ls-unnest (select ns (struct-unnest (list->struct "n" #:fields '("a" "b"))))]
    [ls-procedure-duplicate-raises
     (select ns (list->struct "n" #:fields (lambda (i) "x") #:upper-bound 2))
     "\"x\"" list->struct]
    [ls-on-flat-raises (select ints (list->struct "x" #:fields '("a")))
                       "attempted list to_struct on non-list dtype: i64"]
    [ls-on-array-raises (select fixed (list->struct "n" #:fields '("a" "b")))
                        "non-list dtype: array[i64, 2]"]
    [vc-unsorted (sort (unnest (select colors (value-counts "color")) "color") "color")]
    [vc-nulls (sort (unnest (select ints (value-counts "x")) "x") "x")]
    [vc-floats (sort (unnest (select floats (value-counts "x")) "x") "x")]
    [vc-in-agg (sort (agg (group-by keyed "g") (value-counts "x" #:sort #t)) "g")]
    [vc-in-agg-normalize
     (sort (agg (group-by keyed "g") (value-counts "x" #:sort #t #:normalize #t)) "g")]
    [vc-with-columns-raises (with-columns colors (value-counts "color"))
                            "unable to add a column of length 3 to a DataFrame of height 6"]
    [vc-series (value-counts (ref colors "color") #:sort #t)]
    [vc-series-name (value-counts (ref colors "color") #:sort #t #:name "n")]
    [vc-series-normalize (value-counts (ref colors "color") #:sort #t #:normalize #t)]
    [vc-series-unnamed (value-counts (series '(1 1 2)) #:sort #t)]
    [vc-series-pattern-name (value-counts (series '(1 1 2) #:name "^a.*$") #:sort #t)]
    [vc-series-empty (value-counts (ref nothing "x"))]
    [vc-series-name-clash-raises (value-counts (ref colors "color") #:name "color")
                                 "change #:name to fix"]
    [rle-unnest (unnest (select ints (rle "x")) "x")]
    [rle-in-agg (sort (agg (group-by keyed "g") (rle "x")) "g")]
    [rle-with-columns-raises (with-columns ints (rle "x"))
                             "unable to add a column of length 6 to a DataFrame of height 8"]
    [rle-series (rle (ref ints "x"))]
    [rle-series-unnamed (rle (series '(1 1 2)))]
    [rle-id-with-columns (with-columns ints (alias (rle-id "x") "run"))]
    [rle-id-in-agg (sort (agg (group-by keyed "g") (rle-id "x")) "g")]
    [rle-id-series (rle-id (ref ints "x"))]
    [eg-in-agg (sort (agg (group-by keyed-words "g") (str-extract-groups "s" "(\\w)(\\d)")) "g")]
    [eg-with-columns
     (with-columns stacked-words (alias (str-extract-groups "s" "(\\w)(\\d)") "t"))]
    [ls-in-agg (agg (group-by keyed-ns "g") (list->struct "n" #:fields '("a" "b")))]
    [ls-with-columns (with-columns ns (alias (list->struct "n" #:fields '("a" "b")) "t"))]))

(define run (make-runner fixtures))
