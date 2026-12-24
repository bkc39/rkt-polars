#lang racket/base

(require racket/runtime-path
         (only-in polars/tests/generic/frame-table make-runner read-record))

(provide cases deviations fixtures recorded run)

(define-runtime-path expected-file "../../scribblings/data/str-nested-expected.rktd")

(define recorded (read-record expected-file))

(define fixtures
  '([N polars-null]
    [words (dataframe [s (list "a b c" "" N "abc" "a  b" " a " "é ü")])]
    [seps (dataframe [s (list "a,b" "a;b" "a b" N "ab")] [by (list "," ";" N "," "")])]
    [multi (dataframe [s '("a--b---c" "a,b," "a\u0000b")])]
    [no-words (dataframe [s '() #:dtype 'str])]
    [null-words (dataframe [s (list N N) #:dtype 'str])]
    [nums (dataframe [s '(1)])]
    [cat-words (dataframe [s '("a b") #:dtype 'categorical])]
    [keyed (dataframe [g '(1 1 2)] [s '("a b" "c" "d e")])]
    [stacked (vstack (dataframe [s '("a b")]) (dataframe [s (list "c" N)]))]
    [sliced (slice (dataframe [s '("x y" "a b" "c")]) 1 2)]
    [objs (dataframe [j (list "{\"a\":1,\"b\":true}" N "{\"a\":2,\"b\":false}")])]
    [scalars (dataframe [j (list "1" "2" "null" N)])]
    [mixed (dataframe [j '("1" "2.5")])]
    [quoted (dataframe [j '("\"x\"" "1" "true")])]
    [arrays (dataframe [j (list "[1,2]" "[]" "null" N)])]
    [deep (dataframe [j '("{\"a\":[{\"x\":1}]}" "{\"a\":null}")])]
    [extra (dataframe [j '("{\"a\":1,\"z\":3}")])]
    [missing (dataframe [j '("{\"b\":1}")])]
    [reordered (dataframe [j '("{\"b\":1,\"a\":2}")])]
    [repeated (dataframe [j '("{\"a\":1,\"a\":2}")])]
    [spaced (dataframe [j '("  {\"a\" : 1}  " "{\"a\":\n2}")])]
    [empties (dataframe [j '("{}" "{\"a\":1}")])]
    [dates (dataframe [j '("\"2024-01-02\"")])]
    [stamps (dataframe [j '("\"2024-01-02T03:04:05\"")])]
    [times (dataframe [j '("\"01:02:03\"")])]
    [decimals (dataframe [j '("1.25")])]
    [labels (dataframe [j '("\"a\"" "\"b\"")])]
    [labelled (dataframe [j '("{\"a\":\"x\"}")])]
    [big (dataframe [j '("300" "-1" "18446744073709551615")])]
    [nul-json (dataframe [j '("\"a\\u0000b\"")])]
    [bad (dataframe [j '("{\"a\":")])]
    [prose (dataframe [j '("not json")])]
    [pair (dataframe [j '("1 2")])]
    [quoted-number (dataframe [j '("\"12\"")])]
    [object (dataframe [j '("{\"a\":1}")])]
    [null-then-one (dataframe [j '("null" "1")])]
    [json-ints (dataframe [j '(1)])]
    [no-json (dataframe [j '() #:dtype 'str])]
    [json-keyed (dataframe [g '(1 1 2)] [j '("1" "2" "3")])]
    [json-sliced (slice (dataframe [j '("1" "2" "3")]) 1 2)]
    [json-stacked (vstack (dataframe [j '("1")]) (dataframe [j (list "2" N)]))]
    [blank (dataframe [j '("")])]
    [comma-row (dataframe [j '("1,2" "3")])]
    [torn (dataframe [j '("\"a" "b\"")])]
    [nul-number (dataframe [j '("1\u00002" "3")])]
    [nul-bool (dataframe [j '("true\u0000false" "true")])]
    [nul-list (dataframe [j '("[1\u00002,3]")])]
    [zulu-stamps (dataframe [j '("\"2024-01-02T03:04:05Z\"")])]
    [durations (dataframe [j '("1000" "-5")])]
    [sizes (dataframe [j (list "[1,2]" N "null" "[3,null]")])]
    [short (dataframe [j '("[1,2]" "[1]")])]
    [long (dataframe [j '("[1,2]" "[1,2,3]")])]
    [balanced (dataframe [j '("[1]" "[1,2,3]")])]
    [widthless (dataframe [j (list "[]" N)])]
    [one (dataframe [j '("1")])]
    [grids (dataframe [j (list "[[1,2],[3,4]]" N "[null,[5,6]]")])]
    [grid-lists (dataframe [j (list "[[1,2],[3,4]]" "[]" N "[null]")])]
    [ragged (dataframe [j (list "[[1,2],[3]]" "[null,[]]" N)])]
    [sized (dataframe [j (list "{\"a\":[1,2],\"b\":1}" N "{\"a\":null}" "{\"b\":2}")])]
    [all-null (dataframe [j (list N N) #:dtype 'str])]
    [halves (dataframe [j '("1.255" "1.245" "1.235" "-1.255")])]
    [number-forms (dataframe [j (list "1" "-2" "1e2" "1.5e-1" N "null")])]
    [quoted-decimals (dataframe [j '("\"1.25\"" "\"1.255\"")])]
    [wide-integers
     (dataframe [j '("9007199254740993" "9223372036854775808" "18446744073709551616")])]
    [word (dataframe [j '("\"x\"")])]
    [truth (dataframe [j '("true")])]
    [five-digits (dataframe [j '("12345")])]
    [price-pair (dataframe [j '("[1.25,2]")])]
    [wide-floats (dataframe [j '("1234.5" "12345.0")])]))

(define cases
  '([split-space (select words (str-split "s" " "))]
    [split-empty-sep (select words (str-split "s" ""))]
    [split-not-found (select words (str-split "s" "x"))]
    [split-inclusive (select words (str-split "s" " " #:inclusive #t))]
    [split-inclusive-empty-sep (select words (str-split "s" "" #:inclusive #t))]
    [split-null-sep (select words (str-split "s" (cast (lit polars-null) 'str)))]
    [split-regex (select words (str-split "s" "\\s+" #:literal #f))]
    [split-regex-empty (select words (str-split "s" "" #:literal #f))]
    [split-regex-inclusive (select words (str-split "s" "\\s+" #:literal #f #:inclusive #t))]
    [split-regex-invalid-raises (select words (str-split "s" "(" #:literal #f))
                                "invalid regex pattern in str.split_regex"]
    [split-regex-invalid-lenient (select words (str-split "s" "(" #:literal #f #:strict #f))]
    [split-literal-metachar (select multi (str-split "s" "-+"))]
    [split-by-column (select seps (str-split "s" (col "by")))]
    [split-by-column-inclusive (select seps (str-split "s" (col "by") #:inclusive #t))]
    [split-by-column-regex (select seps (str-split "s" (col "by") #:literal #f))]
    [split-multi-char (select multi (str-split "s" "--"))]
    [split-multi-char-inclusive (select multi (str-split "s" "--" #:inclusive #t))]
    [split-comma (select multi (str-split "s" ","))]
    [split-nul (select multi (str-split "s" "\u0000"))]
    [split-empty-frame (select no-words (str-split "s" " "))]
    [split-all-null (select null-words (str-split "s" " "))]
    [split-stacked (select stacked (str-split "s" " "))]
    [split-sliced (select sliced (str-split "s" " "))]
    [split-literal-receiver (select nums (str-split (lit "a b") " "))]
    [split-on-int-raises (select nums (str-split "s" " "))
                         "invalid series dtype: expected `String`, got `i64`"]
    [split-on-categorical-raises (select cat-words (str-split "s" " "))
                                 "expected `String`, got `cat`"]
    [exact-0 (select words (str-split-exact "s" " " 0))]
    [exact-1 (select words (str-split-exact "s" " " 1))]
    [exact-2 (select words (str-split-exact "s" " " 2))]
    [exact-empty-sep (select words (str-split-exact "s" "" 1))]
    [exact-inclusive (select words (str-split-exact "s" " " 1 #:inclusive #t))]
    [exact-by-column (select seps (str-split-exact "s" (col "by") 1))]
    [exact-never-null (select words (is-null (str-split-exact "s" " " 1)))]
    [exact-empty-frame (select no-words (str-split-exact "s" " " 1))]
    [exact-on-int-raises (select nums (str-split-exact "s" " " 1))
                         "invalid series dtype: expected `String`, got `i64`"]
    [splitn-0 (select words (str-splitn "s" " " 0))]
    [splitn-1 (select words (str-splitn "s" " " 1))]
    [splitn-2 (select words (str-splitn "s" " " 2))]
    [splitn-empty-sep (select words (str-splitn "s" "" 2))]
    [splitn-by-column (select seps (str-splitn "s" (col "by") 2))]
    [splitn-never-null (select words (is-null (str-splitn "s" " " 2)))]
    [jd-struct (select objs (str-json-decode "j" '(struct [a i64] [b bool])))]
    [jd-struct-null-row (select objs (is-null (str-json-decode "j" '(struct [a i64] [b bool]))))]
    [jd-int (select scalars (str-json-decode "j" 'i64))]
    [jd-float (select mixed (str-json-decode "j" 'f64))]
    [jd-int-truncates (select mixed (str-json-decode "j" 'i64))]
    [jd-string-of-scalars (select quoted (str-json-decode "j" 'str))]
    [jd-list (select arrays (str-json-decode "j" '(list i64)))]
    [jd-nested (select deep (str-json-decode "j" '(struct [a (list (struct [x i64]))])))]
    [jd-extra-field (select extra (str-json-decode "j" '(struct [a i64])))]
    [jd-missing-field (select missing (str-json-decode "j" '(struct [a i64] [b i64])))]
    [jd-field-order (select reordered (str-json-decode "j" '(struct [a i64] [b i64])))]
    [jd-duplicate-key (select repeated (str-json-decode "j" '(struct [a i64])))]
    [jd-whitespace (select spaced (str-json-decode "j" '(struct [a i64])))]
    [jd-zero-fields (select empties (str-json-decode "j" '(struct)))]
    [jd-date (select dates (str-json-decode "j" 'date))]
    [jd-datetime (select stamps (str-json-decode "j" '(datetime microseconds)))]
    [jd-time (select times (str-json-decode "j" 'time))]
    [jd-decimal (select decimals (str-json-decode "j" '(decimal 10 2)))]
    [jd-categorical (select labels (str-json-decode "j" 'categorical))]
    [jd-categorical-field (select labelled (str-json-decode "j" '(struct [a categorical])))]
    [jd-enum-miss-raises (select labels (str-json-decode "j" '(enum a)))
                         "1 of 2 values is not in the enum: b"]
    [jd-i8-overflow (select big (str-json-decode "j" 'i8))]
    [jd-u64 (select big (str-json-decode "j" 'u64))]
    [jd-nul (select nul-json (str-json-decode "j" 'str))]
    [jd-invalid-raises (select bad (str-json-decode "j" '(struct [a i64])))
                       "error deserializing JSON"]
    [jd-not-json-raises (select prose (str-json-decode "j" 'i64)) "error deserializing JSON"]
    [jd-two-values-raises (select pair (str-json-decode "j" 'i64)) "error deserializing JSON"]
    [jd-quoted-number-raises (select quoted-number (str-json-decode "j" 'i64))
                             "error deserializing JSON"]
    [jd-object-as-string-raises (select object (str-json-decode "j" 'str))
                                "error deserializing JSON"]
    [jd-null-dtype-raises (select null-then-one (str-json-decode "j" 'null))
                          "error deserializing JSON"]
    [jd-on-int-raises (select json-ints (str-json-decode "j" 'i64))
                      "invalid series dtype: expected `String`, got `i64`"]
    [jd-literal (select nums (str-json-decode (lit "{\"a\":1}") '(struct [a i64])))]
    [jd-sliced (select json-sliced (str-json-decode "j" 'i64))]
    [jd-stacked (select json-stacked (str-json-decode "j" 'i64))]
    [jd-empty-frame (select no-json (str-json-decode "j" '(struct [a i64])))]
    [jd-named-zone-raises
     (select no-json (str-json-decode "j" '(datetime microseconds "Europe/London")))
     "json-decode-dtype/c" str-json-decode]
    [jd-nested-named-zone-raises
     (select no-json (str-json-decode "j" '(list (datetime milliseconds "Etc/UTC"))))
     "json-decode-dtype/c" str-json-decode]
    [jd-utc-zone (select zulu-stamps (str-json-decode "j" '(datetime microseconds "UTC")))]
    [jd-utc-lowercase (select zulu-stamps (str-json-decode "j" '(datetime milliseconds "utc")))]
    [jd-utc-offset (select zulu-stamps (str-json-decode "j" '(datetime nanoseconds "+00:00")))]
    [jd-utc-bare-offset (select zulu-stamps (str-json-decode "j" '(datetime milliseconds "00:00")))]
    [jd-duration (select durations (str-json-decode "j" 'duration))]
    [jd-list-of-duration (select durations (str-json-decode "j" '(list duration)))]
    [jd-blank-row (select blank (str-json-decode "j" 'i64)) "row 0 is not a single JSON value"]
    [jd-comma-row (select comma-row (str-json-decode "j" 'i64))
                  "row 0 is not a single JSON value"]
    [jd-torn-rows (select torn (str-json-decode "j" 'str)) "row 0 is not a single JSON value"]
    [jd-nul-in-number-raises (select nul-number (str-json-decode "j" 'i64))
                             "row 0 is not a single JSON value"]
    [jd-nul-in-bool-raises (select nul-bool (str-json-decode "j" 'bool))
                           "row 0 is not a single JSON value"]
    [jd-nul-in-list-raises (select nul-list (str-json-decode "j" '(list i64)))
                           "row 0 is not a single JSON value"]
    [jd-array (select sizes (str-json-decode "j" '(array i64 2)))]
    [jd-array-short-raises (select short (str-json-decode "j" '(array i64 2)))
                           "not all elements have the specified width 2"]
    [jd-array-long-raises (select long (str-json-decode "j" '(array i64 2)))
                          "not all elements have the specified width 2"]
    [jd-array-balanced-raises (select balanced (str-json-decode "j" '(array i64 2)))
                              "not all elements have the specified width 2"]
    [jd-array-width-0 (select widthless (str-json-decode "j" '(array i64 0)))]
    [jd-array-scalar (select one (str-json-decode "j" '(array i64 1)))]
    [jd-array-of-array (select grids (str-json-decode "j" '(array (array i64 2) 2)))]
    [jd-list-of-array (select grid-lists (str-json-decode "j" '(list (array i64 2))))]
    [jd-array-of-list (select ragged (str-json-decode "j" '(array (list i64) 2)))]
    [jd-struct-of-array
     (select sized (str-json-decode "j" '(struct [a (array i64 2)] [b i64])))]
    [jd-array-no-rows (select no-json (str-json-decode "j" '(array i64 2)))]
    [jd-array-all-null (select all-null (str-json-decode "j" '(array i64 2)))]
    [jd-decimal-rounds (select halves (str-json-decode "j" '(decimal 10 2)))]
    [jd-decimal-forms (select number-forms (str-json-decode "j" '(decimal 10 2)))]
    [jd-decimal-text (select quoted-decimals (str-json-decode "j" '(decimal 10 2)))]
    [jd-decimal-integers (select wide-integers (str-json-decode "j" '(decimal 38 0)))]
    [jd-decimal-word-raises (select word (str-json-decode "j" '(decimal 10 2)))
                            "error deserializing value"]
    [jd-decimal-bool-raises (select truth (str-json-decode "j" '(decimal 10 2)))
                            "error deserializing value"]
    [jd-decimal-overflow-raises (select five-digits (str-json-decode "j" '(decimal 5 2)))
                                "error deserializing value"]
    [jd-array-of-decimal (select price-pair (str-json-decode "j" '(array (decimal 10 2) 2)))]
    [jd-decimal-float-overflow (select wide-floats (str-json-decode "j" '(decimal 5 2)))
                               "error deserializing"]
    [split-in-agg (sort (agg (group-by keyed "g") (str-split "s" " ")) "g")]
    [exact-unnest (unnest (select words (str-split-exact "s" " " 1)) "s")]
    [jd-in-agg (sort (agg (group-by json-keyed "g") (str-json-decode "j" 'i64)) "g")]))

(define deviations
  '([jd-decimal-float-overflow (("j" (decimal 5 2) (2469/2 12345)))]
    [jd-blank-row (("j" int64 ()))]
    [jd-comma-row (("j" int64 (1 2 3)))]
    [jd-torn-rows (("j" string ("a,b")))]
    [jd-nul-in-number-raises (("j" int64 (1 3)))]
    [jd-nul-in-bool-raises (("j" boolean (#t #t)))]
    [jd-nul-in-list-raises (("j" (list int64) ((1 3))))]))

(define run (make-runner fixtures))
