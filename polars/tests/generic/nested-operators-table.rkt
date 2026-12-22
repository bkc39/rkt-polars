#lang racket/base

(require racket/runtime-path
         (only-in racket/list make-list)
         (only-in polars polars-null)
         (only-in polars/tests/generic/frame-table make-runner read-record))

(provide cases deviations fixtures recorded run)

(define-runtime-path expected-file "../../scribblings/data/nested-operators-expected.rktd")

(define recorded (read-record expected-file))

(define fixtures
  '([N polars-null]
    [lists (dataframe [l1 (list '(1 2) '(3) N (list N 4)) #:dtype '(list i64)]
                      [l2 (list '(10 20) '(30) '(1) '(5 6))]
                      [i '(10 20 30 40)])]
    [l1 (ref lists "l1")]
    [l2 (ref lists "l2")]
    [ints (ref lists "i")]
    [arrays (dataframe [a1 (list (vector 1 2) (vector 3 4) N) #:dtype '(array i64 2)]
                       [a2 (list (vector 10 20) (vector 30 40) (vector 1 2))
                           #:dtype '(array i64 2)])]
    [a1 (ref arrays "a1")]
    [a2 (ref arrays "a2")]
    [pair-frame (dataframe [l '((1 2) (3 4) (5 6))])]
    [pairs (ref pair-frame "l")]
    [one-pair (series '((1 2)) #:name "p")]
    [short (series (list '(1 2) '(3)) #:name "p")]
    [array (series (list (vector 1 2)) #:name "a" #:dtype '(array i64 2))]
    [wide (series (list (vector 1 2 3)) #:name "w" #:dtype '(array i64 3))]
    [lol-frame (dataframe [n '(((1) (2 3)))])]
    [lol (ref lol-frame "n")]
    [u8-frame (dataframe [u '((250)) #:dtype '(list u8)])]
    [u8 (ref u8-frame "u")]
    [u8-ten (series '((10)) #:name "v" #:dtype '(list u8))]
    [i8 (series '((100)) #:name "u" #:dtype '(list i8))]
    [i8-two (series '((2)) #:name "v" #:dtype '(list i8))]
    [bools (series '((#t #f)) #:name "b")]
    [bools-too (series '((#t #t)) #:name "c")]
    [i32 (series '((1 2)) #:name "j" #:dtype '(list i32))]
    [i64-pair (series '((10 20)) #:name "k")]
    [null-lists (dataframe [z (list (list N) (list N N)) #:dtype '(list null)])]
    [f32-frame (dataframe [f '((1.0 3.0)) #:dtype '(list f32)])]
    [structs (series (list (hash "a" 1) (hash "a" 2)) #:name "s")]
    [i8-wide (series '((100 -1)) #:name "u" #:dtype '(list i8))]
    [u8-wide (series '((250 1)) #:name "u" #:dtype '(list u8))]
    [u32-wide (series '((5)) #:name "u" #:dtype '(list u32))]
    [array-i8-wide (series (list (vector 100 -1)) #:name "a" #:dtype '(array i8 2))]
    [quotient-frame (dataframe [s (list (hash "a" -7 "b" 1.5) (hash "a" -7 "b" 1.5))]
                               [t (list (hash "a" 2 "b" 0.5) (hash "a" 0 "b" 0.0))])]
    [dividends (ref quotient-frame "s")]
    [divisors (ref quotient-frame "t")]
    [int-parts (dataframe [g '("x" "x" "y" "y")]
                          [i (list (hash "x" -7 "y" 9) (hash "x" 7 "y" 0) N (hash "x" N "y" 5))]
                          [j (list (hash "x" 2 "y" 4) (hash "x" 0 "y" 0)
                                   (hash "x" 3 "y" 2) (hash "x" 4 "y" 2))]
                          [one (list (hash "x" 2) (hash "x" 0) (hash "x" 3) (hash "x" 4))]
                          [n (list 2 0 3 N)]
                          [none (list N N N N) #:dtype '(struct [x i64] [y i64])])]
    [no-parts (filter int-parts (= (col "g") "z"))]
    [byte-frame (dataframe [b (list (hash "x" 7 "y" 200)) #:dtype '(struct [x u8] [y u8])])]
    [half-frame (dataframe [f (list (hash "x" 7.0) (hash "x" 1.0)) #:dtype '(struct [x f32])]
                           [h (list (hash "x" 9.0) (hash "x" 3.0)) #:dtype '(struct [x f32])])]
    [nested-frame (dataframe [s (list (hash "p" (hash "x" -7) "q" 3))]
                             [t (list (hash "p" (hash "x" 2) "q" 2))])]
    [names-frame (dataframe [s (list (hash "a" 1 "b" 10))] [t (list (hash "b" 2 "c" 5))])]
    [mixed-frame (dataframe [b (list (hash "x" #t))]
                            [w (list (hash "x" "3"))]
                            [l (list (hash "x" '(1 2)))]
                            [k (list (hash "x" 2))])]))

(define cases
  '([list-add-list (+ l1 l2)]
    [array-add-array (+ a1 a2)]
    [list-sub-list (- l1 l2)]
    [list-mul-list (* l1 l2)]
    [list-mod-list (mod l1 l2)]
    [list-truediv-list (/ l1 l2)]
    [list-eq-list (= l1 l2)]
    [list-ne-list (!= l1 l2)]
    [list-add-int-series (+ l1 ints)]
    [int-series-add-list (+ ints l1)]
    [list-add-int (select lists (+ (col "l1") 2))]
    [list-mul-int-expr (select lists (* (col "l1") 2))]
    [int-div-list-expr (select lists (/ 2 (col "l1")))]
    [list-div-real (select lists (/ (col "l1") 2.5))]
    [list-add-null (select lists (+ (col "l1") N))]
    [list-div-zero (select lists (/ (col "l1") 0))]
    [list-mod-zero (select lists (mod (col "l1") 0))]
    [array-add-int (select arrays (+ (col "a1") 1))]
    [array-div-2 (select arrays (/ (col "a1") 2))]
    [u8-wrap (+ u8 u8-ten)]
    [i8-mul-wrap (* i8 i8-two)]
    [bool-add-bool (+ bools bools-too)]
    [i32-add-i64 (+ i32 i64-pair)]
    [lol-div-2 (select lol-frame (/ (col "n") 2))]
    [lol-add-real (+ lol 2.5)]
    [null-list-div-2 (select null-lists (/ (col "z") 2))]
    [u8-div-2 (select u8-frame (/ (col "u") 2))]
    [u8-add-1 (select u8-frame (+ (col "u") 1))]
    [f32-div-real (select f32-frame (/ (col "f") 2.5))]
    [one-row-broadcast (+ one-pair pairs)]
    [list-eq-list-expr (select lists (= (col "l1") (col "l2")))]
    [struct-add-struct (+ structs structs)]
    [struct-div-struct (/ dividends divisors)]
    [struct-add-real-expr (select quotient-frame (+ (col "s") 1.5))]
    [lit-list (select lists (col "i") (lit '(1 2)))]
    [lit-list-alone (select lists (lit '(1 2)))]
    [lit-empty (select lists (col "i") (lit '()))]
    [lit-null-element (select lists (col "i") (lit (list N)))]
    [lit-nested (select lists (lit '((1) (2 3))))]
    [lit-dict (select lists (lit (hash "a" 1 "b" "x")))]
    [lit-empty-dict (select lists (lit (hash)))]
    [col-add-list (select pair-frame (+ (col "l") '(10 20)))]
    [col-mul-lit-list (select pair-frame (* (col "l") (lit '(10 20))))]
    [list-add-array-raises (+ one-pair array) "add operation not supported for dtypes"]
    [array-width-raises (+ array wide) "differing dtypes"]
    [outer-length-raises (+ l1 short) "different lengths"]
    [inner-length-raises (+ one-pair (series '((1)) #:name "q")) "list lengths differed"]
    [lol-add-lol-raises (+ lol lol) "non-numeric inner types"]
    [list-lt-list-raises (< l1 l2) "cannot perform '<' comparison"]
    [list-eq-int-raises (= l1 2) "could not evaluate comparison"]
    [neg-list-raises (- l1) "cannot negate a series of this dtype"]
    [struct-add-int-raises (+ structs 1) "cannot be an element of a series of this dtype"]
    [struct-add-null-raises (+ structs N) "cannot be an element of a series of this dtype"]
    [i8-mul-wide-raises (* i8-wide 1000) "the result does not fit its dtype"]
    [u8-sub-wide-raises (- u8-wide 300) "the result does not fit its dtype"]
    [u32-sub-wide-raises (- u32-wide 8589934592) "the result does not fit its dtype"]
    [array-i8-mul-wide-raises (* array-i8-wide 1000) "the result does not fit its dtype"]
    [list-add-string-raises (+ l1 "x") "add operation not supported for dtypes"]
    [lit-short-raises (select pair-frame (+ (col "l") (lit '(10)))) "list lengths differed"]
    [struct-div-struct-expr (select quotient-frame (/ (col "s") (col "t")))]
    [struct-div-int-expr (select int-parts (/ (col "i") 2))]
    [struct-div-zero-expr (select int-parts (/ (col "i") 0))]
    [struct-div-real-expr (select quotient-frame (/ (col "s") 2.5))]
    [struct-div-column-expr (select int-parts (/ (col "i") (col "n")))]
    [struct-div-one-field-expr (select int-parts (/ (col "i") (col "one")))]
    [column-div-one-field-expr (select int-parts (/ (col "n") (col "one")))]
    [struct-div-nulls-expr (select int-parts (/ (col "i") (col "j")))]
    [struct-div-first-expr (select int-parts (/ (col "i") (first (col "j"))))]
    [first-div-struct-expr (select int-parts (/ (first (col "i")) (col "j")))]
    [first-div-first-expr (select int-parts (/ (first (col "i")) (first (col "j"))))]
    [struct-div-lit-expr (select int-parts (/ (col "i") (hash "x" 2 "y" 4)))]
    [lit-div-lit-expr (select int-parts (/ (lit (hash "x" 7)) (lit (hash "x" 2))))]
    [struct-div-div-expr (select int-parts (/ (col "i") (col "j") (col "j")))]
    [struct-sum-div-expr (select int-parts (/ (+ (col "i") (col "j")) (col "j")))]
    [built-struct-div-expr
     (select int-parts (/ (as-struct "n") (as-struct (+ (col "n") 1))))]
    [quotient-field-expr (select int-parts (struct-field (/ (col "i") (col "j")) "y"))]
    [struct-div-over (select int-parts (over (/ (col "i") (first (col "j"))) "g"))]
    [struct-div-agg (sort (agg (group-by int-parts "g")
                               (alias (/ (col "i") (col "j")) "rows")
                               (alias (/ (col "i") (first (col "j"))) "first")
                               (alias (/ (first (col "i")) (first (col "j"))) "firsts")
                               (alias (/ (col "i") 2) "halves"))
                          "g")]
    [struct-u8-div-expr (select byte-frame (/ (col "b") (col "b")))]
    [struct-f32-div-expr (select half-frame (/ (col "f") (col "h")))]
    [struct-div-by-position (/ (ref names-frame "s") (ref names-frame "t"))]
    [struct-div-by-position-expr (select names-frame (/ (col "s") (col "t")))]
    [struct-div-null-expr (select int-parts (/ (col "i") N))]
    [struct-div-all-null-expr (select int-parts (/ (col "i") (col "none")))]
    [all-null-div-struct-expr (select int-parts (/ (col "none") (col "j")))]
    [struct-div-no-rows-expr (select no-parts (/ (col "i") (col "j")))]
    [struct-nested-div-expr (select nested-frame (/ (col "s") (col "t")))]
    [struct-div-all-null (/ (ref int-parts "none") (ref int-parts "j"))]
    [struct-div-no-rows (/ (ref no-parts "i") (ref no-parts "j"))]
    [struct-div-bool-raises (select mixed-frame (/ (col "k") (col "b"))) "non-numeric fields"]
    [struct-string-div-raises (select mixed-frame (/ (col "w") (col "k"))) "non-numeric fields"]
    [struct-list-div-raises (select mixed-frame (/ (col "l") 2)) "non-numeric fields"]
    [struct-nested-div-int-raises (select nested-frame (/ (col "s") 2)) "non-numeric fields"]
    [struct-div-widths-raises
     (select int-parts (/ (col "one") (col "i"))) "structs of different length"]
    [int-div-struct-raises (select int-parts (/ 2 (col "i"))) "structs of different length"]
    [int-div-one-field-raises
     (select int-parts (/ 2 (col "one"))) "expected struct fields to have given length"]))

(define xy '(struct ("x" float64) ("y" float64)))
(define null-rows (make-list 4 polars-null))
(define null-operand
  "null rows, as Python's + and * of a null operand give, where Python 1.42.1 casts an all-null struct to a flat Float64 and raises")
(define no-rows
  "an empty Struct column, the dtype the plan declares, where Python 1.42.1 casts an empty struct to a flat Float64")

(define deviations
  `([u8-add-1
     "a number beside a List or Array column keeps the leaf dtype, as beside a flat column, where Python 1.42.1 widens it to Int32"
     (("u" (list uint8) ((251))))]
    [f32-div-real
     "a number beside a List or Array column keeps the leaf dtype, as beside a flat column, where Python 1.42.1 widens it to Float64"
     (("f" (list float32) ((0.4000000059604645 1.2000000476837158))))]
    [struct-div-null-expr ,null-operand (("i" ,xy ,null-rows))]
    [struct-div-all-null-expr ,null-operand (("i" ,xy ,null-rows))]
    [all-null-div-struct-expr ,null-operand (("none" ,xy ,null-rows))]
    [struct-div-no-rows-expr ,no-rows (("i" ,xy ()))]
    [struct-nested-div-expr
     "a nested struct divides, as Python's eager operator does, where Python 1.42.1's expression raises"
     (("s" (struct ("p" (struct ("x" float64))) ("q" float64))
           (,(hash "p" (hash "x" -3.5) "q" 1.5))))]
    [struct-div-all-null ,null-operand (("none" ,xy ,null-rows))]
    [struct-div-no-rows ,no-rows (("i" ,xy ()))]))

(define run (make-runner fixtures))
