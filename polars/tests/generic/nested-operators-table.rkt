#lang racket/base

(require racket/runtime-path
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
    [divisors (ref quotient-frame "t")]))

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
    [lit-short-raises (select pair-frame (+ (col "l") (lit '(10)))) "list lengths differed"]))

(define deviations
  '([u8-add-1
     "a number beside a List or Array column keeps the leaf dtype, as beside a flat column, where Python 1.42.1 widens it to Int32"
     (("u" (list uint8) ((251))))]
    [f32-div-real
     "a number beside a List or Array column keeps the leaf dtype, as beside a flat column, where Python 1.42.1 widens it to Float64"
     (("f" (list float32) ((0.4000000059604645 1.2000000476837158))))]))

(define run (make-runner fixtures))
