#lang racket/base

;; The arr- functions over an Array column, and the struct- functions.
;;
;; Inside `nix develop`:
;;   racket examples/79-arrays-and-structs.rkt

(require polars)

(define readings
  (dataframe [station '("Oslo" "Rome" "Bern")]
             [temps (list (vector 3 7 polars-null) (vector 21 25 23) polars-null)
                    #:dtype '(array i64 3)]))
(displayln (select readings "station"
                   (alias (arr-len "temps") "n")
                   (alias (arr-max "temps") "max")
                   (alias (arr-mean "temps") "mean")))
(displayln (select readings
                   (alias (arr-sum "temps") "sum")
                   (alias (arr-min "temps") "min")
                   (alias (arr-n-unique "temps") "distinct")))

(displayln (select readings
                   (alias (arr-get "temps" 1) "second")
                   (alias (arr-first "temps") "first")
                   (alias (arr-last "temps") "last")))
(displayln (select readings
                   (alias (arr-head "temps" 2) "head")
                   (alias (arr-tail "temps" 1) "tail")
                   (alias (arr-slice "temps" 1) "rest")))
(displayln (select (drop-nulls readings) (arr-head "temps" 2 #:as-array #t)))

(displayln (select readings
                   (alias (arr-sort "temps" #:descending #t #:nulls-last #t) "sorted")
                   (alias (arr-reverse "temps") "reversed")
                   (alias (arr-unique "temps" #:maintain-order #t) "distinct")))
(define hot (arr-eval "temps" (> (element) 20)))
(displayln (select readings
                   (alias (arr-contains "temps" 21) "has 21")
                   (alias (arr-any hot) "any")
                   (alias (arr-all hot) "all")))

(displayln (select readings (arr-eval "temps" (+ (/ (* (element) 9) 5.0) 32))))
(displayln (select readings (arr-eval "temps" (filter (element) (> (element) 5)) #:as-list #t)))
(displayln (select readings (~> (col "temps") arr->list (list->array 3))))
(define codes
  (dataframe [c (list (vector "a" "b") (vector "c" polars-null) polars-null)
                #:dtype '(array str 2)]))
(displayln (select codes (arr-join "c" "-") (alias (arr-join "c" "-" #:ignore-nulls #f) "strict")))

(define people
  (dataframe [person (list (hash "name" "Ann" "age" 31) (hash "name" "Bob" "age" polars-null)
                           polars-null)]))
(displayln (select people (struct-field "person" "name")))
(displayln (select people (struct-unnest "person")))
(displayln (select people (struct-field "person" #rx"^n")))
(displayln (select people (struct-rename-fields "person" '("years" "who"))))
(displayln (select people (struct-json-encode "person")))
(displayln (struct-fields (ref people "person")))
(displayln (struct-unnest (ref people "person")))
