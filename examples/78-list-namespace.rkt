#lang racket/base

;; The list- functions over a List column, list-eval and element.
;;
;; Inside `nix develop`:
;;   racket examples/78-list-namespace.rkt

(require polars)

(define weather
  (dataframe [city '("Oslo" "Rome" "Bern")]
             [temps (list (list 3 7 polars-null) '(21 25) '())]))
(displayln (select weather "city"
                   (alias (list-len "temps") "n")
                   (alias (list-max "temps") "max")
                   (alias (list-mean "temps") "mean")))
(displayln (select weather
                   (alias (list-sum "temps") "sum")
                   (alias (list-min "temps") "min")
                   (alias (list-n-unique "temps") "distinct")))

(displayln (select weather
                   (alias (list-get "temps" 1 #:null-on-oob #t) "second")
                   (alias (list-first "temps") "first")
                   (alias (list-last "temps") "last")))
(displayln (select weather
                   (alias (list-head "temps" 2) "head")
                   (alias (list-tail "temps" 1) "tail")
                   (alias (list-slice "temps" 1) "rest")))

(displayln (select weather
                   (alias (list-sort "temps" #:descending #t #:nulls-last #t) "sorted")
                   (alias (list-reverse "temps") "reversed")
                   (alias (list-drop-nulls "temps") "clean")))

(define warm (list-eval "temps" (> (element) 20)))
(displayln (select weather
                   (alias (list-contains "temps" 21) "has 21")
                   (alias (list-any warm) "any")
                   (alias (list-all warm) "all")))

(define posts
  (dataframe [tags (list '("b" "a" "b") (list "c" polars-null) polars-null)]))
(displayln (select posts
                   (alias (list-join "tags" "-") "joined")
                   (alias (list-join "tags" "-" #:ignore-nulls #f) "strict")
                   (alias (list-unique "tags" #:maintain-order #t) "distinct")
                   (alias (list-n-unique "tags") "n")))
(displayln (select posts (~> (col "tags") list-sort (list-join ","))))

(displayln (select weather (list-eval "temps" (+ (/ (* (element) 9) 5.0) 32))))
(displayln (select weather (list-eval "temps" (rank (element) #:descending #t))))
(displayln (select weather (list-eval "temps" (filter (element) (> (element) 5)))))
