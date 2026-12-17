#lang racket/base

;; explode, unnest, implode, as-struct and concat-list.
;;
;; Inside `nix develop`:
;;   racket examples/77-nested-verbs.rkt

(require polars)

(define posts
  (dataframe [id '("a" "b" "c")]
             [tags (list '("x" "y") '() polars-null)]))
(displayln (explode posts "tags"))
(displayln (explode posts "tags" #:empty-as-null #f #:keep-nulls #f))
(displayln (~> posts (select (~> (col "tags") explode))))
(displayln (explode (series (list '(1 2) '() polars-null))))

(define people
  (dataframe [name '("Ann" "Bob")]
             [home (list (hash "city" "Oslo" "zip" 1) polars-null)]))
(displayln (unnest people "home"))
(displayln (unnest people #:separator "_"))

(define keyed
  (dataframe [k '("a" "b" "a")]
             [v '(3 1 2)]))
(displayln (select keyed (implode "v")))
(displayln (~> keyed (group-by "k") (agg (~> (col "v") sort implode)) (sort "k")))
(displayln (implode (ref keyed "v")))

(define points
  (dataframe [x '(1 2)]
             [y (list 3 polars-null)]))
(displayln (select points (alias (as-struct "x" "y") "pt")))
(displayln (select points (as-struct (alias "x" "a") (alias (+ (col "y") 1) "b"))))

(displayln (with-columns points (alias (concat-list "x" "y" 0) "xs")))
(displayln (select (dataframe [a '((1 2) (3))]
                              [b (list '(4) polars-null)])
                   (concat-list "a" "b")))
