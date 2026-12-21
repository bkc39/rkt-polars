#lang racket/base

;; struct-with-fields with field, and the name- functions that rename a struct's fields.
;;
;; Inside `nix develop`:
;;   racket examples/80-struct-with-fields.rkt

(require polars)

(define people
  (dataframe [person (list (hash "name" "Ann" "age" 31) (hash "name" "Bob" "age" polars-null)
                           polars-null)]))
(displayln (select people (struct-with-fields "person"
                                              (alias (+ (field "age") 1) "next")
                                              (alias (field "name") "label"))))
(displayln (select people (struct-with-fields "person"
                                              (alias (field "age") "was")
                                              (* (field "age") 2))))
(displayln (select people (name-prefix-fields "person" "p_")))
(displayln (select people (struct-unnest (name-suffix-fields "person" "_1"))))

(define deep
  (dataframe [p (list (hash "q" (hash "r" 1)) polars-null (hash "q" polars-null))
                #:dtype '(struct [q (struct [r i64])])]))
(define add-s (struct-with-fields (field "q") (alias (+ (field "r") 1) "s")))
(displayln (select deep (struct-with-fields "p" add-s)))
(displayln (select deep (struct-with-fields "p" (alias (struct-field (field "q") "r") "rr"))))
