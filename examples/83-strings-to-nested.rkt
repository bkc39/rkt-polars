#lang racket/base

;; str-split, str-split-exact, str-splitn and str-json-decode: strings into lists and structs.
;;
;; Inside `nix develop`:
;;   racket examples/83-strings-to-nested.rkt

(require polars)

(define orders
  (dataframe [id '(1 2 3)]
             [tags (list "red,large" "blue" polars-null)]
             [pair (list "a=1" "b=2=x" polars-null)]
             [payload (list "{\"qty\":2,\"sizes\":[1,2]}" "{\"qty\":1,\"sizes\":[]}" polars-null)]))

(displayln
 (select orders "id" (str-split "tags" ",") (~> "tags" (str-split ",") list-len (alias "n"))))
(displayln (~> orders (select "id" (str-split "tags" ",")) (explode "tags")))
(displayln (~> orders
               (select "id" (~> "pair"
                                (str-split-exact "=" 1)
                                (struct-rename-fields '("key" "value"))))
               (unnest "pair")))
(displayln (~> orders
               (select "id" (~> "pair" (str-splitn "=" 2) (struct-rename-fields '("key" "rest"))))
               (unnest "pair")))
(displayln (~> orders
               (select "id" (str-json-decode "payload" '(struct [qty i64] [sizes (list i64)])))
               (unnest "payload")))
(displayln (select (dataframe [s '("a  b\tc")]) (str-split "s" "\\s+" #:literal #f)))
