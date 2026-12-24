#lang racket/base

;; str-json-decode to Array and Decimal dtypes: exact prices and fixed-width sizes.
;;
;; Inside `nix develop`:
;;   racket examples/84-json-to-arrays-and-decimals.rkt

(require polars)

(define lines
  (dataframe [id '(1 2 3)]
             [payload (list "{\"price\":\"19.99\",\"size\":[2,3]}"
                            "{\"price\":\"0.10\",\"size\":[1,null]}"
                            polars-null)]))

(define line-dtype '(struct [price (decimal 10 2)] [size (array i64 2)]))

(define orders
  (~> lines (select "id" (str-json-decode "payload" line-dtype)) (unnest "payload")))

(displayln orders)
(displayln (map dtype (list (ref orders "price") (ref orders "size"))))
(displayln (sum (ref orders "price")))
(displayln (cast (series '("1.25" "1.255" "soon") #:name "price") '(decimal 10 2)))

(define ragged (dataframe [size '("[2,3]" "[4]")]))

(with-handlers ([exn:fail? (lambda (e) (displayln (exn-message e)))])
  (select ragged (str-json-decode "size" '(array i64 2))))
