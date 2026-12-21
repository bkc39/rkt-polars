#lang racket/base

(require (only-in racket/contract/base ->i contract-out or/c)
         (only-in polars/private/expr Expr-ptr? col lazyframe-drop lazyframe-select)
         (only-in (submod polars/private/expr internal)
                  expr-rle-id/who expr-rle/who expr-value-counts/who lazyframe-unnest/who)
         (only-in polars/private/foreign series-name)
         (only-in (submod polars/private/foreign internal) dataframe-column/who)
         (only-in polars/private/generic/clauses dataframe)
         (only-in polars/private/generic/core dataframe? series? wrap-series)
         (only-in polars/private/generic/expr-util ->col-expr col-expr/c)
         (only-in polars/private/generic/reshape collect-frame)
         (only-in polars/private/resource with-release))

(provide
 (contract-out
  [value-counts
   (->i ([x (or/c series? col-expr/c)])
        (#:sort [sort boolean?]
         #:parallel [parallel boolean?]
         #:name [name (or/c #f string?)]
         #:normalize [normalize boolean?])
        [result (x) (if (series? x) dataframe? Expr-ptr?)])]
  [rle (->i ([x (or/c series? col-expr/c)])
            [result (x) (if (series? x) series? Expr-ptr?)])]
  [rle-id (->i ([x (or/c series? col-expr/c)])
               [result (x) (if (series? x) series? Expr-ptr?)])]))

(define (value-counts x #:sort [sort #f] #:parallel [parallel #f] #:name [name #f]
                      #:normalize [normalize #f])
  (error 'value-counts "unimplemented"))

(define (rle x)
  (error 'rle "unimplemented"))

(define (rle-id x)
  (error 'rle-id "unimplemented"))
