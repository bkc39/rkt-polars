#lang racket/base

(require (only-in racket/contract/base ->i contract-out listof rename-contract unsupplied-arg?)
         (only-in polars/private/expr ->key-expr Expr-ptr? mapping-strategy/c)
         (only-in (submod polars/private/expr internal) expr-over-with-options/who)
         (only-in polars/private/generic/expr-util ->col-expr ->keys col-expr/c sort-keys/c))

(define over/c
  (rename-contract
   (->i ([e col-expr/c])
        (#:order-by [order-by sort-keys/c]
         #:descending [descending boolean?]
         #:nulls-last [nulls-last boolean?]
         #:mapping-strategy [mapping-strategy mapping-strategy/c])
        #:rest [keys (listof col-expr/c)]
        #:pre/desc (keys order-by)
        (or (pair? keys)
            (not (unsupplied-arg? order-by))
            "a window needs a key or #:order-by")
        [result Expr-ptr?])
   'over/c))

(provide (contract-out [over over/c]))

(define (over e
              #:order-by [order-by '()]
              #:descending [descending #f]
              #:nulls-last [nulls-last #f]
              #:mapping-strategy [mapping-strategy 'group-to-rows]
              . keys)
  (expr-over-with-options/who 'over
                              (->col-expr 'over e)
                              (map ->key-expr keys)
                              (map ->key-expr (->keys order-by))
                              descending
                              nulls-last
                              (symbol->string mapping-strategy)))

(module+ internal
  (provide over))
