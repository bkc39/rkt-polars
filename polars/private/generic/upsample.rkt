#lang racket/base

(require (only-in racket/contract/base
                  ->i contract-out flat-contract-predicate flat-named-contract listof or/c
                  rename-contract)
         (only-in (submod polars/private/foreign internal) dataframe-upsample/who)
         (only-in polars/private/generic/core dataframe? wrap-dataframe)
         (only-in polars/private/generic/dynamic-groups positive-duration/c)
         (only-in polars/private/generic/expr-util ->keys)
         (only-in polars/private/resource utf-8-name->string utf-8-name/c))

(define utf-8-name? (flat-contract-predicate utf-8-name/c))

(define (group-names/c index)
  (define name (utf-8-name->string index))
  (define (other-name? v)
    (and (utf-8-name? v) (not (equal? (utf-8-name->string v) name))))
  (define other-name/c (flat-named-contract `(and/c utf-8-name/c (not/c ,name)) other-name?))
  (or/c other-name/c (listof other-name/c)))

(define upsample/c
  (rename-contract
   (->i ([frame dataframe?]
         [index utf-8-name/c]
         #:every [every positive-duration/c])
        (#:group-by [group-by (index) (group-names/c index)]
         #:maintain-order [maintain-order boolean?])
        [result dataframe?])
   'upsample/c))

(provide (contract-out [upsample upsample/c]))

(define (upsample frame index
                  #:every every
                  #:group-by [names '()]
                  #:maintain-order [maintain-order #f])
  (wrap-dataframe
   (dataframe-upsample/who 'upsample frame (utf-8-name->string index) every
                           (map utf-8-name->string (->keys names)) maintain-order)))
