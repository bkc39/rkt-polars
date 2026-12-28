#lang racket/base

(require (only-in racket/contract/base
                  ->* ->i contract-out flat-named-contract listof or/c rename-contract)
         (only-in polars/private/expr ->key-expr Expr-ptr?)
         (only-in (submod polars/private/expr internal)
                  expr-rolling-index/who lazyframe-group-by-dynamic/who lazyframe-rolling/who
                  window-labels window-starts)
         (only-in polars/private/generic/core dataframe? lazyframe?)
         (only-in polars/private/generic/expr-util
                  ->keys closed-ends/c col-expr/c frame-only/c)
         (only-in polars/private/generic/reshape grouped grouped?))

(define frame/c (or/c dataframe? lazyframe?))

(define (duration? v)
  (and (string? v) (regexp-match? #px"^[+-]?(?:[0-9]+(?:ns|us|ms|mo|[smhdwqyi]))+$" v)))

(define (nonnegative-duration? v)
  (and (duration? v) (not (regexp-match? #rx"^-" v))))

(define (positive-duration? v)
  (and (nonnegative-duration? v) (regexp-match? #rx"[1-9]" v)))

(define duration/c (flat-named-contract 'duration/c duration?))
(define nonnegative-duration/c
  (flat-named-contract 'nonnegative-duration/c nonnegative-duration?))
(define positive-duration/c (flat-named-contract 'positive-duration/c positive-duration?))

(define group-keys/c (or/c col-expr/c (listof col-expr/c)))

(define group-by-dynamic/c
  (rename-contract
   (->* (frame/c col-expr/c #:every positive-duration/c)
        (#:period (or/c #f nonnegative-duration/c)
         #:offset (or/c #f duration/c)
         #:group-by group-keys/c
         #:closed closed-ends/c
         #:label (apply or/c window-labels)
         #:start-by (apply or/c window-starts)
         #:include-boundaries boolean?)
        grouped?)
   'group-by-dynamic/c))

(define rolling/c
  (rename-contract
   (->i ([x (or/c frame/c col-expr/c)]
         [index col-expr/c]
         #:period [period positive-duration/c])
        (#:offset [offset (or/c #f duration/c)]
         #:closed [closed closed-ends/c]
         #:group-by [group-by (x) (if (frame/c x) group-keys/c frame-only/c)])
        [result (x) (if (frame/c x) grouped? Expr-ptr?)])
   'rolling/c))

(provide positive-duration/c
         (contract-out [group-by-dynamic group-by-dynamic/c]
                       [rolling rolling/c]))

;; A zero length of time suits an index of integers too; "0i" suits no index of dates.
(define no-offset "0ns")

(define (group-by-dynamic frame index
                          #:every every
                          #:period [period #f]
                          #:offset [offset #f]
                          #:group-by [keys '()]
                          #:closed [closed 'left]
                          #:label [label 'left]
                          #:start-by [start-by 'window]
                          #:include-boundaries [include-boundaries #f])
  (define index-expr (->key-expr index))
  (define key-exprs (map ->key-expr (->keys keys)))
  (grouped frame
           (lambda (plan aggs)
             (lazyframe-group-by-dynamic/who 'group-by-dynamic plan index-expr key-exprs aggs
                                             every (or period every) (or offset no-offset)
                                             closed label start-by include-boundaries))))

(define (rolling x index
                 #:period period
                 #:offset [offset #f]
                 #:closed [closed 'right]
                 #:group-by [keys '()])
  (define index-expr (->key-expr index))
  (cond
    [(frame/c x)
     (define key-exprs (map ->key-expr (->keys keys)))
     (grouped x
              (lambda (plan aggs)
                (lazyframe-rolling/who 'rolling plan index-expr key-exprs aggs period offset
                                       closed)))]
    [else
     (expr-rolling-index/who 'rolling (->key-expr x) index-expr period offset closed)]))
