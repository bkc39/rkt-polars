#lang racket/base

(require (only-in racket/contract/base ->i and/c contract-out flat-named-contract or/c)
         (only-in racket/match match)
         (only-in polars/private/expr Expr-ptr? expr-lit-series interpolation-method/c)
         (only-in (submod polars/private/expr internal) expr-coalesce/who expr-interpolate/who)
         (only-in polars/private/generic/core series?)
         (only-in polars/private/generic/expr-util
                  ->operand-expr column/c define-column-op expr-input/c expr-inputs/c inputs->exprs
                  series-or-expr/c spliced spliced/c)
         (only-in polars/private/generic/operands series-through-expr))

(define (series-first? inputs)
  (match (spliced inputs)
    [(cons (? series?) _) #t]
    [_ #f]))

(define series-inputs/c
  (flat-named-contract 'series-inputs/c
                       (and/c (spliced/c (or/c series? expr-input/c)) series-first?)))

(provide (contract-out
          [coalesce (->i () #:rest [inputs (or/c series-inputs/c expr-inputs/c)]
                         [result (inputs) (if (series-first? inputs) series? Expr-ptr?)])]
          [interpolate (->i ([x column/c]) (#:method [method interpolation-method/c])
                            [result (x) (series-or-expr/c x series?)])]))

(define (fallback->expr v)
  (if (series? v) (expr-lit-series v) (->operand-expr 'coalesce v)))

(define (coalesce . inputs)
  (match (spliced inputs)
    [(cons (? series? s) fallbacks)
     (series-through-expr
      'coalesce s
      (lambda (e) (expr-coalesce/who 'coalesce (cons e (map fallback->expr fallbacks)))))]
    [_ (expr-coalesce/who 'coalesce (inputs->exprs 'coalesce inputs))]))

(define-column-op (interpolate e #:method [method 'linear])
  (expr-interpolate/who who e method))
