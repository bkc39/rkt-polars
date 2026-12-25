#lang racket/base

(require (only-in racket/contract/base ->i cons/c contract-out flat-named-contract listof or/c)
         (only-in racket/match match)
         (only-in polars/private/expr Expr-ptr? expr-lit-series interpolation-method/c)
         (only-in (submod polars/private/expr internal) expr-coalesce/who expr-interpolate/who)
         (only-in polars/private/generic/core series?)
         (only-in polars/private/generic/expr-util
                  ->operand-expr column/c define-column-op series-or-expr/c)
         (only-in (submod polars/private/generic/nested internal)
                  expr-input/c expr-inputs/c inputs->exprs)
         (only-in polars/private/generic/operands series-through-expr))

(define series-inputs/c
  (flat-named-contract 'series-inputs/c (cons/c series? (listof (or/c series? expr-input/c)))))

(provide (contract-out
          [coalesce (->i () #:rest [inputs (or/c series-inputs/c expr-inputs/c)]
                         [result (inputs) (series-or-expr/c (car inputs) series?)])]
          [interpolate (->i ([x column/c]) (#:method [method interpolation-method/c])
                            [result (x) (series-or-expr/c x series?)])]))

(define (fallback->expr v)
  (if (series? v) (expr-lit-series v) (->operand-expr 'coalesce v)))

(define (coalesce . inputs)
  (match inputs
    [(cons (? series? s) fallbacks)
     (series-through-expr
      'coalesce s
      (lambda (e) (expr-coalesce/who 'coalesce (cons e (map fallback->expr fallbacks)))))]
    [_ (expr-coalesce/who 'coalesce (inputs->exprs 'coalesce inputs))]))

(define-column-op (interpolate e #:method [method 'linear])
  (expr-interpolate/who who e method))
