#lang racket/base

(require (only-in racket/contract/base -> contract-out flat-named-contract or/c)
         (only-in polars/private/expr-core Expr-ptr? lit/who)
         (only-in (submod polars/private/expr-core internal) expr-lit-scalar/who lit-value/c)
         (only-in polars/private/foreign series-drop)
         (only-in (submod polars/private/generic/core internal) series-of)
         (only-in polars/private/resource with-release))

(provide literal->expr/who
         literal-value/c
         (contract-out [lit (-> literal-value/c Expr-ptr?)]))

(define (nested-literal? v)
  (or (list? v) (vector? v) (and (hash? v) (immutable? v))))

(define nested-literal/c (flat-named-contract 'nested-literal/c nested-literal?))

(define literal-value/c
  (flat-named-contract 'literal-value/c (or/c lit-value/c nested-literal/c)))

(define (literal/who who v)
  (cond
    [(nested-literal? v)
     (with-release ([row (series-of who (list v) "literal" #f) series-drop])
       (expr-lit-scalar/who who row))]
    [else (lit/who who v)]))

(define (literal->expr/who who v)
  (if (Expr-ptr? v) v (literal/who who v)))

(define (lit v)
  (literal/who 'lit v))
