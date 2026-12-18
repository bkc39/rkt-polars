#lang racket/base

(require (only-in racket/contract/base flat-named-contract or/c)
         (only-in polars/private/c-integer int64-max int64/c nonnegative-int64/c)
         (only-in polars/private/expr Expr-ptr? expr-lit-i64)
         (only-in (submod polars/private/expr internal) expr-element/who)
         (only-in (submod polars/private/expr-core internal) lit-value/c)
         (only-in polars/private/generic/expr-util ->operand-expr col-expr/c))

(provide agg-elements element-at eval-elements index-contract item-contract
         length-contract separator/c slice-bounds)

(define (index-contract name)
  (flat-named-contract name (or/c int64/c col-expr/c)))

(define (length-contract name)
  (flat-named-contract name (or/c nonnegative-int64/c col-expr/c)))

(define (item-contract name)
  (flat-named-contract name (or/c Expr-ptr? lit-value/c)))

(define separator/c (flat-named-contract 'separator/c (or/c string? Expr-ptr?)))

(define (element-at get who e index)
  (get who e (expr-lit-i64 index) #t))

(define (agg-elements agg who e reduce)
  (agg who e (reduce (expr-element/who who))))

(define (eval-elements evaluate who e transform . flags)
  (apply evaluate who e (transform (expr-element/who who)) flags))

(define (slice-bounds who offset length)
  (define from (if (and (not length) (exact-integer? offset)) (max offset (- int64-max)) offset))
  (values (->operand-expr who from) (->operand-expr who (or length int64-max))))
