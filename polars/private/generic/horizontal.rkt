#lang racket/base

(require (only-in racket/contract/base ->* contract-out)
         (only-in polars/private/expr Expr-ptr?)
         (only-in (submod polars/private/expr internal)
                  expr-all-horizontal/who expr-any-horizontal/who expr-concat-str/who
                  expr-max-horizontal/who expr-mean-horizontal/who expr-min-horizontal/who
                  expr-sum-horizontal/who)
         (only-in polars/private/generic/expr-util expr-inputs/c inputs->exprs)
         syntax/parse/define
         (for-syntax racket/base))

(provide
 (contract-out
  [sum-horizontal (->* () (#:ignore-nulls boolean?) #:rest expr-inputs/c Expr-ptr?)]
  [mean-horizontal (->* () (#:ignore-nulls boolean?) #:rest expr-inputs/c Expr-ptr?)]
  [min-horizontal (->* () #:rest expr-inputs/c Expr-ptr?)]
  [max-horizontal (->* () #:rest expr-inputs/c Expr-ptr?)]
  [any-horizontal (->* () #:rest expr-inputs/c Expr-ptr?)]
  [all-horizontal (->* () #:rest expr-inputs/c Expr-ptr?)]
  [concat-str (->* () (#:separator string? #:ignore-nulls boolean?) #:rest expr-inputs/c
                   Expr-ptr?)]))

(define-syntax-parse-rule (define-row-wise name:id entry:id)
  (define (name . inputs) (entry 'name (inputs->exprs 'name inputs))))

(define-row-wise min-horizontal expr-min-horizontal/who)
(define-row-wise max-horizontal expr-max-horizontal/who)
(define-row-wise any-horizontal expr-any-horizontal/who)
(define-row-wise all-horizontal expr-all-horizontal/who)

(define (sum-horizontal #:ignore-nulls [ignore-nulls #t] . inputs)
  (expr-sum-horizontal/who 'sum-horizontal (inputs->exprs 'sum-horizontal inputs) ignore-nulls))

(define (mean-horizontal #:ignore-nulls [ignore-nulls #t] . inputs)
  (expr-mean-horizontal/who 'mean-horizontal (inputs->exprs 'mean-horizontal inputs) ignore-nulls))

(define (concat-str #:separator [separator ""] #:ignore-nulls [ignore-nulls #f] . inputs)
  (expr-concat-str/who 'concat-str (inputs->exprs 'concat-str inputs) separator ignore-nulls))
