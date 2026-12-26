#lang racket/base

(require (only-in racket/contract/base ->* ->i contract-out)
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
  [sum-horizontal
   (->i () (#:ignore-nulls [ignore-nulls boolean?]) #:rest [inputs expr-inputs/c] [_ Expr-ptr?])]
  [mean-horizontal
   (->i () (#:ignore-nulls [ignore-nulls boolean?]) #:rest [inputs expr-inputs/c] [_ Expr-ptr?])]
  [min-horizontal (->* () #:rest expr-inputs/c Expr-ptr?)]
  [max-horizontal (->* () #:rest expr-inputs/c Expr-ptr?)]
  [any-horizontal (->* () #:rest expr-inputs/c Expr-ptr?)]
  [all-horizontal (->* () #:rest expr-inputs/c Expr-ptr?)]
  [concat-str
   (->i ()
        (#:separator [separator string?] #:ignore-nulls [ignore-nulls boolean?])
        #:rest [inputs expr-inputs/c]
        [_ Expr-ptr?])]))

(define-syntax-parse-rule (define-row-wise name:id entry:id)
  (define (name . inputs) (entry 'name (inputs->exprs 'name inputs))))

(define-row-wise min-horizontal expr-min-horizontal/who)
(define-row-wise max-horizontal expr-max-horizontal/who)
(define-row-wise any-horizontal expr-any-horizontal/who)
(define-row-wise all-horizontal expr-all-horizontal/who)

(define-syntax-parse-rule (define-skipping-row-wise name:id entry:id)
  (define (name #:ignore-nulls [ignore-nulls #t] . inputs)
    (entry 'name (inputs->exprs 'name inputs) ignore-nulls)))

(define-skipping-row-wise sum-horizontal expr-sum-horizontal/who)
(define-skipping-row-wise mean-horizontal expr-mean-horizontal/who)

(define (concat-str #:separator [separator ""] #:ignore-nulls [ignore-nulls #f] . inputs)
  (expr-concat-str/who 'concat-str (inputs->exprs 'concat-str inputs) separator ignore-nulls))
