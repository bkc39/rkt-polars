#lang racket/base

(require racket/contract/base
         (only-in polars/private/expr Expr-ptr? expr-all multi-column-expr?)
         (only-in (submod polars/private/expr-core internal)
                  column-spec/c expr-exclude/who unmixed-specs?))

(provide (contract-out
          [all (-> Expr-ptr?)]
          [exclude (->i ([e multi-column-expr?] [spec column-spec/c])
                        #:rest [more (listof column-spec/c)]
                        #:pre/desc (spec more) (unmixed-specs? (cons spec more))
                        [_ Expr-ptr?])]))

(define (all) (expr-all))

(define (exclude e spec . more)
  (expr-exclude/who 'exclude e (cons spec more)))

(module+ internal
  (provide all exclude))
