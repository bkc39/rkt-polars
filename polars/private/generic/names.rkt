#lang racket/base

(require (only-in racket/contract/base -> ->i contract-out)
         (only-in polars/private/column-pattern column-pattern/c)
         (only-in (submod polars/private/column-pattern internal) regexp->rust)
         (only-in polars/private/expr Expr-ptr? expr-name-keep)
         (submod polars/private/expr-names internal)
         (only-in polars/private/generic/expr-util ->col-expr col-expr/c)
         syntax/parse/define)

(define rename/c (-> string? string?))

(provide (contract-out
          [name-keep (-> col-expr/c Expr-ptr?)]
          [name-prefix (-> col-expr/c string? Expr-ptr?)]
          [name-suffix (-> col-expr/c string? Expr-ptr?)]
          [name-to-lowercase (-> col-expr/c Expr-ptr?)]
          [name-to-uppercase (-> col-expr/c Expr-ptr?)]
          [name-replace (->i ([x col-expr/c] [pattern column-pattern/c] [value string?])
                             (#:literal [literal boolean?])
                             #:pre/desc (pattern literal)
                             (or (not (and (regexp? pattern) (eq? literal #t)))
                                 "a regexp cannot be read literally")
                             [_ Expr-ptr?])]
          [name-map (-> col-expr/c rename/c Expr-ptr?)]
          [name-map-fields (-> col-expr/c rename/c Expr-ptr?)]))

(define-syntax-parse-rule (define-renaming (name:id arg:id ...) entry:expr)
  (define (name x arg ...)
    (entry 'name (->col-expr 'name x) arg ...)))

(define (name-keep x)
  (expr-name-keep (->col-expr 'name-keep x)))

(define-renaming (name-prefix prefix) expr-name-prefix/who)
(define-renaming (name-suffix suffix) expr-name-suffix/who)
(define-renaming (name-to-lowercase) expr-name-to-lowercase/who)
(define-renaming (name-to-uppercase) expr-name-to-uppercase/who)
(define-renaming (name-map rename) expr-name-map-with/who)
(define-renaming (name-map-fields rename) expr-name-map-fields-with/who)

(define (name-replace x pattern value #:literal [literal #f])
  (define rust-pattern (if (regexp? pattern) (regexp->rust pattern) pattern))
  (expr-name-replace/who 'name-replace (->col-expr 'name-replace x) rust-pattern value literal))
