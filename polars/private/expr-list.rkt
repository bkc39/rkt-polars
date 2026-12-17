#lang racket/base

(require ffi/unsafe
         syntax/parse/define
         (only-in polars/private/expr-core _Expr-ptr _Expr-ptr/null)
         (only-in (submod polars/private/expr-core internal) define-reasoned-expr))

(define-reasoned-expr (expr-element) #:who-variant expr-element/who
  (_fun -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-eval e evaluation) #:who-variant expr-list-eval/who
  (_fun _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-agg e evaluation) #:who-variant expr-list-agg/who
  (_fun _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-syntax-parse-rule (define-unary-exprs [name:id name/who:id] ...)
  (begin
    (define-reasoned-expr (name e) #:who-variant name/who
      (_fun _Expr-ptr -> _Expr-ptr/null)) ...))

(define-unary-exprs
  [expr-list-len expr-list-len/who]
  [expr-list-sum expr-list-sum/who]
  [expr-list-mean expr-list-mean/who]
  [expr-list-min expr-list-min/who]
  [expr-list-max expr-list-max/who])

(define-reasoned-expr (expr-list-get e index null-on-oob) #:who-variant expr-list-get/who
  (_fun _Expr-ptr _Expr-ptr _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-slice e offset len) #:who-variant expr-list-slice/who
  (_fun _Expr-ptr _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-tail e n) #:who-variant expr-list-tail/who
  (_fun _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-contains e item nulls-equal) #:who-variant expr-list-contains/who
  (_fun _Expr-ptr _Expr-ptr _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-sort e descending nulls-last) #:who-variant expr-list-sort/who
  (_fun _Expr-ptr _stdbool _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-join e separator ignore-nulls) #:who-variant expr-list-join/who
  (_fun _Expr-ptr _Expr-ptr _stdbool -> _Expr-ptr/null))

(module+ internal
  (provide expr-element/who expr-list-agg/who expr-list-contains/who expr-list-eval/who
           expr-list-get/who expr-list-join/who expr-list-len/who expr-list-max/who
           expr-list-mean/who expr-list-min/who expr-list-slice/who expr-list-sort/who
           expr-list-sum/who expr-list-tail/who))
