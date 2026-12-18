#lang racket/base

(require ffi/unsafe
         (only-in polars/private/expr-core _Expr-ptr _Expr-ptr/null)
         (only-in (submod polars/private/expr-core internal)
                  define-reasoned-expr define-unary-exprs))

(define-reasoned-expr (expr-element)
  (_fun -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-eval e evaluation)
  (_fun _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-agg e evaluation)
  (_fun _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-unary-exprs expr-list-len expr-list-sum expr-list-mean expr-list-min expr-list-max)

(define-reasoned-expr (expr-list-get e index null-on-oob)
  (_fun _Expr-ptr _Expr-ptr _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-slice e offset len)
  (_fun _Expr-ptr _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-tail e n)
  (_fun _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-contains e item nulls-equal)
  (_fun _Expr-ptr _Expr-ptr _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-sort e descending nulls-last)
  (_fun _Expr-ptr _stdbool _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-join e separator ignore-nulls)
  (_fun _Expr-ptr _Expr-ptr _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-to-array e width)
  (_fun _Expr-ptr _size -> _Expr-ptr/null))

(module+ internal
  (provide expr-element/who expr-list-agg/who expr-list-contains/who expr-list-eval/who
           expr-list-get/who expr-list-join/who expr-list-len/who expr-list-max/who
           expr-list-mean/who expr-list-min/who expr-list-slice/who expr-list-sort/who
           expr-list-sum/who expr-list-tail/who expr-list-to-array/who))
