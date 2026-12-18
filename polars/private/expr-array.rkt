#lang racket/base

(require ffi/unsafe
         (only-in polars/private/expr-core _Expr-ptr _Expr-ptr/null)
         (only-in (submod polars/private/expr-core internal)
                  define-reasoned-expr define-unary-exprs))

(define-unary-exprs
  expr-arr-len expr-arr-sum expr-arr-mean expr-arr-min expr-arr-max expr-arr-to-list)

(define-reasoned-expr (expr-arr-get e index null-on-oob)
  (_fun _Expr-ptr _Expr-ptr _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-arr-slice e offset length as-array)
  (_fun _Expr-ptr _Expr-ptr _Expr-ptr _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-arr-tail e n as-array)
  (_fun _Expr-ptr _Expr-ptr _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-arr-contains e item nulls-equal)
  (_fun _Expr-ptr _Expr-ptr _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-arr-sort e descending nulls-last)
  (_fun _Expr-ptr _stdbool _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-arr-join e separator ignore-nulls)
  (_fun _Expr-ptr _Expr-ptr _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-arr-eval e evaluation as-list)
  (_fun _Expr-ptr _Expr-ptr _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-arr-agg e evaluation)
  (_fun _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(module+ internal
  (provide expr-arr-agg/who expr-arr-contains/who expr-arr-eval/who expr-arr-get/who
           expr-arr-join/who expr-arr-len/who expr-arr-max/who expr-arr-mean/who
           expr-arr-min/who expr-arr-slice/who expr-arr-sort/who expr-arr-sum/who
           expr-arr-tail/who expr-arr-to-list/who))
