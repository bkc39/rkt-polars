#lang racket/base

(require ffi/unsafe
         (only-in polars/private/expr-core _Expr-ptr _Expr-ptr/null)
         (only-in (submod polars/private/expr-core internal)
                  define-reasoned-expr define-unary-exprs)
         (only-in polars/private/resource _str-list))

(define-reasoned-expr (expr-element)
  (_fun -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-eval e evaluation)
  (_fun _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-agg e evaluation)
  (_fun _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-unary-exprs expr-list-len expr-list-sum expr-list-mean expr-list-min expr-list-max
                    expr-list-median expr-list-arg-min expr-list-arg-max)

(define-reasoned-expr (expr-list-std e ddof)
  (_fun _Expr-ptr _uint8 -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-var e ddof)
  (_fun _Expr-ptr _uint8 -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-shift e n)
  (_fun _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-diff e n null-behavior)
  (_fun _Expr-ptr _int64 _uint8 -> _Expr-ptr/null))

(define-reasoned-expr (expr-list-item e allow-empty)
  (_fun _Expr-ptr _stdbool -> _Expr-ptr/null))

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

(define-reasoned-expr (expr-list-to-struct e names)
  (_fun _Expr-ptr _str-list -> _Expr-ptr/null))
