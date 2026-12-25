#lang racket/base

(require ffi/unsafe
         ffi/unsafe/alloc
         (only-in polars/private/expr-core _Expr-ptr _Expr-ptr/null define-compat expr-drop)
         (only-in (submod polars/private/expr-core internal) define-reasoned-expr)
         (only-in polars/private/resource _str _str/null)
         syntax/parse/define
         (for-syntax racket/base))

(define-syntax-parse-rule (define-skipping-row-wise-exprs name:id ...)
  (begin
    (define-reasoned-expr (name exprs ignore-nulls)
      (_fun (exprs : (_list i _Expr-ptr)) (_size = (length exprs)) _stdbool -> _Expr-ptr/null))
    ...))

(define-syntax-parse-rule (define-row-wise-exprs name:id ...)
  (begin
    (define-reasoned-expr (name exprs)
      (_fun (exprs : (_list i _Expr-ptr)) (_size = (length exprs)) -> _Expr-ptr/null))
    ...))

(define-skipping-row-wise-exprs expr-sum-horizontal expr-mean-horizontal)

(define-row-wise-exprs
  expr-min-horizontal expr-max-horizontal expr-any-horizontal expr-all-horizontal)

(define-reasoned-expr (expr-concat-str exprs separator ignore-nulls)
  (_fun (exprs : (_list i _Expr-ptr)) (_size = (length exprs)) _str _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-replace e old new)
  (_fun _Expr-ptr _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-reasoned-expr (expr-replace-strict e old new default return-dtype)
  (_fun _Expr-ptr _Expr-ptr _Expr-ptr _Expr-ptr/null _str/null -> _Expr-ptr/null))
