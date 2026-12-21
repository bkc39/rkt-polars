#lang racket/base

(require ffi/unsafe
         (only-in polars/private/expr-core _Expr-ptr _Expr-ptr/null)
         (only-in (submod polars/private/expr-core internal)
                  define-reasoned-expr define-unary-exprs)
         (only-in polars/private/resource _str _str-list))

(define-reasoned-expr (expr-struct-field e names)
  (_fun _Expr-ptr _str-list -> _Expr-ptr/null))

(define-reasoned-expr (expr-struct-field-by-index e index)
  (_fun _Expr-ptr _int64 -> _Expr-ptr/null))

(define-reasoned-expr (expr-struct-rename-fields e names)
  (_fun _Expr-ptr _str-list -> _Expr-ptr/null))

(define-unary-exprs expr-struct-json-encode)

(define-reasoned-expr (expr-field names)
  (_fun _str-list -> _Expr-ptr/null))

(define-reasoned-expr (expr-struct-with-fields e fields)
  (_fun _Expr-ptr (fields : (_list i _Expr-ptr)) (_size = (length fields)) -> _Expr-ptr/null))

(define-reasoned-expr (expr-name-prefix-fields e prefix)
  (_fun _Expr-ptr _str -> _Expr-ptr/null))

(define-reasoned-expr (expr-name-suffix-fields e suffix)
  (_fun _Expr-ptr _str -> _Expr-ptr/null))
