#lang racket/base

(require ffi/unsafe
         (only-in polars/private/expr-core _Expr-ptr _Expr-ptr/null)
         (only-in (submod polars/private/expr-core internal)
                  define-reasoned-expr define-unary-exprs)
         (only-in polars/private/resource _str-list))

(define-reasoned-expr (expr-struct-field e names)
  (_fun _Expr-ptr _str-list -> _Expr-ptr/null))

(define-reasoned-expr (expr-struct-field-by-index e index)
  (_fun _Expr-ptr _int64 -> _Expr-ptr/null))

(define-reasoned-expr (expr-struct-rename-fields e names)
  (_fun _Expr-ptr _str-list -> _Expr-ptr/null))

(define-unary-exprs expr-struct-json-encode)

(module+ internal
  (provide expr-struct-field-by-index/who expr-struct-field/who expr-struct-json-encode/who
           expr-struct-rename-fields/who))
