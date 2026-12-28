#lang racket/base

(require ffi/unsafe
         (only-in polars/private/expr-core _Expr-ptr _Expr-ptr/null)
         (only-in (submod polars/private/expr-core internal)
                  define-reasoned-expr define-unary-exprs)
         (only-in polars/private/name-maps remember-name-map!)
         (only-in polars/private/resource _str))

(define-unary-exprs expr-name-to-lowercase expr-name-to-uppercase)

(define-reasoned-expr (expr-name-prefix e prefix) (_fun _Expr-ptr _str -> _Expr-ptr/null))
(define-reasoned-expr (expr-name-suffix e suffix) (_fun _Expr-ptr _str -> _Expr-ptr/null))
(define-reasoned-expr (expr-name-replace e pattern value literal)
  (_fun _Expr-ptr _str _str _stdbool -> _Expr-ptr/null))
(define-reasoned-expr (expr-name-map e id) (_fun _Expr-ptr _uint64 -> _Expr-ptr/null))
(define-reasoned-expr (expr-name-map-fields e id) (_fun _Expr-ptr _uint64 -> _Expr-ptr/null))
(define-reasoned-expr (expr-named-as e like) (_fun _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define (expr-name-map-with/who who e rename)
  (expr-name-map/who who e (remember-name-map! rename)))

(define (expr-name-map-fields-with/who who e rename)
  (expr-name-map-fields/who who e (remember-name-map! rename)))

(module+ internal
  (provide expr-name-map-fields-with/who expr-name-map-with/who))
