#lang racket/base

(require ffi/unsafe
         (only-in polars/private/expr-core
                  _Expr-ptr _Expr-ptr/null Expr-ptr? expr-all expr-drop selector?)
         (only-in (submod polars/private/expr-core internal) as-selector define-reasoned-expr)
         (only-in polars/private/resource _str _str-list with-release)
         syntax/parse/define
         (for-syntax racket/base (only-in racket/syntax format-id)))

(define-syntax-parse-rule (define-selector-entry (name:id formal:id ...) type:expr)
  #:with name/who (format-id #'name "~a/who" #'name)
  #:with selector/who (format-id #'name "~a-selector/who" #'name)
  (begin
    (define-reasoned-expr (name formal ...) type)
    (define (selector/who who formal ...)
      (as-selector (name/who who formal ...)))
    (module+ internal (provide selector/who))))

(define-selector-entry (selector-by-name names strict)
  (_fun _str-list _stdbool -> _Expr-ptr/null))
(define-selector-entry (selector-by-index indices strict)
  (_fun (indices : (_list i _int64)) (_size = (length indices)) _stdbool -> _Expr-ptr/null))
(define-selector-entry (selector-matches pattern) (_fun _str -> _Expr-ptr/null))
(define-selector-entry (selector-dtype-family family) (_fun _str -> _Expr-ptr/null))
(define-selector-entry (selector-list inner) (_fun _Expr-ptr/null -> _Expr-ptr/null))
(define-selector-entry (selector-array inner width)
  (_fun _Expr-ptr/null _int64 -> _Expr-ptr/null))
(define-selector-entry (selector-datetime units zones any-zone unset)
  (_fun _uint8 _str-list _stdbool _stdbool -> _Expr-ptr/null))
(define-selector-entry (selector-duration units) (_fun _uint8 -> _Expr-ptr/null))
(define-selector-entry (selector-combine op a b)
  (_fun _str _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define ((set-operation op) who a b)
  (selector-combine-selector/who who op a b))

(define selector-union/who (set-operation "union"))
(define selector-intersection/who (set-operation "intersection"))
(define selector-difference/who (set-operation "difference"))
(define selector-symmetric-difference/who (set-operation "symmetric-difference"))

(define (selector-complement/who who a)
  (with-release ([every (expr-all) expr-drop])
    (selector-difference/who who every a)))

(module+ internal
  (provide selector-complement/who selector-difference/who selector-intersection/who
           selector-symmetric-difference/who selector-union/who))
