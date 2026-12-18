#lang racket/base

(require (prefix-in base: (only-in racket/base list-tail))
         (only-in racket/contract/base
                  -> ->* ->i any/c contract-out flat-named-contract or/c rename-contract
                  unsupplied-arg?)
         (only-in polars/private/c-integer [size/c integer-size/c])
         (only-in polars/private/expr Expr-ptr? expr-drop-nulls expr-lit-i64)
         (submod polars/private/expr-list internal)
         (only-in polars/private/generic/expr-util
                  ->col-expr ->operand-expr col-expr/c define-column-op)
         (only-in polars/private/generic/nested-namespace
                  define-nested-namespace eval-elements slice-bounds))

(provide (contract-out
          [list-head (->* (col-expr/c) (list-length/c) Expr-ptr?)]
          [list-tail list-tail/c]
          [list-slice (->* (col-expr/c list-index/c) ((or/c #f list-length/c)) Expr-ptr?)]
          [list-drop-nulls (-> col-expr/c Expr-ptr?)]
          [list-eval (-> col-expr/c Expr-ptr? Expr-ptr?)]
          [list->array (-> col-expr/c size/c Expr-ptr?)]
          [element (-> Expr-ptr?)]))

(define-nested-namespace list)

(define size/c (flat-named-contract 'size/c integer-size/c))

(define (plain-list? x) (or (null? x) (pair? x)))

(define list-tail/c
  (rename-contract
   (->i ([x (or/c null? pair? col-expr/c)])
        ([n (x) (if (plain-list? x) exact-nonnegative-integer? list-length/c)])
        #:pre/desc (x n)
        (or (not (plain-list? x))
            (not (unsupplied-arg? n))
            "a list needs the number of elements to drop")
        [result (x) (if (plain-list? x) any/c Expr-ptr?)])
   'list-tail/c))

(define (element) (expr-element/who 'element))

(define-column-op (list-drop-nulls e) (eval-elements expr-list-eval/who who e expr-drop-nulls))

(define-column-op (list-eval e evaluation)
  (expr-list-eval/who who e evaluation))

(define-column-op (list-head e [n 5])
  (expr-list-slice/who who e (expr-lit-i64 0) (->operand-expr who n)))

(define (list-tail x [n 5])
  (if (plain-list? x)
      (base:list-tail x n)
      (expr-list-tail/who 'list-tail (->col-expr 'list-tail x) (->operand-expr 'list-tail n))))

(define-column-op (list-slice e offset [length #f])
  (define-values (from count) (slice-bounds who offset length))
  (expr-list-slice/who who e from count))

(define-column-op (list->array e width)
  (expr-list-to-array/who who e width))
