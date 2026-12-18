#lang racket/base

(require (prefix-in base: (only-in racket/base list-tail))
         (only-in racket/contract/base
                  -> ->* ->i any/c contract-out flat-named-contract or/c rename-contract
                  unsupplied-arg?)
         (only-in polars/private/c-integer size/c)
         (only-in polars/private/expr
                  Expr-ptr? expr-drop-nulls expr-lit-i64 expr-n-unique expr-reverse)
         (only-in (submod polars/private/expr internal)
                  expr-bool-all/who expr-bool-any/who expr-element/who expr-list-agg/who
                  expr-list-contains/who expr-list-eval/who expr-list-get/who expr-list-join/who
                  expr-list-len/who expr-list-max/who expr-list-mean/who expr-list-min/who
                  expr-list-slice/who expr-list-sort/who expr-list-sum/who expr-list-tail/who
                  expr-list-to-array/who expr-unique/who)
         (only-in polars/private/expr-core ->expr/who)
         (only-in polars/private/generic/expr-util
                  ->col-expr ->operand-expr col-expr/c define-column-op)
         (only-in polars/private/generic/nested-args
                  agg-elements element-at eval-elements index-contract item-contract
                  length-contract separator/c slice-bounds))

(provide (contract-out
          [list-len (-> col-expr/c Expr-ptr?)]
          [list-sum (-> col-expr/c Expr-ptr?)]
          [list-mean (-> col-expr/c Expr-ptr?)]
          [list-min (-> col-expr/c Expr-ptr?)]
          [list-max (-> col-expr/c Expr-ptr?)]
          [list-n-unique (-> col-expr/c Expr-ptr?)]
          [list-get (->* (col-expr/c list-index/c) (#:null-on-oob boolean?) Expr-ptr?)]
          [list-first (-> col-expr/c Expr-ptr?)]
          [list-last (-> col-expr/c Expr-ptr?)]
          [list-head (->* (col-expr/c) (list-length/c) Expr-ptr?)]
          [list-tail list-tail/c]
          [list-slice (->* (col-expr/c list-index/c) ((or/c #f list-length/c)) Expr-ptr?)]
          [list-contains (->* (col-expr/c list-item/c) (#:nulls-equal boolean?) Expr-ptr?)]
          [list-any (->* (col-expr/c) (#:ignore-nulls boolean?) Expr-ptr?)]
          [list-all (->* (col-expr/c) (#:ignore-nulls boolean?) Expr-ptr?)]
          [list-sort (->* (col-expr/c) (#:descending boolean? #:nulls-last boolean?) Expr-ptr?)]
          [list-reverse (-> col-expr/c Expr-ptr?)]
          [list-unique (->* (col-expr/c) (#:maintain-order boolean?) Expr-ptr?)]
          [list-drop-nulls (-> col-expr/c Expr-ptr?)]
          [list-join (->* (col-expr/c separator/c) (#:ignore-nulls boolean?) Expr-ptr?)]
          [list-eval (-> col-expr/c Expr-ptr? Expr-ptr?)]
          [list->array (-> col-expr/c width/c Expr-ptr?)]
          [element (-> Expr-ptr?)]))

(define list-index/c (index-contract 'list-index/c))

(define list-length/c (length-contract 'list-length/c))

(define list-item/c (item-contract 'list-item/c))

(define width/c (flat-named-contract 'size/c size/c))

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

(define-column-op (list-len e) (expr-list-len/who who e))
(define-column-op (list-sum e) (expr-list-sum/who who e))
(define-column-op (list-mean e) (expr-list-mean/who who e))
(define-column-op (list-min e) (expr-list-min/who who e))
(define-column-op (list-max e) (expr-list-max/who who e))
(define-column-op (list-n-unique e) (agg-elements expr-list-agg/who who e expr-n-unique))
(define-column-op (list-first e) (element-at expr-list-get/who who e 0))
(define-column-op (list-last e) (element-at expr-list-get/who who e -1))
(define-column-op (list-reverse e) (eval-elements expr-list-eval/who who e expr-reverse))
(define-column-op (list-drop-nulls e) (eval-elements expr-list-eval/who who e expr-drop-nulls))

(define-column-op (list-eval e evaluation)
  (expr-list-eval/who who e evaluation))

(define-column-op (list-get e index #:null-on-oob [null-on-oob #f])
  (expr-list-get/who who e (->operand-expr who index) null-on-oob))

(define-column-op (list-head e [n 5])
  (expr-list-slice/who who e (expr-lit-i64 0) (->operand-expr who n)))

(define (list-tail x [n 5])
  (if (plain-list? x)
      (base:list-tail x n)
      (expr-list-tail/who 'list-tail (->col-expr 'list-tail x) (->operand-expr 'list-tail n))))

(define-column-op (list-slice e offset [length #f])
  (define-values (from count) (slice-bounds who offset length))
  (expr-list-slice/who who e from count))

(define-column-op (list-contains e item #:nulls-equal [nulls-equal #t])
  (expr-list-contains/who who e (->expr/who who item) nulls-equal))

(define-column-op (list-any e #:ignore-nulls [ignore-nulls #t])
  (agg-elements expr-list-agg/who who e
                (lambda (elements) (expr-bool-any/who who elements ignore-nulls))))

(define-column-op (list-all e #:ignore-nulls [ignore-nulls #t])
  (agg-elements expr-list-agg/who who e
                (lambda (elements) (expr-bool-all/who who elements ignore-nulls))))

(define-column-op (list-sort e #:descending [descending #f] #:nulls-last [nulls-last #f])
  (expr-list-sort/who who e descending nulls-last))

(define-column-op (list-unique e #:maintain-order [maintain-order #f])
  (eval-elements expr-list-eval/who who e
                 (lambda (elements) (expr-unique/who who elements maintain-order))))

(define-column-op (list-join e separator #:ignore-nulls [ignore-nulls #t])
  (expr-list-join/who who e (->expr/who who separator) ignore-nulls))

(define-column-op (list->array e width)
  (expr-list-to-array/who who e width))
