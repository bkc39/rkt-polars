#lang racket/base

(require (prefix-in base: (only-in racket/base list-tail))
         syntax/parse/define
         (only-in racket/contract/base
                  -> ->* ->i any/c contract-out flat-named-contract or/c rename-contract
                  unsupplied-arg?)
         (only-in polars/private/c-integer int64-max int64/c nonnegative-int64/c)
         (only-in polars/private/expr
                  Expr-ptr? expr-drop-nulls expr-lit-i64 expr-n-unique expr-reverse)
         (only-in (submod polars/private/expr internal)
                  expr-bool-all/who expr-bool-any/who expr-element/who expr-list-agg/who
                  expr-list-contains/who expr-list-eval/who expr-list-get/who expr-list-join/who
                  expr-list-len/who expr-list-max/who expr-list-mean/who expr-list-min/who
                  expr-list-slice/who expr-list-sort/who expr-list-sum/who expr-list-tail/who
                  expr-unique/who)
         (only-in polars/private/expr-core ->expr/who)
         (only-in (submod polars/private/expr-core internal) lit-value/c)
         (only-in polars/private/generic/expr-util ->col-expr ->operand-expr col-expr/c)
         (for-syntax racket/base))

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
          [element (-> Expr-ptr?)]))

(define list-index/c (flat-named-contract 'list-index/c (or/c int64/c col-expr/c)))

(define list-length/c
  (flat-named-contract 'list-length/c (or/c nonnegative-int64/c col-expr/c)))

(define list-item/c (flat-named-contract 'list-item/c (or/c Expr-ptr? lit-value/c)))

(define separator/c (flat-named-contract 'separator/c (or/c string? Expr-ptr?)))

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

(define-syntax-parse-rule (define-list-op (name:id e:id . options) body:expr ...+)
  #:with who (datum->syntax #'name 'who)
  (define (name x . options)
    (let ([who 'name] [e (->col-expr 'name x)])
      body ...)))

(define (element) (expr-element/who 'element))

(define (element-at who e index)
  (expr-list-get/who who e (expr-lit-i64 index) #t))

(define (agg-elements who e reduce)
  (expr-list-agg/who who e (reduce (expr-element/who who))))

(define (eval-elements who e transform)
  (expr-list-eval/who who e (transform (expr-element/who who))))

(define-list-op (list-len e) (expr-list-len/who who e))
(define-list-op (list-sum e) (expr-list-sum/who who e))
(define-list-op (list-mean e) (expr-list-mean/who who e))
(define-list-op (list-min e) (expr-list-min/who who e))
(define-list-op (list-max e) (expr-list-max/who who e))
(define-list-op (list-n-unique e) (agg-elements who e expr-n-unique))
(define-list-op (list-first e) (element-at who e 0))
(define-list-op (list-last e) (element-at who e -1))
(define-list-op (list-reverse e) (eval-elements who e expr-reverse))
(define-list-op (list-drop-nulls e) (eval-elements who e expr-drop-nulls))

(define-list-op (list-eval e evaluation)
  (expr-list-eval/who who e evaluation))

(define-list-op (list-get e index #:null-on-oob [null-on-oob #f])
  (expr-list-get/who who e (->operand-expr who index) null-on-oob))

(define-list-op (list-head e [n 5])
  (expr-list-slice/who who e (expr-lit-i64 0) (->operand-expr who n)))

(define (list-tail x [n 5])
  (if (plain-list? x)
      (base:list-tail x n)
      (expr-list-tail/who 'list-tail (->col-expr 'list-tail x) (->operand-expr 'list-tail n))))

(define-list-op (list-slice e offset [length #f])
  (define from (if (and (not length) (exact-integer? offset)) (max offset (- int64-max)) offset))
  (expr-list-slice/who who e (->operand-expr who from)
                       (->operand-expr who (or length int64-max))))

(define-list-op (list-contains e item #:nulls-equal [nulls-equal #t])
  (expr-list-contains/who who e (->expr/who who item) nulls-equal))

(define-list-op (list-any e #:ignore-nulls [ignore-nulls #t])
  (agg-elements who e (lambda (elements) (expr-bool-any/who who elements ignore-nulls))))

(define-list-op (list-all e #:ignore-nulls [ignore-nulls #t])
  (agg-elements who e (lambda (elements) (expr-bool-all/who who elements ignore-nulls))))

(define-list-op (list-sort e #:descending [descending #f] #:nulls-last [nulls-last #f])
  (expr-list-sort/who who e descending nulls-last))

(define-list-op (list-unique e #:maintain-order [maintain-order #f])
  (eval-elements who e (lambda (elements) (expr-unique/who who elements maintain-order))))

(define-list-op (list-join e separator #:ignore-nulls [ignore-nulls #t])
  (expr-list-join/who who e (->expr/who who separator) ignore-nulls))
