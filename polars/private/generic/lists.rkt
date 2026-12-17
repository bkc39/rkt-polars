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
                  expr-all-true/who expr-any/who expr-element/who expr-list-agg/who
                  expr-list-contains/who expr-list-eval/who expr-list-get/who expr-list-join/who
                  expr-list-len/who expr-list-max/who expr-list-mean/who expr-list-min/who
                  expr-list-slice/who expr-list-sort/who expr-list-sum/who expr-list-tail/who
                  expr-unique/who)
         (only-in polars/private/expr-core ->expr/who)
         (only-in (submod polars/private/expr-core internal) lit-value/c)
         (only-in polars/private/generic/expr-util ->col-expr ->column-expr col-expr/c))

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

(define-syntax-parse-rule (define-list-unops [name:id build:expr] ...)
  (begin (define (name x) (build 'name (->col-expr 'name x))) ...))

(define-list-unops
  [list-len expr-list-len/who]
  [list-sum expr-list-sum/who]
  [list-mean expr-list-mean/who]
  [list-min expr-list-min/who]
  [list-max expr-list-max/who]
  [list-n-unique (agg-elements expr-n-unique)]
  [list-first (element-at 0)]
  [list-last (element-at -1)]
  [list-reverse (eval-elements expr-reverse)]
  [list-drop-nulls (eval-elements expr-drop-nulls)])

(define ((element-at index) who e)
  (expr-list-get/who who e (expr-lit-i64 index) #t))

(define ((agg-elements reduce) who e)
  (expr-list-agg/who who e (reduce (expr-element/who who))))

(define ((eval-elements transform) who e)
  (expr-list-eval/who who e (transform (expr-element/who who))))

(define (element) (expr-element/who 'element))

(define (list-eval x evaluation)
  (expr-list-eval/who 'list-eval (->col-expr 'list-eval x) evaluation))

(define (list-get x index #:null-on-oob [null-on-oob #f])
  (expr-list-get/who 'list-get (->col-expr 'list-get x) (->column-expr 'list-get index)
                     null-on-oob))

(define (list-head x [n 5])
  (expr-list-slice/who 'list-head (->col-expr 'list-head x) (expr-lit-i64 0)
                       (->column-expr 'list-head n)))

(define (list-tail x [n 5])
  (if (plain-list? x)
      (base:list-tail x n)
      (expr-list-tail/who 'list-tail (->col-expr 'list-tail x) (->column-expr 'list-tail n))))

(define (list-slice x offset [length #f])
  (expr-list-slice/who 'list-slice (->col-expr 'list-slice x) (->column-expr 'list-slice offset)
                       (->column-expr 'list-slice (or length int64-max))))

(define (list-contains x item #:nulls-equal [nulls-equal #t])
  (expr-list-contains/who 'list-contains (->col-expr 'list-contains x)
                          (->expr/who 'list-contains item) nulls-equal))

(define (list-any x #:ignore-nulls [ignore-nulls #t])
  (define (any e) (expr-any/who 'list-any e ignore-nulls))
  ((agg-elements any) 'list-any (->col-expr 'list-any x)))

(define (list-all x #:ignore-nulls [ignore-nulls #t])
  (define (all e) (expr-all-true/who 'list-all e ignore-nulls))
  ((agg-elements all) 'list-all (->col-expr 'list-all x)))

(define (list-sort x #:descending [descending #f] #:nulls-last [nulls-last #f])
  (expr-list-sort/who 'list-sort (->col-expr 'list-sort x) descending nulls-last))

(define (list-unique x #:maintain-order [maintain-order #f])
  (define (unique e) (expr-unique/who 'list-unique e maintain-order))
  ((eval-elements unique) 'list-unique (->col-expr 'list-unique x)))

(define (list-join x separator #:ignore-nulls [ignore-nulls #t])
  (expr-list-join/who 'list-join (->col-expr 'list-join x) (->expr/who 'list-join separator)
                      ignore-nulls))
