#lang racket/base

(require (only-in racket/contract/base
                  -> ->* ->i any/c contract-out flat-named-contract or/c rename-contract
                  unsupplied-arg?)
         (only-in polars/private/c-integer int64/c nonnegative-int64/c)
         (only-in polars/private/expr Expr-ptr?)
         (only-in (submod polars/private/expr-core internal) lit-value/c)
         (only-in polars/private/generic/expr-util col-expr/c))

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

(define (list-len x)
  (error 'unimplemented))

(define (list-sum x)
  (error 'unimplemented))

(define (list-mean x)
  (error 'unimplemented))

(define (list-min x)
  (error 'unimplemented))

(define (list-max x)
  (error 'unimplemented))

(define (list-n-unique x)
  (error 'unimplemented))

(define (list-get x index #:null-on-oob [null-on-oob #f])
  (error 'unimplemented))

(define (list-first x)
  (error 'unimplemented))

(define (list-last x)
  (error 'unimplemented))

(define (list-head x [n 5])
  (error 'unimplemented))

(define (list-tail x [n 5])
  (error 'unimplemented))

(define (list-slice x offset [length #f])
  (error 'unimplemented))

(define (list-contains x item #:nulls-equal [nulls-equal #t])
  (error 'unimplemented))

(define (list-any x #:ignore-nulls [ignore-nulls #t])
  (error 'unimplemented))

(define (list-all x #:ignore-nulls [ignore-nulls #t])
  (error 'unimplemented))

(define (list-sort x #:descending [descending #f] #:nulls-last [nulls-last #f])
  (error 'unimplemented))

(define (list-reverse x)
  (error 'unimplemented))

(define (list-unique x #:maintain-order [maintain-order #f])
  (error 'unimplemented))

(define (list-drop-nulls x)
  (error 'unimplemented))

(define (list-join x separator #:ignore-nulls [ignore-nulls #t])
  (error 'unimplemented))

(define (list-eval x evaluation)
  (error 'unimplemented))

(define (element)
  (error 'unimplemented))
