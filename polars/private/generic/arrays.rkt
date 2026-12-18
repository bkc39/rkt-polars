#lang racket/base

(require (only-in racket/contract/base ->* ->i -> contract-out or/c unsupplied-arg?)
         (only-in polars/private/expr Expr-ptr? expr-lit-i64 expr-n-unique expr-reverse)
         (only-in (submod polars/private/expr internal)
                  expr-arr-agg/who expr-arr-contains/who expr-arr-eval/who expr-arr-get/who
                  expr-arr-join/who expr-arr-len/who expr-arr-max/who expr-arr-mean/who
                  expr-arr-min/who expr-arr-slice/who expr-arr-sort/who expr-arr-sum/who
                  expr-arr-tail/who expr-arr-to-list/who expr-bool-all/who expr-bool-any/who
                  expr-unique/who)
         (only-in polars/private/expr-core ->expr/who)
         (only-in polars/private/generic/expr-util ->operand-expr col-expr/c define-column-op)
         (only-in polars/private/generic/nested-args
                  agg-elements element-at eval-elements index-contract item-contract
                  length-contract separator/c slice-bounds))

(provide (contract-out
          [arr-len (-> col-expr/c Expr-ptr?)]
          [arr-sum (-> col-expr/c Expr-ptr?)]
          [arr-mean (-> col-expr/c Expr-ptr?)]
          [arr-min (-> col-expr/c Expr-ptr?)]
          [arr-max (-> col-expr/c Expr-ptr?)]
          [arr-n-unique (-> col-expr/c Expr-ptr?)]
          [arr-get (->* (col-expr/c arr-index/c) (#:null-on-oob boolean?) Expr-ptr?)]
          [arr-first (-> col-expr/c Expr-ptr?)]
          [arr-last (-> col-expr/c Expr-ptr?)]
          [arr-head arr-count/c]
          [arr-tail arr-count/c]
          [arr-slice arr-slice/c]
          [arr-contains (->* (col-expr/c arr-item/c) (#:nulls-equal boolean?) Expr-ptr?)]
          [arr-any (->* (col-expr/c) (#:ignore-nulls boolean?) Expr-ptr?)]
          [arr-all (->* (col-expr/c) (#:ignore-nulls boolean?) Expr-ptr?)]
          [arr-sort (->* (col-expr/c) (#:descending boolean? #:nulls-last boolean?) Expr-ptr?)]
          [arr-reverse (-> col-expr/c Expr-ptr?)]
          [arr-unique (->* (col-expr/c) (#:maintain-order boolean?) Expr-ptr?)]
          [arr-join (->* (col-expr/c separator/c) (#:ignore-nulls boolean?) Expr-ptr?)]
          [arr-eval (->* (col-expr/c Expr-ptr?) (#:as-list boolean?) Expr-ptr?)]
          [arr->list (-> col-expr/c Expr-ptr?)]))

(define arr-index/c (index-contract 'arr-index/c))

(define arr-length/c (length-contract 'arr-length/c))

(define arr-item/c (item-contract 'arr-item/c))

(define (literal-counts as-array . counts)
  (or (not (eq? as-array #t))
      (for/and ([count (in-list counts)])
        (or (unsupplied-arg? count) (not count) (exact-integer? count)))
      "#:as-array needs a literal offset and length"))

(define arr-count/c
  (->i ([x col-expr/c])
       ([n arr-length/c] #:as-array [as-array boolean?])
       #:pre/desc (n as-array) (literal-counts as-array n)
       [result Expr-ptr?]))

(define arr-slice/c
  (->i ([x col-expr/c] [offset arr-index/c])
       ([length (or/c #f arr-length/c)] #:as-array [as-array boolean?])
       #:pre/desc (offset length as-array) (literal-counts as-array offset length)
       [result Expr-ptr?]))

(define-column-op (arr-len e) (expr-arr-len/who who e))
(define-column-op (arr-sum e) (expr-arr-sum/who who e))
(define-column-op (arr-mean e) (expr-arr-mean/who who e))
(define-column-op (arr-min e) (expr-arr-min/who who e))
(define-column-op (arr-max e) (expr-arr-max/who who e))
(define-column-op (arr->list e) (expr-arr-to-list/who who e))
(define-column-op (arr-n-unique e) (agg-elements expr-arr-agg/who who e expr-n-unique))
(define-column-op (arr-first e) (element-at expr-arr-get/who who e 0))
(define-column-op (arr-last e) (element-at expr-arr-get/who who e -1))
(define-column-op (arr-reverse e) (eval-elements expr-arr-eval/who who e expr-reverse #f))

(define-column-op (arr-get e index #:null-on-oob [null-on-oob #f])
  (expr-arr-get/who who e (->operand-expr who index) null-on-oob))

(define-column-op (arr-head e [n 5] #:as-array [as-array #f])
  (expr-arr-slice/who who e (expr-lit-i64 0) (->operand-expr who n) as-array))

(define-column-op (arr-tail e [n 5] #:as-array [as-array #f])
  (expr-arr-tail/who who e (->operand-expr who n) as-array))

(define-column-op (arr-slice e offset [length #f] #:as-array [as-array #f])
  (define-values (from count) (slice-bounds who offset length))
  (expr-arr-slice/who who e from count as-array))

(define-column-op (arr-contains e item #:nulls-equal [nulls-equal #t])
  (expr-arr-contains/who who e (->expr/who who item) nulls-equal))

(define-column-op (arr-any e #:ignore-nulls [ignore-nulls #t])
  (agg-elements expr-arr-agg/who who e
                (lambda (elements) (expr-bool-any/who who elements ignore-nulls))))

(define-column-op (arr-all e #:ignore-nulls [ignore-nulls #t])
  (agg-elements expr-arr-agg/who who e
                (lambda (elements) (expr-bool-all/who who elements ignore-nulls))))

(define-column-op (arr-sort e #:descending [descending #f] #:nulls-last [nulls-last #f])
  (expr-arr-sort/who who e descending nulls-last))

(define-column-op (arr-unique e #:maintain-order [maintain-order #f])
  (eval-elements expr-arr-eval/who who e
                 (lambda (elements) (expr-unique/who who elements maintain-order))
                 #t))

(define-column-op (arr-join e separator #:ignore-nulls [ignore-nulls #t])
  (expr-arr-join/who who e (->expr/who who separator) ignore-nulls))

(define-column-op (arr-eval e evaluation #:as-list [as-list #f])
  (expr-arr-eval/who who e evaluation as-list))
