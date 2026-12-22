#lang racket/base

(require (only-in racket/contract/base -> ->* contract-out flat-named-contract or/c)
         syntax/parse/define
         (only-in polars/private/c-integer int64-max int64/c nonnegative-int64/c)
         (only-in polars/private/expr Expr-ptr? expr-lit-i64 expr-n-unique expr-reverse)
         (only-in (submod polars/private/expr internal)
                  expr-bool-all/who expr-bool-any/who expr-element/who expr-unique/who)
         (only-in polars/private/expr-core ->expr/who)
         (only-in (submod polars/private/expr-core internal) lit-value/c)
         (only-in polars/private/generic/expr-util
                  ->operand-expr col-expr/c column-result/c column/c define-column-op)
         (for-syntax racket/base (only-in racket/syntax format-id)))

(provide define-nested-namespace eval-elements slice-bounds)

(define separator/c (flat-named-contract 'separator/c (or/c string? Expr-ptr?)))

(define (element-at get who e index)
  (get who e (expr-lit-i64 index) #t))

(define (agg-elements agg who e reduce)
  (agg who e (reduce (expr-element/who who))))

(define (eval-elements evaluate who e transform)
  (evaluate who e (transform (expr-element/who who))))

(define (slice-bounds who offset length)
  (define from (if (and (not length) (exact-integer? offset)) (max offset (- int64-max)) offset))
  (values (->operand-expr who from) (->operand-expr who (or length int64-max))))

(begin-for-syntax
  (define (prefixed prefix . formats)
    (for/list ([format (in-list formats)])
      (format-id prefix format prefix))))

(define-syntax-parse-rule (define-nested-namespace prefix:id
                            (~optional (~seq #:eval evaluate:expr))
                            (~optional (~seq #:eval-to-list evaluate-to-list:expr)))
  #:with who (datum->syntax #'prefix 'who)
  #:with (index/c length/c item/c)
  (prefixed #'prefix "~a-index/c" "~a-length/c" "~a-item/c")
  #:with (unary ...) (prefixed #'prefix "~a-len" "~a-sum" "~a-mean" "~a-min" "~a-max")
  #:with (unary/who ...)
  (prefixed #'prefix
            "expr-~a-len/who" "expr-~a-sum/who" "expr-~a-mean/who" "expr-~a-min/who"
            "expr-~a-max/who")
  #:with (n-unique first last get contains any all sort reverse unique join)
  (prefixed #'prefix
            "~a-n-unique" "~a-first" "~a-last" "~a-get" "~a-contains" "~a-any" "~a-all"
            "~a-sort" "~a-reverse" "~a-unique" "~a-join")
  #:with (agg/who eval/who get/who contains/who sort/who join/who)
  (prefixed #'prefix
            "expr-~a-agg/who" "expr-~a-eval/who" "expr-~a-get/who" "expr-~a-contains/who"
            "expr-~a-sort/who" "expr-~a-join/who")
  (begin
    (provide (contract-out
              [unary (-> column/c column-result/c)] ...
              [n-unique (-> column/c column-result/c)]
              [get (->* (column/c index/c) (#:null-on-oob boolean?) column-result/c)]
              [first (-> column/c column-result/c)]
              [last (-> column/c column-result/c)]
              [contains (->* (column/c item/c) (#:nulls-equal boolean?) column-result/c)]
              [any (->* (column/c) (#:ignore-nulls boolean?) column-result/c)]
              [all (->* (column/c) (#:ignore-nulls boolean?) column-result/c)]
              [sort (->* (column/c) (#:descending boolean? #:nulls-last boolean?) column-result/c)]
              [reverse (-> column/c column-result/c)]
              [unique (->* (column/c) (#:maintain-order boolean?) column-result/c)]
              [join (->* (column/c separator/c) (#:ignore-nulls boolean?) column-result/c)]))
    (define index/c (flat-named-contract 'index/c (or/c int64/c col-expr/c)))
    (define length/c (flat-named-contract 'length/c (or/c nonnegative-int64/c col-expr/c)))
    (define item/c (flat-named-contract 'item/c (or/c Expr-ptr? lit-value/c)))
    (define-column-op (unary e) (unary/who who e)) ...
    (define-column-op (n-unique e) (agg-elements agg/who who e expr-n-unique))
    (define-column-op (first e) (element-at get/who who e 0))
    (define-column-op (last e) (element-at get/who who e -1))
    (define-column-op (reverse e) (eval-elements (~? evaluate eval/who) who e expr-reverse))
    (define-column-op (get e index #:null-on-oob [null-on-oob #f])
      (get/who who e (->operand-expr who index) null-on-oob))
    (define-column-op (contains e item #:nulls-equal [nulls-equal #t])
      (contains/who who e (->expr/who who item) nulls-equal))
    (define-column-op (any e #:ignore-nulls [ignore-nulls #t])
      (agg-elements agg/who who e
                    (lambda (elements) (expr-bool-any/who who elements ignore-nulls))))
    (define-column-op (all e #:ignore-nulls [ignore-nulls #t])
      (agg-elements agg/who who e
                    (lambda (elements) (expr-bool-all/who who elements ignore-nulls))))
    (define-column-op (sort e #:descending [descending #f] #:nulls-last [nulls-last #f])
      (sort/who who e descending nulls-last))
    (define-column-op (unique e #:maintain-order [maintain-order #f])
      (eval-elements (~? evaluate-to-list eval/who) who e
                     (lambda (elements) (expr-unique/who who elements maintain-order))))
    (define-column-op (join e separator #:ignore-nulls [ignore-nulls #t])
      (join/who who e (->expr/who who separator) ignore-nulls))))
