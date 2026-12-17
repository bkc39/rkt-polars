#lang racket/base

(require (only-in racket/contract/base
                  -> ->* ->i and/c contract-out flat-named-contract listof not/c or/c)
         (only-in racket/list append*)
         (only-in polars/private/expr Expr-ptr?)
         (only-in (submod polars/private/expr-core internal) lit-value/c)
         (only-in polars/private/generic/core dataframe? lazyframe? series?)
         (only-in polars/private/generic/expr-util col-expr/c))

(provide (contract-out
          [explode
           (->i ([x (or/c dataframe? lazyframe? series? col-expr/c)])
                (#:empty-as-null [empty-as-null boolean?]
                 #:keep-nulls [keep-nulls boolean?])
                #:rest [columns (x) (columns/c x)]
                #:pre/desc (x columns)
                (if (frame? x)
                    (or (pair? columns) "a frame needs the columns to explode")
                    (or (null? columns) "a series or an expression takes no columns"))
                [result (x) (cond [(dataframe? x) dataframe?]
                                  [(lazyframe? x) lazyframe?]
                                  [(series? x) series?]
                                  [else Expr-ptr?])])]
          [unnest
           (->i ([x (or/c dataframe? lazyframe?)])
                (#:separator [separator (or/c #f string?)])
                #:rest [columns (x) (columns/c x)]
                [result (x) (if (dataframe? x) dataframe? lazyframe?)])]
          [implode
           (->i ([x (or/c series? col-expr/c)])
                (#:maintain-order [maintain-order boolean?])
                [result (x) (if (series? x) series? Expr-ptr?)])]
          [as-struct (->* () #:rest expr-inputs/c Expr-ptr?)]
          [concat-list (->* () #:rest expr-inputs/c Expr-ptr?)]))

(define (frame? x)
  (or (dataframe? x) (lazyframe? x)))

(define frame-column/c
  (flat-named-contract 'column-spec/c (or/c string? exact-nonnegative-integer? Expr-ptr?)))

(define plan-column/c
  (flat-named-contract 'column-spec/c (or/c string? Expr-ptr?)))

(define (columns/c x)
  (define spec/c (if (dataframe? x) frame-column/c plan-column/c))
  (listof (or/c spec/c (listof spec/c))))

(define expr-input/c
  (flat-named-contract 'expr-input/c (or/c string? Expr-ptr? (and/c lit-value/c (not/c symbol?)))))

(define (spliced inputs)
  (append* (for/list ([input (in-list inputs)]) (if (list? input) input (list input)))))

(define expr-inputs/c
  (and/c (listof (or/c expr-input/c (listof expr-input/c)))
         (flat-named-contract 'at-least-one-expr-input (lambda (inputs) (pair? (spliced inputs))))))

(define (explode x #:empty-as-null [empty-as-null #t] #:keep-nulls [keep-nulls #t] . columns)
  (error 'unimplemented))

(define (unnest x #:separator [separator #f] . columns)
  (error 'unimplemented))

(define (implode x #:maintain-order [maintain-order #t])
  (error 'unimplemented))

(define (as-struct . inputs)
  (error 'unimplemented))

(define (concat-list . inputs)
  (error 'unimplemented))
