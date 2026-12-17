#lang racket/base

(require (only-in racket/contract/base
                  -> ->* ->i and/c contract-out flat-named-contract listof not/c or/c
                  unsupplied-arg?)
         (only-in polars/private/expr Expr-ptr? col)
         (only-in (submod polars/private/expr internal)
                  expr-as-struct/who expr-concat-list/who expr-explode/who expr-implode/who
                  lazyframe-explode/who lazyframe-unnest/who)
         (only-in polars/private/expr-core ->expr/who)
         (only-in (submod polars/private/expr-core internal) lit-value/c)
         (only-in (submod polars/private/foreign internal) series-explode/who series-implode/who)
         (only-in polars/private/generic/core
                  dataframe? frame? lazyframe? series? wrap-lazyframe wrap-series)
         (only-in polars/private/generic/expr-util ->col-expr col-expr/c spliced)
         (only-in polars/private/generic/reshape collect-frame specs->exprs))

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
                #:pre/desc (x maintain-order)
                (or (not (series? x))
                    (unsupplied-arg? maintain-order)
                    "a series takes no #:maintain-order")
                [result (x) (if (series? x) series? Expr-ptr?)])]
          [as-struct (->* () #:rest expr-inputs/c Expr-ptr?)]
          [concat-list (->* () #:rest expr-inputs/c Expr-ptr?)]))

(define dataframe-column/c
  (flat-named-contract 'dataframe-column/c (or/c string? exact-nonnegative-integer? Expr-ptr?)))

(define lazyframe-column/c
  (flat-named-contract 'lazyframe-column/c (or/c string? Expr-ptr?)))

(define (columns/c x)
  (define column/c (if (dataframe? x) dataframe-column/c lazyframe-column/c))
  (listof (or/c column/c (listof column/c))))

(define expr-input/c
  (flat-named-contract 'expr-input/c (or/c string? Expr-ptr? (and/c lit-value/c (not/c symbol?)))))

(define expr-inputs/c
  (and/c (listof (or/c expr-input/c (listof expr-input/c)))
         (flat-named-contract 'at-least-one-expr-input (lambda (inputs) (pair? (spliced inputs))))))

(define (inputs->exprs who inputs)
  (map (lambda (input) (if (string? input) (col input) (->expr/who who input)))
       (spliced inputs)))

(define (extend-frame who x extend)
  (if (dataframe? x) (collect-frame who x extend) (wrap-lazyframe (extend x))))

(define (explode x #:empty-as-null [empty-as-null #t] #:keep-nulls [keep-nulls #t] . columns)
  (cond
    [(frame? x)
     (extend-frame 'explode x
                   (lambda (plan)
                     (lazyframe-explode/who 'explode plan (specs->exprs 'explode x columns)
                                            empty-as-null keep-nulls)))]
    [(series? x) (wrap-series (series-explode/who 'explode x empty-as-null keep-nulls))]
    [else (expr-explode/who 'explode (->col-expr 'explode x) empty-as-null keep-nulls)]))

(define (unnest x #:separator [separator #f] . columns)
  (extend-frame 'unnest x
                (lambda (plan)
                  (lazyframe-unnest/who 'unnest plan (specs->exprs 'unnest x columns)
                                        (null? columns) separator))))

(define (implode x #:maintain-order [maintain-order #t])
  (if (series? x)
      (wrap-series (series-implode/who 'implode x))
      (expr-implode/who 'implode (->col-expr 'implode x) maintain-order)))

(define (as-struct . inputs)
  (expr-as-struct/who 'as-struct (inputs->exprs 'as-struct inputs)))

(define (concat-list . inputs)
  (expr-concat-list/who 'concat-list (inputs->exprs 'concat-list inputs)))
