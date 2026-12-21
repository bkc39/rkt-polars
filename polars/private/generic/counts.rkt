#lang racket/base

(require (only-in racket/contract/base ->i contract-out or/c)
         (only-in polars/private/expr Expr-ptr? col lazyframe-drop lazyframe-select)
         (only-in (submod polars/private/expr internal)
                  expr-rle-id/who expr-rle/who expr-value-counts/who lazyframe-unnest/who)
         (only-in polars/private/foreign series-name)
         (only-in (submod polars/private/foreign internal) dataframe-column/who)
         (only-in polars/private/generic/clauses dataframe)
         (only-in polars/private/generic/core dataframe? series? wrap-series)
         (only-in polars/private/generic/expr-util ->col-expr col-expr/c)
         (only-in polars/private/generic/reshape collect-frame)
         (only-in polars/private/resource with-release)
         syntax/parse/define)

(provide
 (contract-out
  [value-counts
   (->i ([x (or/c series? col-expr/c)])
        (#:sort [sort boolean?]
         #:parallel [parallel boolean?]
         #:name [name (or/c #f string?)]
         #:normalize [normalize boolean?])
        [result (x) (if (series? x) dataframe? Expr-ptr?)])]
  [rle (->i ([x (or/c series? col-expr/c)])
            [result (x) (if (series? x) series? Expr-ptr?)])]
  [rle-id (->i ([x (or/c series? col-expr/c)])
               [result (x) (if (series? x) series? Expr-ptr?)])]))

(define (count-name name normalize)
  (cond
    [(and name (positive? (string-length name))) name]
    [normalize "proportion"]
    [else "count"]))

(define (value-counts x #:sort [sort #f] #:parallel [parallel #f] #:name [name #f]
                      #:normalize [normalize #f])
  (define who 'value-counts)
  (define (counts e)
    (expr-value-counts/who who e sort parallel (count-name name normalize) normalize))
  (cond
    [(series? x)
     (define column (series-name x))
     (collect-frame who (dataframe x)
                    (lambda (plan)
                      (with-release ([counted (lazyframe-select plan (list (counts (col column))))
                                              lazyframe-drop])
                        (lazyframe-unnest/who who counted (list (col column)) #f #f))))]
    [else (counts (->col-expr who x))]))

(define (series-result who s build)
  (define column (series-name s))
  (define frame
    (collect-frame who (dataframe s)
                   (lambda (plan) (lazyframe-select plan (list (build who (col column)))))))
  (wrap-series (dataframe-column/who who frame column)))

(define-syntax-parse-rule (define-run-op name:id entry:id)
  (define (name x)
    (if (series? x)
        (series-result 'name x entry)
        (entry 'name (->col-expr 'name x)))))

(define-run-op rle expr-rle/who)
(define-run-op rle-id expr-rle-id/who)
