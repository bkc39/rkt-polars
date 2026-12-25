#lang racket/base

(require (only-in racket/contract/base ->i contract-out or/c)
         (only-in polars/private/expr expr-all lazyframe-drop lazyframe-select)
         (only-in (submod polars/private/expr internal)
                  expr-mode/who expr-rle-id/who expr-rle/who expr-value-counts/who
                  lazyframe-unnest/who)
         (only-in polars/private/generic/clauses dataframe)
         (only-in polars/private/generic/core dataframe? series?)
         (only-in polars/private/generic/expr-util
                  col-expr/c column/c define-column-op series-or-expr/c)
         (only-in polars/private/generic/reshape collect-frame)
         (only-in polars/private/resource with-release))

(provide
 (contract-out
  [value-counts
   (->i ([x (or/c series? col-expr/c)])
        (#:sort [sort boolean?]
         #:parallel [parallel boolean?]
         #:name [name (or/c #f string?)]
         #:normalize [normalize boolean?])
        [result (x) (series-or-expr/c x dataframe?)])]
  [mode (->i ([x column/c]) (#:maintain-order [maintain-order boolean?])
             [result (x) (series-or-expr/c x series?)])]
  [rle (->i ([x (or/c series? col-expr/c)]) [result (x) (series-or-expr/c x series?)])]
  [rle-id (->i ([x (or/c series? col-expr/c)]) [result (x) (series-or-expr/c x series?)])]))

(define (count-name name normalize)
  (cond
    [(and name (positive? (string-length name))) name]
    [normalize "proportion"]
    [else "count"]))

(define (unnested-counts who s build)
  (collect-frame who (dataframe s)
                 (lambda (plan)
                   (with-release ([counted (lazyframe-select plan (list (build (expr-all))))
                                           lazyframe-drop])
                     (lazyframe-unnest/who who counted '() #t #f)))))

(define-column-op (value-counts e #:sort [sort #f] #:parallel [parallel #f] #:name [name #f]
                                #:normalize [normalize #f])
  #:series unnested-counts
  (expr-value-counts/who who e sort parallel (count-name name normalize) normalize))

(define-column-op (mode e #:maintain-order [maintain-order #f])
  (expr-mode/who who e maintain-order))

(define-column-op (rle e)
  (expr-rle/who who e))

(define-column-op (rle-id e)
  (expr-rle-id/who who e))
