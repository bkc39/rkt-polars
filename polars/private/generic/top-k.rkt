#lang racket/base

(require (for-syntax racket/base
                     (only-in syntax/parse expr id))
         (only-in racket/contract/base ->i contract-out or/c rename-contract unsupplied-arg?)
         (only-in syntax/parse/define define-syntax-parse-rule)
         (only-in polars/private/c-integer uint32/c)
         (only-in polars/private/expr
                  Expr-ptr? lazyframe-drop lazyframe-head)
         (only-in (submod polars/private/expr internal) expr-bottom-k/who expr-top-k/who
                  lazyframe-sort-by/who)
         (only-in polars/private/foreign sort-flags-mismatch sort-flags/c)
         (only-in polars/private/generic/core
                  dataframe? frame? lazyframe? series?)
         (only-in polars/private/generic/expr-util
                  ->col-expr ->keys col-expr/c frame-only/c sort-keys/c)
         (only-in polars/private/generic/literals literal->expr/who)
         (only-in polars/private/generic/operands series-through-expr)
         (only-in polars/private/generic/reshape extend-frame)
         (only-in polars/private/resource with-release))

(define top-k/c
  (rename-contract
   (->i ([x (or/c frame? series? col-expr/c)])
        ([k (x) (if (frame? x) uint32/c (or/c uint32/c Expr-ptr?))]
         #:by [by (x) (if (frame? x) sort-keys/c frame-only/c)]
         #:reverse [reverse (x) (if (frame? x) sort-flags/c frame-only/c)])
        #:pre/desc (x by reverse)
        (cond [(not (frame? x)) #t]
              [(unsupplied-arg? by) "the rows of a frame need sort keys, #:by"]
              [else (sort-flags-mismatch by #f #f #:reverse reverse)])
        [result (x) (cond [(dataframe? x) dataframe?]
                          [(lazyframe? x) lazyframe?]
                          [(series? x) series?]
                          [else Expr-ptr?])])
   'top-k/c))

(provide (contract-out [top-k top-k/c]
                       [bottom-k top-k/c]))

(define ((first-rows who k by descending) plan)
  (with-release ([sorted (lazyframe-sort-by/who who plan (->keys by)
                                                #:descending descending #:nulls-last #t)
                         lazyframe-drop])
    (lazyframe-head sorted k)))

(define (flip reverse)
  (if (list? reverse) (map not reverse) (not reverse)))

(define-syntax-parse-rule (define-ranked name:id column-op:expr descending:expr)
  (define (name x [k 5] #:by [by #f] #:reverse [reverse #f])
    (define (of-column e)
      (column-op 'name e (literal->expr/who 'name k)))
    (cond [(frame? x) (extend-frame 'name x (first-rows 'name k by (descending reverse)))]
          [(series? x) (series-through-expr 'name x of-column)]
          [else (of-column (->col-expr 'name x))])))

(define-ranked top-k expr-top-k/who flip)
(define-ranked bottom-k expr-bottom-k/who values)
