#lang racket/base

(require (only-in racket/contract/base ->i contract-out flat-named-contract none/c or/c rename-contract
                  unsupplied-arg?)
         (only-in polars/private/c-integer uint32/c)
         (only-in polars/private/expr
                  Expr-ptr? lazyframe-drop lazyframe-head lazyframe-sort)
         (only-in (submod polars/private/expr internal) expr-bottom-k/who expr-top-k/who)
         (only-in polars/private/foreign sort-flags/c)
         (only-in polars/private/generic/core
                  dataframe? frame? lazyframe? series?)
         (only-in polars/private/generic/expr-util col-expr/c define-column-op)
         (only-in polars/private/generic/literals literal->expr/who)
         (only-in polars/private/generic/ordering sort-keys/c)
         (only-in polars/private/generic/reshape extend-frame)
         (only-in polars/private/resource with-release))

(define frame-only/c (flat-named-contract 'frame-only/c none/c))

(define (reverse-mismatch by reverse)
  (define keys (if (list? by) (length by) 1))
  (or (not (list? reverse))
      (= (length reverse) keys)
      (format "the length of #:reverse (~a) does not match the number of sort keys (~a)"
              (length reverse) keys)))

(define top-k/c
  (rename-contract
   (->i ([x (or/c frame? series? col-expr/c)])
        ([k (x) (if (frame? x) uint32/c (or/c uint32/c Expr-ptr?))]
         #:by [by (x) (if (frame? x) sort-keys/c frame-only/c)]
         #:reverse [reverse (x) (if (frame? x) sort-flags/c frame-only/c)])
        #:pre/desc (x by reverse)
        (cond [(not (frame? x)) #t]
              [(unsupplied-arg? by) "the rows of a frame need sort keys, #:by"]
              [else (reverse-mismatch by reverse)])
        [result (x) (cond [(dataframe? x) dataframe?]
                          [(lazyframe? x) lazyframe?]
                          [(series? x) series?]
                          [else Expr-ptr?])])
   'top-k/c))

(provide (contract-out [top-k top-k/c]
                       [bottom-k top-k/c]))

(define ((first-rows k by descending) plan)
  (define keys (if (list? by) by (list by)))
  (with-release ([sorted (lazyframe-sort plan keys #:descending descending #:nulls-last #t)
                         lazyframe-drop])
    (lazyframe-head sorted k)))

(define (flip reverse)
  (if (list? reverse) (map not reverse) (not reverse)))

(define-column-op (largest e k)
  (expr-top-k/who 'top-k e k))

(define-column-op (smallest e k)
  (expr-bottom-k/who 'bottom-k e k))

(define (top-k x [k 5] #:by [by #f] #:reverse [reverse #f])
  (if (frame? x)
      (extend-frame 'top-k x (first-rows k by (flip reverse)))
      (largest x (literal->expr/who 'top-k k))))

(define (bottom-k x [k 5] #:by [by #f] #:reverse [reverse #f])
  (if (frame? x)
      (extend-frame 'bottom-k x (first-rows k by reverse))
      (smallest x (literal->expr/who 'bottom-k k))))
