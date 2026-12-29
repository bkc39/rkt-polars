#lang racket/base

(require (for-syntax racket/base)
         (only-in racket/contract/base
                  ->i <=/c >/c >=/c and/c contract-out or/c rename-contract)
         (only-in racket/list count)
         syntax/parse/define
         (only-in threading ~>)
         (only-in polars/private/c-integer uint32/c)
         (only-in (submod polars/private/expr internal) expr-ewm-mean-by/who expr-ewm/who)
         (only-in polars/private/generic/core series?)
         (only-in polars/private/generic/expr-util
                  call-with-key column/c define-column-op finite-double? like/c
                  series-or-expr/c)
         (only-in polars/private/io-contracts given))

(define (decays-mismatch . decays)
  (or (= 1 (count given decays))
      "the decay is exactly one of #:com, #:span, #:half-life and #:alpha"))

(define-syntax-parse-rule (define-ewm-contract name:id option ...)
  (define name
    (rename-contract
     (->i ([x column/c])
          (#:com [com (or/c #f (and/c finite-double? (>=/c 0)))]
           #:span [span (or/c #f (and/c finite-double? (>=/c 1)))]
           #:half-life [half-life (or/c #f (and/c finite-double? (>/c 0)))]
           #:alpha [alpha (or/c #f (and/c finite-double? (>/c 0) (<=/c 1)))]
           #:adjust [adjust boolean?]
           option ...
           #:min-samples [min-samples uint32/c]
           #:ignore-nulls [ignore-nulls boolean?])
          #:pre/desc (com span half-life alpha)
          (decays-mismatch com span half-life alpha)
          [result (x) (series-or-expr/c x series?)])
     'name)))

(define-ewm-contract ewm-mean/c)
(define-ewm-contract ewm-dispersion/c #:bias [bias boolean?])

(provide
 (contract-out
  [ewm-mean ewm-mean/c]
  [ewm-std ewm-dispersion/c]
  [ewm-var ewm-dispersion/c]
  [ewm-mean-by
   (->i ([x column/c] [by (x) (like/c x)] #:half-life [half-life string?])
        [result (x) (series-or-expr/c x series?)])]))

(define (decay->alpha com span half-life alpha)
  (cond
    [com (/ 1 (+ 1.0 com))]
    [span (/ 2 (+ 1.0 span))]
    [half-life (~> (log 2.0) (/ half-life) - exp (- 1 _))]
    [else alpha]))

(define-syntax-parse-rule (define-ewm (name:id option ...) kind:expr bias:expr)
  (define-column-op (name e #:com [com #f] #:span [span #f] #:half-life [half-life #f]
                          #:alpha [alpha #f] #:adjust [adjust #t] option ...
                          #:min-samples [min-samples 1] #:ignore-nulls [ignore-nulls #f])
    (expr-ewm/who 'name e kind (decay->alpha com span half-life alpha) adjust bias min-samples
                  ignore-nulls)))

(define-ewm (ewm-mean) 'mean #f)
(define-ewm (ewm-std #:bias [bias #f]) 'std bias)
(define-ewm (ewm-var #:bias [bias #f]) 'var bias)

(define-column-op (ewm-mean-by e by #:half-life half-life)
  (call-with-key who by (lambda (key) (expr-ewm-mean-by/who who e key half-life))))
