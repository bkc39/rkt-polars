#lang racket/base

(require (only-in racket/contract/base ->i contract-out flat-named-contract or/c unsupplied-arg?)
         (only-in polars/private/dtype-spelling cast-target/c dtype-spec->text)
         (only-in polars/private/expr Expr-ptr? expr-lit-series)
         (only-in (submod polars/private/expr internal) expr-replace-strict/who expr-replace/who)
         (only-in (submod polars/private/expr-core internal) lit-value/c)
         (only-in polars/private/generic/core series? unset)
         (only-in polars/private/generic/expr-util column/c define-column-op series-or-expr/c)
         (only-in polars/private/generic/literals literal->expr/who literal-value/c))

(define replacement/c
  (flat-named-contract 'replacement/c (or/c lit-value/c list? series? Expr-ptr?)))

(define default/c
  (flat-named-contract 'default/c (or/c literal-value/c series? Expr-ptr?)))

(define (new-iff-no-mapping old new)
  (define new? (not (unsupplied-arg? new)))
  (cond
    [(and (hash? old) new?) "old is a hash, so there is no new argument"]
    [(or (hash? old) new?) #t]
    [else "new is required unless old is a hash"]))

(provide
 (contract-out
  [replace
   (->i ([x column/c] [old (or/c hash? replacement/c)])
        ([new replacement/c])
        #:pre/desc (old new) (new-iff-no-mapping old new)
        [result (x) (series-or-expr/c x series?)])]
  [replace-strict
   (->i ([x column/c] [old (or/c hash? replacement/c)])
        ([new replacement/c]
         #:default [default default/c]
         #:return-dtype [return-dtype (or/c #f cast-target/c)])
        #:pre/desc (old new) (new-iff-no-mapping old new)
        [result (x) (series-or-expr/c x series?)])]))

(define (values->expr who v)
  (if (series? v) (expr-lit-series v) (literal->expr/who who v)))

(define (replacement-exprs who old new)
  (define-values (olds news)
    (if (hash? old)
        (for/lists (olds news) ([(old new) (in-hash old)]) (values old new))
        (values old new)))
  (values (values->expr who olds) (values->expr who news)))

(define-column-op (replace e old [new unset])
  (define-values (olds news) (replacement-exprs who old new))
  (expr-replace/who who e olds news))

(define-column-op (replace-strict e old [new unset]
                                  #:default [default unset] #:return-dtype [return-dtype #f])
  (define-values (olds news) (replacement-exprs who old new))
  (expr-replace-strict/who who e olds news
                           (and (not (eq? default unset)) (values->expr who default))
                           (and return-dtype (dtype-spec->text return-dtype))))
