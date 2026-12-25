#lang racket/base

(require (only-in racket/contract/base
                  ->i and/c between/c contract-out flat-named-contract integer-in listof or/c)
         (only-in racket/list check-duplicates)
         (only-in racket/math infinite? nan?)
         (only-in (submod polars/private/expr internal)
                  expr-cut/who expr-qcut-uniform/who expr-qcut/who)
         (only-in polars/private/generic/core series?)
         (only-in polars/private/generic/expr-util column/c define-column-op series-or-expr/c))

(define (finite-double? v)
  (and (real? v)
       (let ([x (real->double-flonum v)]) (not (or (nan? x) (infinite? x))))))

(define breaks/c
  (flat-named-contract 'breaks/c
                       (and/c (listof finite-double?)
                              (lambda (breaks)
                                (not (check-duplicates (map real->double-flonum breaks)))))))

(define most-bins 65536)

(define quantiles/c
  (flat-named-contract 'quantiles/c (or/c (integer-in 1 most-bins) (listof (between/c 0 1)))))

(define (bin-count splits)
  (if (list? splits) (add1 (length splits)) splits))

(define (labels/c splits)
  (define bins (bin-count splits))
  (or/c #f (flat-named-contract (list 'listof 'string? '#:length bins)
                                (lambda (v)
                                  (and (list? v) (andmap string? v) (= (length v) bins))))))

(define distinct-labels/c
  (flat-named-contract 'distinct-labels/c (lambda (v) (not (and v (check-duplicates v))))))

(provide
 (contract-out
  [cut
   (->i ([x column/c] [breaks breaks/c])
        (#:labels [labels (breaks) (and/c (labels/c breaks) distinct-labels/c)]
         #:left-closed [left-closed boolean?]
         #:include-breaks [include-breaks boolean?])
        [result (x) (series-or-expr/c x series?)])]
  [qcut
   (->i ([x column/c] [quantiles quantiles/c])
        (#:labels [labels (quantiles) (labels/c quantiles)]
         #:left-closed [left-closed boolean?]
         #:allow-duplicates [allow-duplicates boolean?]
         #:include-breaks [include-breaks boolean?])
        [result (x) (series-or-expr/c x series?)])]))

(define-column-op (cut e breaks #:labels [labels #f] #:left-closed [left-closed #f]
                       #:include-breaks [include-breaks #f])
  (expr-cut/who who e breaks (or labels '()) left-closed include-breaks))

(define-column-op (qcut e quantiles #:labels [labels #f] #:left-closed [left-closed #f]
                        #:allow-duplicates [allow-duplicates #f]
                        #:include-breaks [include-breaks #f])
  (define entry (if (list? quantiles) expr-qcut/who expr-qcut-uniform/who))
  (entry who e quantiles (or labels '()) left-closed allow-duplicates include-breaks))
