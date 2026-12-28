#lang racket/base

(require (prefix-in base: (only-in racket/base sort))
         (only-in racket/contract/base
                  -> ->* ->i contract-out flat-named-contract
                  none/c or/c procedure-arity-includes/c
                  rename-contract the-unsupplied-arg unsupplied-arg?)
         (only-in polars/private/c-integer uint64/c)
         (only-in polars/private/column-pattern pattern-text?)
         (only-in polars/private/expr
                  Expr-ptr? expr-gather expr-rank expr-sort expr-sort-by index-list/c rank-method/c)
         (only-in polars/private/expr-core sort-by/c)
         (only-in polars/private/foreign sort-flags-mismatch sort-flags/c)
         (only-in (submod polars/private/foreign internal) dataframe-sort/who series-sort/who)
         (only-in polars/private/generic/core
                  dataframe? frame? lazyframe? series? wrap-dataframe wrap-series)
         (only-in (submod polars/private/expr internal) expr-arg-sort/who lazyframe-sort-by/who)
         (only-in polars/private/generic/expr-util
                  ->col-expr ->keys col-expr/c column/c define-column-op frame-only/c
                  series-or-expr/c sort-keys/c)
         (only-in polars/private/generic/reshape extend-frame))

(provide (contract-out [sort sort/c]
                       [arg-sort (->i ([x column/c])
                                      (#:descending [descending boolean?]
                                       #:nulls-last [nulls-last boolean?])
                                      [result (x) (series-or-expr/c x series?)])]
                       [sort-by (sort-by/c col-expr/c 'sort-by/c)]
                       [rank (->* (col-expr/c)
                                  (#:method rank-method/c
                                   #:descending boolean?
                                   #:seed (or/c #f uint64/c))
                                  Expr-ptr?)]
                       [gather (-> col-expr/c (or/c Expr-ptr? series? index-list/c) Expr-ptr?)]))

(define sortable/c
  (flat-named-contract 'sortable/c
                       (or/c dataframe? lazyframe? series? Expr-ptr? string? list?)))
(define list-only/c (flat-named-contract 'list-only/c none/c))
(define frame-or-list-only/c (flat-named-contract 'frame-or-list-only/c none/c))
(define polars-only/c (flat-named-contract 'polars-only/c none/c))

(define (polars-flag/c x)
  (cond [(frame? x) sort-flags/c]
        [(list? x) polars-only/c]
        [else boolean?]))

(define sort/c
  (rename-contract
   (->i ([x sortable/c])
        ([by (x) (cond [(frame? x) sort-keys/c]
                       [(list? x) (procedure-arity-includes/c 2)]
                       [else frame-or-list-only/c])]
         #:descending [descending (x) (if (list? x) boolean? (polars-flag/c x))]
         #:nulls-last [nulls-last (x) (polars-flag/c x)]
         #:maintain-order [maintain-order (x) (if (frame? x) boolean? frame-only/c)]
         #:key [extract-key (x)
                            (if (list? x) (or/c #f (procedure-arity-includes/c 1)) list-only/c)]
         #:cache-keys? [cache-keys? (x) (if (list? x) boolean? list-only/c)])
        #:pre/desc (x by descending nulls-last)
        (cond [(and (frame? x) (unsupplied-arg? by))
               "sorting a dataframe or lazyframe needs sort keys"]
              [(and (list? x) (unsupplied-arg? by))
               "racket/base sort needs a less-than? procedure"]
              [(frame? x) (sort-flags-mismatch by descending nulls-last)]
              [else #t])
        [result (x) (cond [(dataframe? x) dataframe?]
                          [(lazyframe? x) lazyframe?]
                          [(series? x) series?]
                          [(list? x) list?]
                          [else Expr-ptr?])])
   'sort/c))

(define (plain-name? key)
  (and (string? key) (not (pattern-text? key))))

(define (sort x [by the-unsupplied-arg]
              #:descending [descending #f]
              #:nulls-last [nulls-last #f]
              #:maintain-order [maintain-order #f]
              #:key [extract-key #f]
              #:cache-keys? [cache-keys? #f])
  (cond
    [(and (dataframe? x) (andmap plain-name? (->keys by)))
     (wrap-dataframe
      (dataframe-sort/who 'sort x (->keys by) descending nulls-last maintain-order))]
    [(frame? x)
     (extend-frame 'sort x
                   (lambda (plan)
                     (lazyframe-sort-by/who 'sort plan (->keys by)
                                            #:descending descending
                                            #:nulls-last nulls-last
                                            #:maintain-order maintain-order)))]
    [(series? x)
     (wrap-series (series-sort/who 'sort x descending nulls-last))]
    [(list? x)
     (base:sort x (if descending (lambda (a b) (by b a)) by)
                #:key extract-key #:cache-keys? cache-keys?)]
    [else
     (expr-sort (->col-expr 'sort x) #:descending descending #:nulls-last nulls-last)]))

(define-column-op (arg-sort e #:descending [descending #f] #:nulls-last [nulls-last #f])
  (expr-arg-sort/who who e descending nulls-last))

(define (sort-by x #:by by
                 #:descending [descending #f]
                 #:nulls-last [nulls-last #f]
                 #:maintain-order [maintain-order #f])
  (expr-sort-by (->col-expr 'sort-by x) #:by by #:descending descending
                #:nulls-last nulls-last #:maintain-order maintain-order))

;; rank: #:method 'average | 'min | 'max | 'dense | 'ordinal, #:descending, #:seed.
(define (rank x #:method [method 'average] #:descending [descending #f] #:seed [seed #f])
  (expr-rank (->col-expr 'rank x) #:method method #:descending descending #:seed seed))

(define (gather x indices)
  (expr-gather (->col-expr 'gather x) indices))

(module+ internal
  (provide rank sort sort-by))
