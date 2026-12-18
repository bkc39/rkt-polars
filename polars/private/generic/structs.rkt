#lang racket/base

(require (only-in racket/contract/base
                  -> ->* ->i and/c contract-out flat-named-contract get/build-late-neg-projection
                  listof or/c)
         (only-in racket/contract/combinator make-flat-contract raise-blame-error)
         (only-in racket/list check-duplicates)
         (only-in racket/match match)
         (only-in polars/private/c-integer int64-max int64-min)
         polars/private/column-pattern
         (only-in polars/private/expr Expr-ptr?)
         (only-in (submod polars/private/expr internal)
                  expr-struct-field-by-index/who expr-struct-field/who expr-struct-json-encode/who
                  expr-struct-rename-fields/who)
         (only-in polars/private/foreign series-name)
         (only-in polars/private/generic/clauses dataframe)
         (only-in polars/private/generic/core dataframe? dtype series?)
         (only-in polars/private/generic/expr-util ->col-expr col-expr/c define-column-op spliced)
         (only-in polars/private/generic/nested unnest))

(provide (contract-out
          [struct-field (->* (col-expr/c) #:rest field-specs/c Expr-ptr?)]
          [struct-unnest (->i ([x (or/c struct-series/c col-expr/c)])
                              [result (x) (if (series? x) dataframe? Expr-ptr?)])]
          [struct-fields (-> struct-series/c (listof string?))]
          [struct-rename-fields (-> col-expr/c field-names/c Expr-ptr?)]
          [struct-json-encode (-> col-expr/c Expr-ptr?)]))

(define struct-series/c
  (flat-named-contract 'struct-series/c
                       (lambda (v) (and (series? v) (match (dtype v) [(cons 'struct _) #t] [_ #f])))))

(define (field-specs? specs)
  (match specs
    [(list (? exact-integer? index)) (<= int64-min index int64-max)]
    [_ (match (spliced specs)
         [(list (or (? string?) (? regexp?)) ..1) #t]
         [_ #f])]))

(define field-specs/c
  (let ([pattern-projection (get/build-late-neg-projection column-pattern/c)])
    (make-flat-contract
     #:name 'field-specs/c
     #:first-order field-specs?
     #:late-neg-projection
     (lambda (blame)
       (define check-pattern (pattern-projection blame))
       (lambda (specs party)
         (unless (field-specs? specs)
           (raise-blame-error blame #:missing-party party specs
                              '(expected: "field-specs/c" given: "~e") specs))
         (for ([spec (in-list (spliced specs))] #:unless (exact-integer? spec))
           (check-pattern spec party))
         specs)))))

(define field-names/c
  (flat-named-contract 'field-names/c
                       (and/c (listof string?) (lambda (names) (not (check-duplicates names))))))

(define-column-op (struct-field e . specs)
  (match specs
    [(list (? exact-integer? index)) (expr-struct-field-by-index/who who e index)]
    [_ (expr-struct-field/who who e (map ->column-pattern (spliced specs)))]))

(define (struct-unnest x)
  (if (series? x)
      (unnest (dataframe x) (series-name x))
      (expr-struct-field/who 'struct-unnest (->col-expr 'struct-unnest x) '("*"))))

(define (struct-fields s)
  (map car (cdr (dtype s))))

(define-column-op (struct-rename-fields e names)
  (expr-struct-rename-fields/who who e names))

(define-column-op (struct-json-encode e)
  (expr-struct-json-encode/who who e))
