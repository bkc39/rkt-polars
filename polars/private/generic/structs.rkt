#lang racket/base

(require (only-in racket/contract/base
                  -> ->* ->i and/c contract-out flat-named-contract get/build-late-neg-projection
                  listof or/c)
         (only-in racket/contract/combinator make-flat-contract raise-blame-error)
         (only-in racket/list check-duplicates)
         (only-in racket/match match match-lambda)
         (only-in polars/private/c-integer int64-max int64-min)
         polars/private/column-pattern
         (only-in polars/private/expr Expr-ptr?)
         (submod polars/private/expr-struct internal)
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
          [struct-json-encode (-> col-expr/c Expr-ptr?)]
          [field (->* () #:rest field-name-specs/c Expr-ptr?)]
          [struct-with-fields (->* (col-expr/c) #:rest with-fields-specs/c Expr-ptr?)]
          [name-prefix-fields (-> col-expr/c string? Expr-ptr?)]
          [name-suffix-fields (-> col-expr/c string? Expr-ptr?)]))

(define struct-dtype? (match-lambda [(cons 'struct _) #t] [_ #f]))

(define struct-series/c
  (flat-named-contract 'struct-series/c (lambda (v) (and (series? v) (struct-dtype? (dtype v))))))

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

(define field-name-specs/c
  (flat-named-contract 'field-name-specs/c
                       (lambda (specs) (match (spliced specs) [(list (? string?) ..1) #t] [_ #f]))))

(define with-fields-spec/c
  (flat-named-contract 'with-fields-spec/c (or/c string? Expr-ptr?)))

(define with-fields-specs/c
  (listof (or/c with-fields-spec/c (listof with-fields-spec/c))))

(define-column-op (struct-field e . specs)
  (match specs
    [(list (? exact-integer? index)) (expr-struct-field-by-index/who who e index)]
    [_ (expr-struct-field/who who e (map ->column-pattern (spliced specs)))]))

(define (struct-unnest x)
  (define who 'struct-unnest)
  (if (series? x)
      (unnest (dataframe x) (series-name x))
      (expr-struct-field/who who (->col-expr who x) '("*"))))

(define (struct-fields s)
  (match (dtype s)
    [(cons 'struct fields) (map car fields)]))

(define-column-op (struct-rename-fields e names)
  (expr-struct-rename-fields/who who e names))

(define-column-op (struct-json-encode e)
  (expr-struct-json-encode/who who e))

(define (field . names)
  (expr-field/who 'field (spliced names)))

(define-column-op (struct-with-fields e . specs)
  (expr-struct-with-fields/who who e (for/list ([spec (in-list (spliced specs))])
                                       (->col-expr who spec))))

(define-column-op (name-prefix-fields e prefix)
  (expr-name-prefix-fields/who who e prefix))

(define-column-op (name-suffix-fields e suffix)
  (expr-name-suffix-fields/who who e suffix))
