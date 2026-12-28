#lang racket/base

(require (only-in racket/contract/base
                  -> ->* ->i contract-out flat-named-contract get/build-late-neg-projection
                  listof or/c)
         (only-in racket/contract/combinator make-flat-contract raise-blame-error)
         (only-in racket/list index-where)
         (only-in racket/match match match-lambda)
         (only-in polars/private/c-integer int64-max int64-min)
         polars/private/column-pattern
         (only-in polars/private/expr Expr-ptr? expr-all lazyframe-select)
         (submod polars/private/expr-struct internal)
         (only-in polars/private/generic/clauses dataframe)
         (only-in polars/private/generic/core dataframe? dtype ref series?)
         (only-in polars/private/foreign dataframe-column-names)
         (only-in polars/private/generic/expr-util
                  ->col-expr col-expr/c column-result/c column/c define-column-op field-names/c
                  series-or-expr/c spliced spliced-of? spliced/c)
         (only-in polars/private/generic/nested unnest)
         (only-in polars/private/generic/operands series-through-expr)
         (only-in polars/private/generic/reshape collect-frame))

(provide (contract-out
          [struct-field
           (->i ([x column/c])
                #:rest [specs field-specs/c]
                #:pre/desc (x specs)
                (or (not (series? x))
                    (match specs
                      [(list (or (? string?) (? exact-integer?))) #t]
                      [_ #f])
                    "a series takes one field name or index")
                [result (x) (series-or-expr/c x series?)])]
          [struct-unnest (->i ([x (or/c struct-series/c col-expr/c)])
                              [result (x) (series-or-expr/c x dataframe?)])]
          [struct-fields (-> struct-series/c (listof string?))]
          [struct-rename-fields (-> column/c field-names/c column-result/c)]
          [struct-json-encode (-> column/c column-result/c)]
          [field (->* () #:rest field-name-specs/c Expr-ptr?)]
          [struct-with-fields (->* (column/c) #:rest with-fields-specs/c column-result/c)]
          [name-prefix-fields (-> col-expr/c string? Expr-ptr?)]
          [name-suffix-fields (-> col-expr/c string? Expr-ptr?)]))

(define struct-dtype? (match-lambda [(cons 'struct _) #t] [_ #f]))

(define struct-series/c
  (flat-named-contract 'struct-series/c (lambda (v) (and (series? v) (struct-dtype? (dtype v))))))

(define (field-specs? specs)
  (match specs
    [(list (? exact-integer? index)) (<= int64-min index int64-max)]
    [_ ((spliced-of? (lambda (spec) (or (string? spec) (regexp? spec)))) specs)]))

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

(define field-name-specs/c
  (flat-named-contract 'field-name-specs/c (spliced-of? string?)))

(define with-fields-specs/c
  (spliced/c (flat-named-contract 'with-fields-spec/c (or/c string? Expr-ptr?))))

(define (field-index s spec)
  (match (dtype s)
    [(cons 'struct fields)
     (define count (length fields))
     (match spec
       [(or "*" (and (? string?) (? pattern-text?))) #f]
       [(? string?) (index-where fields (match-lambda [(list name _) (equal? name spec)]))]
       [_
        (define index (if (negative? spec) (+ count spec) spec))
        (and (< -1 index count) index)])]
    [_ #f]))

(define ((taking-field specs) who s build)
  (define index (field-index s (car specs)))
  (cond
    [index
     (define (take-field e) (expr-struct-field-by-index/who who e index))
     (series-through-expr who s take-field #:name (list-ref (struct-fields s) index))]
    [else
     (define taken
       (collect-frame who (dataframe s)
                      (lambda (plan) (lazyframe-select plan (list (build (expr-all)))))))
     (match (dataframe-column-names taken)
       [(cons name _) (ref taken name)]
       [_ (raise-arguments-error who "no field matches the pattern" "pattern" (car specs))])]))

(define-column-op (struct-field e . specs)
  #:series (taking-field specs)
  (match specs
    [(list (? exact-integer? index)) (expr-struct-field-by-index/who who e index)]
    [_ (expr-struct-field/who who e (map ->column-pattern (spliced specs)))]))

(define (struct-unnest x)
  (define who 'struct-unnest)
  (if (series? x)
      (unnest (dataframe x))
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
  (expr-struct-with-fields/who who e (map (lambda (spec) (->col-expr who spec)) (spliced specs))))

(define-column-op (name-prefix-fields e prefix)
  (expr-name-prefix-fields/who who e prefix))

(define-column-op (name-suffix-fields e suffix)
  (expr-name-suffix-fields/who who e suffix))
