#lang racket/base

(require racket/contract/base
         racket/match
         (only-in racket/list [last list-last])
         (prefix-in base: racket/base)
         syntax/parse/define
         polars/private/foreign
         (only-in (submod polars/private/foreign internal)
                  quantile-method/c series-n-unique/who series-std/who series-var/who
                  typed-reductions)
         (except-in polars/private/expr expr-std expr-var)
         (only-in (submod polars/private/expr internal)
                  expr-corr/who expr-cov/who expr-len/who expr-quantile/who
                  expr-row-count/who expr-std expr-var)
         (only-in polars/private/c-integer uint8/c)
         (rename-in polars/private/generic/core [len sized-len])
         polars/private/generic/dtype
         (only-in polars/private/dtype-spelling nested-dtype?)
         (only-in polars/private/generic/expr-util ->col-expr col-expr/c column/c define-column-op)
         (only-in polars/private/generic/literals literal->expr/who)
         (only-in (submod polars/private/bulk internal) series-plain-value)
         (only-in polars/private/generic/operands series-scalars)
         (only-in polars/private/resource with-release))

(provide (contract-out
          [std (->* (column/c) (#:ddof uint8/c) any/c)]
          [var (->* (column/c) (#:ddof uint8/c) any/c)]
          [n-unique (-> column/c any/c)]
          [count (-> column/c any/c)]
          [median (-> column/c any/c)]
          [quantile (->* (column/c quantile/c) (#:interpolation quantile-method/c) any/c)]
          [corr (->i ([a column/c] [b (a) (like/c a)]) (#:method [method corr-method/c])
                     [result any/c])]
          [cov (->i ([a column/c] [b (a) (like/c a)]) (#:ddof [ddof uint8/c])
                    [result any/c])]
          [len (case-> (-> Expr-ptr?) (-> (or/c sized? col-expr/c) any/c))]
          [first (-> (or/c series? col-expr/c pair?) any/c)]
          [last (-> (or/c series? col-expr/c pair?) any/c)]
          [alias (-> col-expr/c string? Expr-ptr?)])
         sum mean min max)

(define quantile/c
  (flat-named-contract 'quantile/c (or/c (real-in 0 1) (listof (real-in 0 1)) Expr-ptr?)))

(define (like/c a)
  (if (series? a) series? col-expr/c))

(define (reduction-route op dt)
  (match* (op dt)
    [('mean (or 'string 'categorical 'binary (cons 'enum _) (? nested-dtype?))) 'null]
    [((or 'sum 'std 'var) (? nested-dtype?)) 'expr]
    [('sum (or 'int8 'int16 'uint8 'uint16)) 'expr]
    [((or 'std 'var) 'float32) 'expr]
    [((or 'sum 'mean 'min 'max) (? numeric-dtype?)) 'native]
    [((or 'std 'var) (? numeric-dtype?)) 'dispersion]
    [((or 'std 'var) 'boolean) 'float64]
    [(_ (or 'null (? decimal-dtype?))) 'expr]
    [('sum (or 'boolean (list 'duration _))) 'expr]
    [('std (list 'duration _)) 'expr]
    [((or 'mean 'min 'max) _) 'expr]
    [(_ _) #f]))

(define (series-agg-via-expr who s expr-op)
  (match-define (list v) (series-scalars who s (list expr-op)))
  v)

(define (reduce-series op s #:ddof [ddof 1])
  (define dt (series-dtype s))
  (define series-dispersion (if (eq? op 'std) series-std/who series-var/who))
  (match (reduction-route op dt)
    ['native (or ((hash-ref (hash-ref typed-reductions op) dt) op s) polars-null)]
    ['dispersion (or (series-dispersion op s #:ddof ddof) polars-null)]
    ['float64 (with-release ([floats (series-cast s 'float64) series-drop])
                (or (series-dispersion op floats #:ddof ddof) polars-null))]
    ['expr (series-agg-via-expr op s (lambda (e) (aggregation op e ddof)))]
    ['null polars-null]
    [#f (error op "unsupported dtype for reduction: ~v" dt)]))

(define (aggregation op e ddof)
  (match op
    ['sum (expr-sum e)]
    ['mean (expr-mean e)]
    ['min (expr-min e)]
    ['max (expr-max e)]
    ['std (expr-std e #:ddof ddof)]
    ['var (expr-var e #:ddof ddof)]))

(define-syntax-parse-rule (define-reducer (name:id formal:id ... . rest:id) plain:expr)
  (define (name formal ... . rest)
    (match (list* formal ... rest)
      [(list (? Expr-ptr? e)) (aggregation 'name e 1)]
      [(list (? string? column)) (aggregation 'name (col column) 1)]
      [(list (? series? s)) (reduce-series 'name s)]
      [args (apply plain args)])))

(define-reducer (sum . vs) base:+)
(define-reducer (mean v . vs) (lambda args (/ (apply base:+ args) (length args))))
(define-reducer (min . vs) base:min)
(define-reducer (max . vs) base:max)

(define (dispersion op x ddof)
  (match x
    [(? series?) (reduce-series op x #:ddof ddof)]
    [_ (aggregation op (->col-expr op x) ddof)]))

(define (std x #:ddof [ddof 1]) (dispersion 'std x ddof))
(define (var x #:ddof [ddof 1]) (dispersion 'var x ddof))

(define-column-op (count e)
  #:series series-agg-via-expr
  (expr-count e))

(define (series-median who s expr-op)
  (if (eq? (reduction-route 'mean (series-dtype s)) 'null)
      polars-null
      (series-agg-via-expr who s expr-op)))

(define-column-op (median e)
  #:series series-median
  (expr-median e))

;; a list of quantiles keeps a decimal column's dtype where a single one is a Float64
(define (series-quantiles who s expr-op)
  (match (series-agg-via-expr who s expr-op)
    [(list values ...) (for/list ([v (in-list values)])
                         (if (real? v) (real->double-flonum v) v))]
    [value value]))

(define-column-op (quantile e q #:interpolation [method 'nearest])
  #:series series-quantiles
  (expr-quantile/who who e (literal->expr/who who q) method))

(define (paired who a b build)
  (if (series? a)
      (with-release ([other (expr-lit-series b) expr-drop])
        (series-agg-via-expr who a (lambda (e) (build e other))))
      (build (->col-expr who a) (->col-expr who b))))

(define (corr a b #:method [method 'pearson])
  (paired 'corr a b (lambda (x y) (expr-corr/who 'corr x y method))))

(define (cov a b #:ddof [ddof 1])
  (paired 'cov a b (lambda (x y) (expr-cov/who 'cov x y ddof))))

(define len
  (case-lambda
    [() (expr-row-count/who 'len)]
    [(x) (if (sized? x) (sized-len x) (expr-len/who 'len (->col-expr 'len x)))]))

(define (n-unique x)
  (match x
    [(? series?) (series-n-unique/who 'n-unique x)]
    [_ (expr-n-unique (->col-expr 'n-unique x))]))

(define (series-end who s index-of)
  (define n (series-len s))
  (if (zero? n)
      polars-null
      (series-value who s (index-of n) #:read-nested series-plain-value)))

(define (first x)
  (match x
    [(? series?) (series-end 'first x (lambda (_) 0))]
    [(? pair?) (car x)]
    [_ (expr-first (->col-expr 'first x))]))

(define (last x)
  (match x
    [(? series?) (series-end 'last x sub1)]
    [(? pair?) (list-last x)]
    [_ (expr-last (->col-expr 'last x))]))

(define (alias e name) (expr-alias (->col-expr 'alias e) name 'alias))

(module+ internal
  (provide count len median n-unique quantile std var))
