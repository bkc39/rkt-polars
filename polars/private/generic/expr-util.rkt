#lang racket/base

;; Shared plumbing for the Expr-building UX layers (math / strings / datetime /
;; nullable / predicates / cumulative / ordering / reductions).  Every `.str` /
;; `.dt` / aggregation op begins by lifting its first argument: a bare
;; column-name string becomes `(col …)`, an Expr passes through, anything else
;; errors.  `->col-expr` is the single home for that dispatch (was copy-pasted as
;; ->str-expr / ->dt-expr / ->agg-expr / … in each module), and
;; define-expr-unop / define-math-unop generate the two common unary wrapper
;; shapes on top of it.

(require (only-in racket/contract/base
                  and/c flat-named-contract integer-in listof non-empty-listof none/c not/c
                  or/c)
         (only-in racket/list append-map check-duplicates)
         (only-in racket/match match)
         (only-in (submod polars/private/expr-core internal) lit-value/c)
         polars/private/foreign
         polars/private/expr
         (only-in polars/private/generic/core series?)
         (only-in polars/private/generic/operands series-through-expr)
         (only-in polars/private/resource with-release)
         syntax/parse/define
         (for-syntax racket/base
                     racket/syntax
                     (only-in syntax/parse/lib/function-header formals)))

(provide ->col-expr ->keys ->operand-expr call-with-key closed-ends/c col-expr/c
         column-result/c column/c define-column-op define-column-unops define-expr-unop
         define-math-unop define-named duration/c expr-input/c expr-inputs/c field-count/c
         field-names/c finite-double? frame-only/c inputs->exprs like/c nonnegative-duration/c
         positive-duration/c series-or-expr/c sort-keys/c spliced spliced-of? spliced/c)

;; Lift a column-name string to an Expr; pass an Expr through unchanged.
(define (->col-expr who x)
  (cond [(Expr-ptr? x) x]
        [(string? x)   (col x)]
        [else (error who "expected an Expr or column name, got ~v" x)]))

(define (->operand-expr who v)
  (if (string? v) (col v) (->expr/who who v)))

(define col-expr/c
  (flat-named-contract 'col-expr/c (or/c string? Expr-ptr?)))

(define column/c (or/c series? col-expr/c))
(define column-result/c (or/c series? Expr-ptr?))

(define sort-keys/c
  (flat-named-contract 'sort-keys/c (or/c col-expr/c (non-empty-listof col-expr/c))))
(define (->keys by) (if (list? by) by (list by)))
(define frame-only/c (flat-named-contract 'frame-only/c none/c))

(define field-names/c
  (flat-named-contract 'field-names/c
                       (and/c (listof string?) (lambda (names) (not (check-duplicates names))))))

(define field-count/c
  (flat-named-contract 'field-count/c (integer-in 0 1024)))

(define closed-ends/c (or/c 'both 'left 'right 'none))

(define (duration? v)
  (and (string? v) (regexp-match? #px"^[+-]?(?:[0-9]+(?:ns|us|ms|mo|[smhdwqyi]))+$" v)))

(define (nonnegative-duration? v)
  (and (duration? v) (not (regexp-match? #rx"^-" v))))

(define (positive-duration? v)
  (and (nonnegative-duration? v) (regexp-match? #rx"[1-9]" v)))

(define duration/c (flat-named-contract 'duration/c duration?))
(define nonnegative-duration/c
  (flat-named-contract 'nonnegative-duration/c nonnegative-duration?))
(define positive-duration/c (flat-named-contract 'positive-duration/c positive-duration?))

(define (finite-double? v)
  (and (real? v) (rational? (real->double-flonum v))))

(define (like/c x)
  (if (series? x) series? col-expr/c))

(define (call-with-key who by proc)
  (if (series? by)
      (with-release ([key (expr-lit-series by) expr-drop]) (proc key))
      (proc (->col-expr who by))))

(define (series-or-expr/c x on-series)
  (if (series? x) on-series Expr-ptr?))

(define (spliced inputs)
  (append-map (lambda (input) (if (list? input) input (list input))) inputs))

(define (spliced/c element/c)
  (listof (or/c element/c (listof element/c))))

(define ((spliced-of? element?) inputs)
  (match (spliced inputs)
    [(list (? element?) ..1) #t]
    [_ #f]))

(define expr-input/c
  (flat-named-contract 'expr-input/c (or/c string? Expr-ptr? (and/c lit-value/c (not/c symbol?)))))

(define expr-inputs/c
  (and/c (spliced/c expr-input/c)
         (flat-named-contract 'at-least-one-expr-input (lambda (inputs) (pair? (spliced inputs))))))

(define (inputs->exprs who inputs)
  (map (lambda (input) (->operand-expr who input)) (spliced inputs)))

(define-syntax-parse-rule (define-column-op (name:id e:id . options)
                            (~optional (~seq #:series on-series:expr)
                                       #:defaults ([on-series #'series-through-expr]))
                            body:expr ...+)
  #:with who (datum->syntax #'name 'who)
  (define (name x . options)
    (let* ([who 'name]
           [build (lambda (e) body ...)])
      (if (series? x)
          (on-series who x build)
          (build (->col-expr who x))))))

(define-syntax-parse-rule (define-column-unops [name:id expr-op:expr] ...)
  (begin (define-column-op (name e) (expr-op e)) ...))

;; unary, non-shadowing (Polars-only): Expr/colname -> Expr.
(define-syntax-parse-rule (define-expr-unop name:id who:expr expr-op:expr)
  (define (name x) (expr-op (->col-expr who x))))

(define-syntax-parse-rule (define-named (name:id public:id . (~or* fs:id fs:formals))
                           body:expr ...+)
  #:with procedure (syntax-property (syntax/loc this-syntax (lambda fs body ...))
                                    'inferred-name (syntax-e #'public))
  (define name procedure))

;; unary, racket/base-shadowing: Expr/colname -> Expr; number -> racket/base.
(define-syntax-parse-rule (define-math-unop public:id expr-op:expr base-op:expr)
  #:with name (format-id #'public "p-~a" #'public)
  (define-named (name public x)
    (cond [(Expr-ptr? x) (expr-op x)]
          [(string? x)   (expr-op (col x))]
          [(number? x)   (base-op x)]
          [else (error 'public "expected an Expr, column name, or number, got ~v" x)])))
