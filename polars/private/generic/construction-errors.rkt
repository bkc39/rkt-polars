#lang racket/base

;; The refusals `series` raises while it infers or checks plain values, and
;; the leaf predicates they check, shared by dtype.rkt and nested-build.rkt.

(require racket/match
         (only-in racket/contract/base contract-name flat-contract-predicate or/c rename-contract)
         (only-in racket/function negate)
         (only-in gregor date? datetime? moment?)
         (only-in gregor/period period?)
         (only-in gregor/time time?)
         (only-in polars/private/c-integer
                  int16/c int32/c int64/c int8/c uint16/c uint32/c uint64/c uint8/c)
         (only-in polars/private/foreign Series-ptr? enum-dtype? polars-null? series-dtype))

(provide buildable-leaf? common-kind integer-dtype-ranges leaf-check present-values
         raise-construction show-value)

(define (show-value v)
  (if (Series-ptr? v)
      (format "a series of dtype ~e" (series-dtype v))
      (format "~e" v)))

(define (raise-construction who position fmt . args)
  (raise-arguments-error
   who
   (string-append (apply format fmt args) (if position (format " at ~e" position) ""))))

(define (present-values vals)
  (filter (negate polars-null?) vals))

(define (value-kind v)
  (cond
    [(or (list? v) (vector? v) (Series-ptr? v)) 'list-like]
    [(hash? v) 'hash]
    [(boolean? v) 'boolean]
    [(real? v) 'real]
    [(string? v) 'string]
    [(symbol? v) 'symbol]
    [(date? v) 'date]
    [(time? v) 'time]
    [(or (datetime? v) (moment? v)) 'datetime]
    [(period? v) 'period]
    [else 'other]))

(define (common-kind who vals position)
  (match-define (cons v0 _) vals)
  (define kind (value-kind v0))
  (match (memf (lambda (v) (not (eq? (value-kind v) kind))) vals)
    [#f kind]
    [(cons other _)
     (raise-construction who position "cannot infer a dtype from ~a beside ~a"
                         (show-value v0) (show-value other))]))

(define integer-dtype-ranges
  (for/hash ([dtype (in-list '(int8 int16 int32 int64 uint8 uint16 uint32 uint64))]
             [range (in-list (list int8/c int16/c int32/c int64/c uint8/c uint16/c uint32/c
                                   uint64/c))])
    (values dtype (rename-contract range (string->symbol (format "~a/c" dtype))))))

(define leaf-predicates
  (hash 'float32 real? 'float64 real? 'boolean boolean? 'string string? 'date date? 'time time?
        'null polars-null?))

(define (leaf-predicate dtype)
  (match dtype
    [(or 'categorical (? enum-dtype?)) (or/c string? symbol?)]
    [`(datetime . ,_) (or/c datetime? date? moment?)]
    [`(duration . ,_) period?]
    [_ (hash-ref integer-dtype-ranges dtype (lambda () (hash-ref leaf-predicates dtype #f)))]))

(define (buildable-leaf? dtype)
  (and (leaf-predicate dtype) #t))

(define (leaf-check who dtype v position)
  (define predicate (leaf-predicate dtype))
  (unless ((flat-contract-predicate predicate) v)
    (raise-construction who position "expected ~a, given ~a"
                        (contract-name predicate) (show-value v)))
  v)
