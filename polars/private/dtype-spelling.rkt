#lang racket/base

(require (only-in racket/contract/base and/c flat-contract-predicate or/c)
         (only-in racket/list check-duplicates)
         racket/match
         (only-in polars/private/c-integer size/c)
         (only-in polars/private/compat-dtype
                  datetime-zone/c dtype-short-names enum-dtype? time-zone-name/c
                  zoned-datetime-dtype?))

(provide cast-target/c dtype-aliases dtype-spec? flat-dtype-spec? nested-dtype-spec?
         normalize-dtype)

(define dtype-aliases
  (for/fold ([aliases dtype-short-names])
            ([canonical (in-list '(int8 int16 int32 int64 uint8 uint16 uint32 uint64
                                   float32 float64 boolean string
                                   date time datetime categorical null))])
    (hash-set aliases canonical canonical)))

(define (flat-dtype-spec? v)
  (match v
    [(? symbol?) (hash-has-key? dtype-aliases v)]
    [(list* (or 'datetime 'duration)
            (or #f 'none 'nanoseconds 'microseconds 'milliseconds)
            (or '() (list #f)))
     #t]
    [(and (? zoned-datetime-dtype?) (list _ _ zone)) (time-zone-name? zone)]
    [_ (enum-dtype? v)]))

(define time-zone-name? (flat-contract-predicate time-zone-name/c))

(define width? (flat-contract-predicate size/c))

(define (element-spec? v)
  (or (flat-dtype-spec? v) (eq? v 'binary) (eq? v 'duration) (nested-dtype-spec? v)))

(define (field-name->string name)
  (if (symbol? name) (symbol->string name) name))

(define (nested-dtype-spec? v)
  (match v
    [(list 'list element) (element-spec? element)]
    [(list 'array element (? width?)) (element-spec? element)]
    [(list 'struct (list (and (or (? symbol?) (? string?)) names) elements) ...)
     (and (andmap element-spec? elements)
          (not (check-duplicates (map field-name->string names))))]
    [_ #f]))

(define (dtype-spec? v)
  (or (flat-dtype-spec? v) (nested-dtype-spec? v)))

(define cast-target/c (and/c datetime-zone/c (or/c dtype-spec? 'binary 'duration)))

(define (canonical-unit unit)
  (if (memq unit '(#f none)) 'microseconds unit))

(define (canonical-element v)
  (match v
    ['datetime '(datetime microseconds #f)]
    ['duration '(duration microseconds)]
    [(? symbol?) (hash-ref dtype-aliases v v)]
    [(list 'datetime unit (? string? zone)) (list 'datetime unit zone)]
    [(list* 'datetime unit _) (list 'datetime (canonical-unit unit) #f)]
    [(list* 'duration unit _) (list 'duration (canonical-unit unit))]
    [(list 'list element) (list 'list (canonical-element element))]
    [(list 'array element width) (list 'array (canonical-element element) width)]
    [(list 'struct (list names elements) ...)
     (cons 'struct (for/list ([name (in-list names)] [element (in-list elements)])
                     (list (field-name->string name) (canonical-element element))))]
    [_ v]))

(define (normalize-dtype dt [who 'normalize-dtype])
  (cond
    [(flat-dtype-spec? dt) (if (symbol? dt) (hash-ref dtype-aliases dt) dt)]
    [(nested-dtype-spec? dt) (canonical-element dt)]
    [else (error who "unsupported dtype ~v" dt)]))
