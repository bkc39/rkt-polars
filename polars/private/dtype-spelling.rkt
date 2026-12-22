#lang racket/base

(require (only-in racket/contract/base
                  -> and/c contract-out flat-contract-predicate flat-named-contract or/c)
         (only-in racket/list check-duplicates)
         racket/match
         (only-in polars/private/c-integer size/c)
         (only-in polars/private/compat-dtype
                  datetime-zone/c dtype-short-names enum-dtype? time-zone-name/c
                  zoned-datetime-dtype?)
         (only-in polars/private/dtype-text dtype->text map-dtype-elements))

(provide canonical-element cast-spelling? cast-target/c decimal-spec/c dtype-aliases dtype-spec?
         flat-dtype-spec? nested-dtype? nested-dtype-spec? nested-dtype-spec/c normalize-dtype
         text-cast?
         (contract-out [dtype-spec->text (-> cast-spelling/c string?)]))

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

(define (field-name->string name)
  (if (symbol? name) (symbol->string name) name))

(define (nested-dtype-spec? v)
  (match v
    [(list 'list element) (cast-spelling? element)]
    [(list 'array element (? width?)) (cast-spelling? element)]
    [(list 'struct (list (and (or (? symbol?) (? string?)) names) elements) ...)
     (and (andmap cast-spelling? elements)
          (not (check-duplicates (map field-name->string names))))]
    [_ #f]))

(define (dtype-spec? v)
  (or (flat-dtype-spec? v) (nested-dtype-spec? v)))

(define (nested-dtype? v)
  (match v
    [(cons (or 'list 'array 'struct) _) #t]
    [_ #f]))

(define nested-dtype-spec/c
  (flat-named-contract 'nested-dtype-spec/c
                       (lambda (v) (or (not (nested-dtype? v)) (nested-dtype-spec? v)))))

(define (decimal-spec? v)
  (match v
    [(list 'decimal (? exact-integer? precision) (? exact-integer? scale))
     (and (<= 1 precision 38) (<= 0 scale precision))]
    [_ #f]))

(define decimal-spec/c (flat-named-contract 'decimal-spec/c decimal-spec?))

(define cast-spelling/c (or/c dtype-spec? decimal-spec/c 'binary 'duration))

(define cast-spelling? (flat-contract-predicate cast-spelling/c))

(define (text-cast? v)
  (or (nested-dtype-spec? v) (decimal-spec? v)))

(define cast-target/c (and/c datetime-zone/c cast-spelling/c))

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
    [_ (map-dtype-elements canonical-element v #:field-name field-name->string)]))

(define (normalize-dtype dt [who 'normalize-dtype])
  (cond
    [(flat-dtype-spec? dt) (if (symbol? dt) (hash-ref dtype-aliases dt) dt)]
    [(nested-dtype-spec? dt) (canonical-element dt)]
    [else (error who "unsupported dtype ~v" dt)]))

(define (dtype-spec->text dtype)
  (dtype->text (canonical-element dtype)))
