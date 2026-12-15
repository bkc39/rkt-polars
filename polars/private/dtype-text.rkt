#lang racket/base

(require (only-in racket/contract/base -> contract-out)
         racket/match)

(provide dtype-datum?
         (contract-out [dtype->text (-> dtype-datum? string?)]
                       [text->dtype (-> string? dtype-datum?)]))

(define leaf-names
  '(boolean int8 int16 int32 int64 uint8 uint16 uint32 uint64 float32 float64
    string binary binary-offset date time null categorical unknown))

(define (time-unit? v)
  (and (memq v '(nanoseconds microseconds milliseconds)) #t))

(define (dtype-datum? v)
  (match v
    [(? symbol?) (and (memq v leaf-names) #t)]
    [(list 'datetime (? time-unit?) (or #f (? string?))) #t]
    [(list 'duration (? time-unit?)) #t]
    [(list 'decimal (? exact-nonnegative-integer?) (? exact-nonnegative-integer?)) #t]
    [(list 'enum (? symbol?) ...) #t]
    [(list 'list element) (dtype-datum? element)]
    [(list 'array element (? exact-nonnegative-integer?)) (dtype-datum? element)]
    [(list 'struct (list (? string?) elements) ...) (andmap dtype-datum? elements)]
    [_ #f]))

(define (dtype->text dtype)
  (error 'unimplemented))

(define (text->dtype text)
  (error 'unimplemented))
