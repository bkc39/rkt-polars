#lang racket/base

(require (only-in racket/contract/base -> contract-out)
         racket/match
         (only-in racket/string string-join))

(provide dtype-datum? dtype-elements map-dtype-elements
         (contract-out [dtype->text (-> dtype-datum? string?)]
                       [text->dtype (-> string? symbol? dtype-datum?)]))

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

(define (dtype-elements v)
  (match v
    [(list (or 'list 'array) element _ ...) (list element)]
    [(list 'struct (list _ elements) ...) elements]
    [_ '()]))

(define (map-dtype-elements f v #:field-name [field-name values])
  (match v
    [(list (and head (or 'list 'array)) element rest ...) (list* head (f element) rest)]
    [(list 'struct (list names elements) ...)
     (cons 'struct (map (lambda (name element) (list (field-name name) (f element)))
                        names elements))]
    [_ v]))

(define (quoted s)
  (string-append "\"" (regexp-replace* #rx"[\"\\]" s "\\\\&") "\""))

(define (form head items)
  (string-join (cons head items) #:before-first "(" #:after-last ")"))

(define (dtype->text dtype)
  (match dtype
    [(? symbol?) (symbol->string dtype)]
    [(list 'datetime unit zone)
     (form "datetime" (list (symbol->string unit) (if zone (quoted zone) "#f")))]
    [(list 'duration unit) (form "duration" (list (symbol->string unit)))]
    [(list 'decimal precision scale)
     (form "decimal" (list (number->string precision) (number->string scale)))]
    [(cons 'enum categories)
     (form "enum" (for/list ([category (in-list categories)]) (quoted (symbol->string category))))]
    [(list 'list element) (form "list" (list (dtype->text element)))]
    [(list 'array element width) (form "array" (list (dtype->text element) (number->string width)))]
    [(cons 'struct (list (list names elements) ...))
     (form "struct" (for/list ([name (in-list names)] [element (in-list elements)])
                      (form (quoted name) (list (dtype->text element)))))]))

(define (enum-strings->symbols v)
  (match v
    [(cons 'enum (list (? string? categories) ...)) (cons 'enum (map string->symbol categories))]
    [_ (map-dtype-elements enum-strings->symbols v)]))

(define (read-one text)
  (parameterize ([read-accept-graph #f]
                 [read-accept-box #f]
                 [read-accept-compiled #f]
                 [read-accept-reader #f]
                 [read-accept-lang #f])
    (define in (open-input-string text))
    (define datum (read in))
    (and (eof-object? (read-char in)) (enum-strings->symbols datum))))

(define (text->dtype text who)
  (define dtype
    (with-handlers ([exn:fail:read? (lambda (_) #f)])
      (call-with-default-reading-parameterization (lambda () (read-one text)))))
  (unless (and (dtype-datum? dtype) (equal? (dtype->text dtype) text))
    (error who "libcompat sent a malformed dtype text: ~s" text))
  dtype)
