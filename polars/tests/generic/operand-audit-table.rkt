#lang racket/base

(require racket/runtime-path
         (only-in racket/match match match-define)
         (only-in gregor date datetime)
         (only-in gregor/period microseconds)
         (only-in gregor/time time)
         (only-in polars/private/foreign series-cast series-rename series-slice)
         (only-in polars/private/generic/core series wrap-series)
         (only-in polars/private/generic/operators
                  != < <= = > >= mod p* p+ p- p-and p-not p-or p-xor p/)
         (only-in polars/tests/generic/operand-audit-record
                  decode read-deviations read-outcomes run-outcome series-outcome)
         (only-in polars/tests/generic/test-fixtures polars-null prices))

(provide audit-fixtures
         audit-operators
         audit-rows
         audit-series-outcomes
         deviation-classes
         deviations
         deviations-path
         fixture-outcome
         python-polars-version
         row-operand
         row-series
         run-row)

(define-runtime-path table-path "operand-audit.rktd")
(define-runtime-path deviations-path "operand-deviations.rktd")

(define-values (python-polars-version audit-series-outcomes audit-rows)
  (read-outcomes table-path))
(define-values (deviation-classes deviations) (read-deviations deviations-path))

(define nulls (wrap-series (series-cast (series (list polars-null polars-null) #:name "n") 'null)))

(define number-text
  (match (assq 'number-text audit-series-outcomes)
    [(list _ (list 'series _ 'string cells)) (series cells #:name "n")]))

(define audit-fixtures
  (hash 'int64 (series '(1 2) #:name "n")
        'int32 (series '(1 2) #:dtype 'i32 #:name "n")
        'uint8 (series '(1 2) #:dtype 'u8 #:name "n")
        'uint64 (series '(1 2) #:dtype 'u64 #:name "n")
        'float32 (series '(1.5 2.0) #:dtype 'f32 #:name "n")
        'float64 (series '(1.5 2.0) #:name "n")
        'decimal (let ([s (wrap-series (series-slice prices 0 2))]) (series-rename s "n") s)
        'string (series '("x" "y") #:name "n")
        'boolean (series '(#t #f) #:name "n")
        'date (series (list (date 2024 1 1) (date 2024 1 2)) #:name "n")
        'time (series (list (time 1) (time 2)) #:name "n")
        'duration (series (list (microseconds 3600000000) (microseconds 7200000000)) #:name "n")
        'datetime (series (list (datetime 2024 1 1) (datetime 2024 1 2)) #:name "n")
        'zoned (wrap-series (series-cast (series (list (datetime 2024 1 1) (datetime 2024 1 2))
                                                 #:name "n")
                                         '(datetime microseconds "Europe/Paris")))
        'categorical (series '(x y) #:name "n")
        'enum (series '("x" "y") #:dtype '(enum x y) #:name "n")
        'null nulls
        'number-text number-text))

(define (and-op a b) (p-and a b))
(define (or-op a b) (p-or a b))
(define audit-operators
  (hash '+ p+ '- p- '* p* '/ p/ 'mod mod '= = '!= != '< < '> > '<= <= '>= >=
        'and and-op 'or or-op 'xor p-xor))

(define (row-series row)
  (match-define (list _ label _ ...) row)
  (hash-ref audit-fixtures label))

(define (row-operand row)
  (match-define (list _ _ _ operand _ ...) row)
  (decode operand))

(define (fixture-outcome label)
  (series-outcome (hash-ref audit-fixtures label)))

(define (run-row row)
  (match-define (list who _ side operand _ ...) row)
  (define s (row-series row))
  (define v (row-operand row))
  (run-outcome
   (list who)
   (match side
     ['unary (lambda () (p-not s))]
     ['series (lambda () ((hash-ref audit-operators who) s (hash-ref audit-fixtures operand)))]
     ['right (lambda () ((hash-ref audit-operators who) s v))]
     ['left (lambda () ((hash-ref audit-operators who) v s))])))
