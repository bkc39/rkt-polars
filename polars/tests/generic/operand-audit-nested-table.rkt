#lang racket/base

(require racket/runtime-path
         (only-in racket/list make-list)
         (only-in racket/match match match-define)
         (only-in polars col column-names dataframe first lit ref select)
         (only-in polars/private/generic/core series)
         (only-in polars/private/generic/operators p-not)
         (only-in polars/tests/generic/nested-fixtures record-value)
         (only-in polars/tests/generic/operand-audit-record
                  decode read-deviations read-outcomes run-outcome series-outcome)
         (only-in polars/tests/generic/operand-audit-table audit-operators))

(provide fixture-outcome
         nested-deviation-classes
         nested-deviations
         nested-deviations-path
         nested-rows
         nested-series-outcomes
         python-polars-version
         run-row)

(define-runtime-path table-path "operand-audit-nested.rktd")
(define-runtime-path nested-deviations-path "operand-deviations-nested.rktd")

(define-values (python-polars-version nested-series-outcomes nested-rows)
  (read-outcomes table-path))
(define-values (nested-deviation-classes nested-deviations)
  (read-deviations nested-deviations-path))

(define frame-rows 3)

(define fixtures
  (for/hasheq ([entry (in-list nested-series-outcomes)])
    (match-define (list label (list 'series name dtype cells)) entry)
    (values label (list dtype (for/list ([v (in-list cells)]) (record-value v dtype))))))

(define (fixture label #:name [name "n"])
  (match-define (list dtype cells) (hash-ref fixtures label))
  (series cells #:dtype dtype #:name name))

(define (fixture-outcome label)
  (series-outcome (fixture label)))

;; A one-row fixture is repeated and read by `first`, which broadcasts.
(define (fixture-column label name)
  (match (hash-ref fixtures label)
    [(list dtype (list cell))
     (values (series (make-list frame-rows cell) #:dtype dtype #:name name) (first (col name)))]
    [_ (values (fixture label #:name name) (col name))]))

(define (only-column frame)
  (match-define (list name) (column-names frame))
  (ref frame name))

(define (run-row row)
  (match-define (list who label side operand _ ...) row)
  (define op (hash-ref audit-operators who #f))
  (define s (fixture label))
  (define v (decode operand))
  (define (selected e) (only-column (select (dataframe s) e)))
  (run-outcome
   (list who 'select)
   (match side
     ['unary (lambda () (p-not s))]
     ['series (lambda () (op s (fixture operand)))]
     ['right (lambda () (op s v))]
     ['left (lambda () (op v s))]
     ['columns
      (define-values (a ea) (fixture-column label "n"))
      (define-values (b eb) (fixture-column operand "m"))
      (lambda () (only-column (select (dataframe a b) (op ea eb))))]
     ['column-right (lambda () (selected (op (col "n") (lit v))))]
     ['column-left (lambda () (selected (op (lit v) (col "n"))))])))
