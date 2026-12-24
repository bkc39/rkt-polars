#lang racket/base

(require (only-in racket/list flatten)
         (only-in racket/match match)
         (only-in polars/tests/generic/operand-audit-nested-table
                  fixture-outcome nested-deviation-classes nested-deviations nested-deviations-path
                  nested-rows run-row)
         (only-in polars/tests/generic/operand-audit-record
                  alternative? audit error-kind-class python-alternatives raised? renamed?
                  series-outcome? short-circuit-class string-format-class))

(provide nested-audit)

(define (leafwise? label)
  (regexp-match? #rx"^(list|array)-" (symbol->string label)))

(define (null-cell? cell)
  (match cell
    ['null #t]
    [(list (list (? string?) 'null) ...) #t]
    [_ #f]))

(define (null-rows? outcome)
  (match outcome
    [(list 'series _ _ cells) (andmap null-cell? cells)]
    [_ #f]))

(define (leaf-form? row got)
  (match row
    [(list _ (? leafwise?) (not (or 'series 'columns)) (or (? real?) (? boolean?)) _ ...)
     (and (series-outcome? got) (alternative? row '(leaves) got))]
    [_ #f]))

(define (widened-outcome row python)
  (match (assq 'expression (python-alternatives row))
    [(list _ outcome) outcome]
    [#f python]))

(define (leaf-integers outcome)
  (match outcome
    [(list 'series _ _ cells) (filter exact-integer? (flatten cells))]
    [_ #f]))

(define classes
  (list
   (short-circuit-class fixture-outcome)
   (list 'result-name
         (string-append
          "the result takes the series' name on either side; Python's eager operator instead names "
          "it \"literal\" for a string left of + on a Struct series")
         renamed?)
   (list 'expression-form
         (string-append
          "a plain value beside a List or Array series runs the expression form, as Python's // "
          "does, and ours gives that form's column where Python's eager operator raises: any "
          "operator's integer or boolean, a value left of / and polars-null in a comparison (#442)")
         (lambda (row python got)
           (match row
             [(list _ (? leafwise?) (or 'left 'right) _ _ ...)
              (and (raised? python) (series-outcome? got) (alternative? row '(expression) got))]
             [_ #f])))
   (list 'leaf-dtype
         (string-append
          "a number beside a List or Array column combines with the leaves as with a flat column "
          "of them, giving Python's list.eval of the operator, where Python's own nested form "
          "widens a UInt8 leaf to Int32 and a Float32 one to Float64 (#442)")
         (lambda (row python got)
           (and (leaf-form? row got)
                (equal? (leaf-integers got) (leaf-integers (widened-outcome row python))))))
   (list 'leaf-wraps
         (string-append
          "leaf-dtype where the kept UInt8 or UInt16 leaf wraps around, as it does in Python's "
          "list.eval and beside a flat column, and Python's Int32 leaf does not (#442)")
         (lambda (row python got) (leaf-form? row got)))
   (list 'nested-value-refused
         (string-append
          "a plain list or hash beside a series is a contract error under every operator; Python's "
          "eager = and != alone take one, as a one-row literal, which ours do in an expression")
         (lambda (row python got)
           (match row
             [(list (or '= '!=) _ (or 'left 'right) (? pair?) _ ...)
              (and (series-outcome? python) (equal? got '(raises contract)))]
             [_ #f])))
   (list 'struct-null-operand
         (string-append
          "a struct over a null, or the reverse, in an expression is null rows, as Python's + and * "
          "of a null operand give, where Python casts the null to a flat Float64 and raises (#444)")
         (lambda (row python got)
           (match row
             [(or (list '/ 'null 'columns _ _ ...) (list '/ _ _ 'null _ ...))
              (and (raised? python) (null-rows? got))]
             [_ #f])))
   (list 'nested-struct-quotient
         (string-append
          "a struct with a struct field divides in an expression, as Python's eager operator "
          "divides it, where Python's expression raises (#444)")
         (lambda (row python got)
           (match row
             [(list '/ 'struct-nested 'columns 'struct-nested _ ...)
              (and (raised? python) (series-outcome? got))]
             [_ #f])))
   (list 'fault-458
         (string-append
          "a fault, #458: an eager / of struct series makes a string field that does not parse as "
          "a number null, where Python's cast raises")
         (lambda (row python got)
           (match row
             [(or (list '/ 'struct-mixed 'series _ _ ...) (list '/ _ 'series 'struct-mixed _ ...))
              (and (raised? python) (series-outcome? got))]
             [_ #f])))
   error-kind-class
   string-format-class))

(define nested-audit
  (audit nested-rows nested-deviation-classes nested-deviations nested-deviations-path run-row
         classes))
