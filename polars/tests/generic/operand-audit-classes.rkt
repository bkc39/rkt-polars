#lang racket/base

(require (only-in racket/match == match match-define)
         (only-in polars/private/foreign series-dtype)
         (only-in polars/tests/generic/operand-audit-record
                  alternative? audit error-kind-class raised? renamed? series-outcome?
                  short-circuit-class string-format-class)
         (only-in polars/tests/generic/operand-audit-table
                  audit-rows deviation-classes deviations deviations-path fixture-outcome
                  row-operand row-series run-row)
         (only-in polars/private/generic/operands operand-action)
         (only-in (submod polars/private/generic/operands internal) expression-action?))

(provide flat-audit)

(define (label-kind label)
  (match label
    [(or 'date 'time 'duration 'datetime 'zoned) 'temporal]
    [(or 'int64 'int32 'uint8 'uint64 'float32 'float64 'decimal 'boolean) 'number]
    [(or 'string 'number-text) 'string]
    [_ label]))

(define (value-kind v)
  (match v
    [(list (or 'date 'time 'datetime 'moment 'duration-us) _ ...) 'temporal]
    ['null 'null]
    [(or (? real?) (? boolean?)) 'number]
    [(or (? string?) (? symbol?)) 'string]
    [_ 'other]))

(define (kinds row)
  (match row
    [(list _ label 'series other _ ...) (list (label-kind label) (label-kind other))]
    [(list _ label 'unary _ _ ...) (list (label-kind label) 'none)]
    [(list _ label _ v _ ...) (list (label-kind label) (value-kind v))]))

(define (kinds-are? row a b)
  (match (kinds row)
    [(or (list (== a) (== b)) (list (== b) (== a))) #t]
    [_ #f]))

(define (result-kind outcome)
  (match outcome
    [(list 'series _ (or 'date 'time (list (or 'datetime 'duration) _ ...)) _) 'temporal]
    [(list 'series _ 'string _) 'string]
    [(list 'series _ (or 'null 'categorical (list 'enum _ ...)) _) 'other]
    [(list 'series _ _ _) 'number]
    [(list 'value (? string?)) 'text]
    [(list 'raises _) 'raised]
    [_ 'other]))

(define (rule-expression? row)
  (match row
    [(list (and op (not (or 'and 'or 'xor 'not))) _ (and side (or 'left 'right)) _ _ ...)
     (expression-action? (operand-action op (series-dtype (row-series row)) (row-operand row) side))]
    [_ #f]))

(define (past-int64? row)
  (match row
    [(list _ label (or 'left 'right) (? exact-integer? v) _ ...)
     (not (or (<= (- (expt 2 63)) v (sub1 (expt 2 63)))
              (and (eq? label 'uint64) (<= 0 v (sub1 (expt 2 64))))))]
    [_ #f]))

(define (null-by-null? row)
  (match row
    [(list _ 'null _ 'null _ ...) #t]
    [_ #f]))

(define (op-of row)
  (match-define (list op _ ...) row)
  op)

(define classes
  (list
   (short-circuit-class fixture-outcome)
   (list 'result-name
         (string-append
          "the result takes the series' name on either side; Python's eager operator instead names "
          "it \"literal\" for a plain value left of +, -, * or / on a Decimal series, left of * on "
          "a Duration series, and for a string left of +")
         renamed?)
   (list 'expression-form
         (string-append
          "the rule table sends the operand to the expression form, (op (col name) (lit v)), and "
          "ours gives that form's outcome where Python's eager operator gives another: a plain "
          "operand beside a Null, Enum or Decimal series, an integer past the dtype's range, a "
          "string on the left of + and polars-null")
         (lambda (row python got) (and (rule-expression? row) (alternative? row '(expression) got))))
   (list 'integer-division
         "/ of integer operands (integer, Boolean or Null) is floor division, and ours gives Python's // (#65)"
         (lambda (row python got)
           (and (eq? (op-of row) '/) (not (null-by-null? row))
                (alternative? row '(floor floor-expression) got))))
   (list 'eager-raises
         (string-append
          "Python's eager operator raises where its expression form gives a series, and ours gives "
          "that series: and, or and xor of a Boolean series with polars-null, + and the ordering "
          "comparisons of a Boolean series with a boolean, and a duration over a duration series")
         (lambda (row python got)
           (and (raised? python) (series-outcome? got) (alternative? row '(expression) got))))
   error-kind-class
   string-format-class
   (list 'bitwise
         "Python's & | ^ ~ are bitwise on an integer series; ours refuse one"
         (lambda (row python got)
           (match row
             [(list (or 'and 'or 'xor 'not) (or 'int64 'int32 'uint8 'uint64) _ ...)
              (and (series-outcome? python) (raised? got))]
             [_ #f])))
   (list 'past-int64
         (string-append
          "an integer past Int64 is a contract error beside a series other than UInt64 or "
          "Decimal, as Python's eager operator raises OverflowError beside most dtypes, but "
          "Python's gives a series for / of an integer, Boolean or Null series and for * and / of a "
          "Duration series")
         (lambda (row python got)
           (and (past-int64? row) (series-outcome? python) (equal? got '(raises contract)))))
   (list 'temporal-physical
         (string-append
          "Python's eager operator reads a temporal operand beside a number or a Boolean by its "
          "physical integer and gives a number or a Boolean; ours raise")
         (lambda (row python got)
           (and (kinds-are? row 'temporal 'number) (eq? (result-kind python) 'number)
                (raised? got))))))

(define flat-audit
  (audit audit-rows deviation-classes deviations deviations-path run-row classes))
