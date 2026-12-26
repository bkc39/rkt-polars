#lang racket/base

(require (only-in racket/contract/base
                  ->i and/c contract-out flat-named-contract not/c or/c unsupplied-arg?)
         (only-in racket/match match)
         (only-in racket/string string-contains? string-replace)
         (only-in polars/private/c-integer int64/c)
         (only-in polars/private/dtype-spelling dtype-aliases)
         (only-in polars/private/expr Expr-ptr?)
         (only-in (submod polars/private/expr internal)
                  expr-date-range/who expr-datetime-range/who expr-int-range/who)
         (only-in polars/private/expr-core lit-integer/c time-unit/c)
         (only-in polars/private/generic/construction-errors integer-dtype-ranges)
         (only-in polars/private/generic/core series? unset)
         (only-in polars/private/generic/expr-util ->operand-expr col-expr/c)
         (only-in polars/private/generic/operands expr->series)
         (only-in polars/private/temporal temporal-value-dtype))

(define integer-bound/c
  (flat-named-contract 'integer-bound/c (or/c lit-integer/c col-expr/c)))

(define nonzero-int64/c
  (flat-named-contract 'nonzero-int64/c (and/c int64/c (not/c zero?))))

(define integer-dtype/c
  (flat-named-contract 'integer-dtype/c
                       (lambda (v)
                         (hash-has-key? integer-dtype-ranges (hash-ref dtype-aliases v #f)))))

(define (date-value? v)
  (match (temporal-value-dtype v)
    [(or 'date (list 'datetime _ _)) #t]
    [_ #f]))

(define date-bound/c
  (flat-named-contract 'date-bound/c (or/c date-value? col-expr/c)))

(define closed-ends/c (or/c 'both 'left 'right 'none))

(define (range-result/c eager)
  (if (or (unsupplied-arg? eager) (not eager)) Expr-ptr? series?))

(provide
 (contract-out
  [int-range
   (->i ([start-or-end integer-bound/c])
        ([end integer-bound/c]
         [step nonzero-int64/c]
         #:dtype [dtype integer-dtype/c]
         #:eager [eager boolean?])
        [result (eager) (range-result/c eager)])]
  [date-range
   (->i ([start date-bound/c] [end date-bound/c])
        ([interval string?] #:closed [closed closed-ends/c] #:eager [eager boolean?])
        [result (eager) (range-result/c eager)])]
  [datetime-range
   (->i ([start date-bound/c] [end date-bound/c])
        ([interval string?]
         #:closed [closed closed-ends/c]
         #:time-unit [time-unit (or/c #f time-unit/c)]
         #:time-zone [time-zone (or/c #f string?)]
         #:eager [eager boolean?])
        [result (eager) (range-result/c eager)])]))

(define (range-of who e eager)
  (if eager (expr->series who e) e))

(define (int-range start-or-end [end unset] [step 1] #:dtype [dtype 'int64] #:eager [eager #f])
  (define-values (from to) (if (eq? end unset) (values 0 start-or-end) (values start-or-end end)))
  (range-of 'int-range
            (expr-int-range/who 'int-range
                                (->operand-expr 'int-range from) (->operand-expr 'int-range to)
                                step
                                (symbol->string (hash-ref dtype-aliases dtype)))
            eager))

(define (normalized interval)
  (string-downcase (string-replace interval " " "")))

(define (date-range start end [interval "1d"] #:closed [closed 'both] #:eager [eager #f])
  (range-of 'date-range
            (expr-date-range/who 'date-range
                                 (->operand-expr 'date-range start)
                                 (->operand-expr 'date-range end)
                                 (normalized interval) closed)
            eager))

(define (unit-for interval)
  (and (string-contains? interval "ns") 'nanoseconds))

(define (datetime-range start end [interval "1d"] #:closed [closed 'both]
                        #:time-unit [time-unit #f] #:time-zone [time-zone #f] #:eager [eager #f])
  (define step (normalized interval))
  (range-of 'datetime-range
            (expr-datetime-range/who 'datetime-range
                                     (->operand-expr 'datetime-range start)
                                     (->operand-expr 'datetime-range end)
                                     step closed (or time-unit (unit-for step)) time-zone)
            eager))
