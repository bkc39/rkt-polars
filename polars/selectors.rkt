#lang racket/base

(require racket/contract/base
         (only-in racket/string string-join)
         (only-in polars/private/c-integer int64/c nonnegative-int64/c)
         (only-in polars/private/column-pattern ->column-pattern column-pattern/c)
         (only-in polars/private/compat-dtype time-zone-name/c)
         (only-in polars/private/expr expr-all expr-drop)
         (only-in polars/private/expr-core dtype-spec? selector? time-unit/c)
         (only-in (submod polars/private/expr-core internal)
                  as-selector column-spec/c dtypes-col expr-exclude/who)
         (only-in (submod polars/private/expr-selectors internal)
                  selector-array-selector/who selector-by-index-selector/who
                  selector-by-name-selector/who selector-datetime-selector/who
                  selector-difference/who selector-dtype-family-selector/who
                  selector-duration-selector/who selector-list-selector/who
                  selector-matches-selector/who selector-union/who)
         (only-in polars/private/generic/core dataframe?)
         (only-in polars/private/generic/expr-util define-named spliced spliced/c)
         (only-in polars/private/generic/reshape selected-names)
         (only-in polars/private/resource utf-8-name/c with-release)
         syntax/parse/define)

(define time-units/c (or/c #f time-unit/c (listof time-unit/c)))
(define zone-choice/c (or/c #f "*" time-zone-name/c))
(define columns/c (or/c selector? column-spec/c))

(define-syntax-parse-rule (define-dtype-selectors [name:id dtype:expr ...] ...)
  (begin
    (define (name) (as-selector (dtypes-col 'name (list dtype ...)))) ...
    (provide (contract-out [name (-> selector?)] ...))))

(define-syntax-parse-rule (define-family-selectors name:id ...)
  (begin
    (define (name) (selector-dtype-family-selector/who 'name (symbol->string 'name))) ...
    (provide (contract-out (rename name name (-> selector?)) ...))))

(define-dtype-selectors
  [binary 'binary]
  [boolean 'boolean]
  [date 'date]
  [time 'time])

(define-family-selectors
  categorical decimal enum float integer nested numeric signed-integer struct temporal
  unsigned-integer)

(provide
 selector?
 (contract-out
  [all (-> selector?)]
  [empty (-> selector?)]
  [string (->* () (#:include-categorical boolean?) selector?)]
  (rename list-columns list (->* () ((or/c #f selector?)) selector?))
  [array (->* () ((or/c #f selector?) #:width (or/c #f nonnegative-int64/c)) selector?)]
  [datetime (->* ()
                 (#:time-unit time-units/c
                  #:time-zone (or/c zone-choice/c (listof zone-choice/c)))
                 selector?)]
  [duration (->* () (#:time-unit time-units/c) selector?)]
  [first (->* () (#:strict boolean?) selector?)]
  [last (->* () (#:strict boolean?) selector?)]
  [exclude (-> columns/c columns/c ... selector?)]
  [by-dtype (-> dtype-spec? ... selector?)]
  [by-index (->* () (#:require-all boolean?) #:rest (spliced/c int64/c) selector?)]
  [by-name (->* () (#:require-all boolean?) #:rest (spliced/c utf-8-name/c) selector?)]
  [alpha (->* () (#:ascii-only boolean? #:ignore-spaces boolean?) selector?)]
  [alphanumeric (->* () (#:ascii-only boolean? #:ignore-spaces boolean?) selector?)]
  [digit (->* () (#:ascii-only boolean?) selector?)]
  [contains (-> string? string? ... selector?)]
  [starts-with (-> string? string? ... selector?)]
  [ends-with (-> string? string? ... selector?)]
  [matches (-> column-pattern/c selector?)]
  [expand-selector (-> dataframe? selector? (listof string?))]))

(define (all) (as-selector (expr-all)))
(define (empty) (by-dtype))

(define (by-dtype . dtypes)
  (as-selector (dtypes-col 'by-dtype dtypes)))

(define (string #:include-categorical [include-categorical #f])
  (define (strings) (as-selector (dtypes-col 'string '(string))))
  (cond
    [include-categorical
     (with-release ([texts (strings) expr-drop]
                    [categoricals (categorical) expr-drop])
       (selector-union/who 'string texts categoricals))]
    [else (strings)]))

(define-named (list-columns list [inner #f])
  (selector-list-selector/who 'list inner))

(define (array [inner #f] #:width [width #f])
  (selector-array-selector/who 'array inner (or width -1)))

(define (choices v)
  (if (list? v) v (list v)))

(define all-units '(nanoseconds microseconds milliseconds))

(define (time-unit-bits units)
  (for/fold ([bits 0]) ([unit (in-list (if units (choices units) all-units))])
    (bitwise-ior bits (case unit [(nanoseconds) 1] [(microseconds) 2] [(milliseconds) 4]))))

(define (datetime #:time-unit [units #f] #:time-zone [zones '("*" #f)])
  (define zone-choices (choices zones))
  (define any-zone? (and (member "*" zone-choices) #t))
  (define named (filter (lambda (zone) (and zone (not (equal? zone "*")))) zone-choices))
  (selector-datetime-selector/who 'datetime (time-unit-bits units) named any-zone?
                                  (and (memq #f zone-choices) #t)))

(define (duration #:time-unit [units #f])
  (selector-duration-selector/who 'duration (time-unit-bits units)))

(define (by-index #:require-all [require-all #t] . indices)
  (selector-by-index-selector/who 'by-index (spliced indices) require-all))

(define (first #:strict [strict #t])
  (selector-by-index-selector/who 'first '(0) strict))

(define (last #:strict [strict #t])
  (selector-by-index-selector/who 'last '(-1) strict))

(define (by-name #:require-all [require-all #t] . names)
  (selector-by-name-selector/who 'by-name (spliced names) require-all))

(define (matches pattern)
  (selector-matches-selector/who 'matches (->column-pattern pattern)))

(define (one-of literals)
  (string-join (map regexp-quote literals) "|" #:before-first "(" #:after-last ")"))

(define (contains . substrings)
  (selector-matches-selector/who 'contains (one-of substrings)))

(define (starts-with . prefixes)
  (selector-matches-selector/who 'starts-with (string-append "^" (one-of prefixes))))

(define (ends-with . suffixes)
  (selector-matches-selector/who 'ends-with (string-append (one-of suffixes) "$")))

(define (made-of who . classes)
  (selector-matches-selector/who who (string-append "^[" (apply string-append classes) "]+$")))

(define (letters ascii-only)
  (if ascii-only "a-zA-Z" "\\p{Alphabetic}"))
(define (digits ascii-only)
  (if ascii-only "0-9" "\\d"))
(define (spaces ignore-spaces)
  (if ignore-spaces " " ""))

(define (alpha #:ascii-only [ascii-only #f] #:ignore-spaces [ignore-spaces #f])
  (made-of 'alpha (letters ascii-only) (spaces ignore-spaces)))

(define (alphanumeric #:ascii-only [ascii-only #f] #:ignore-spaces [ignore-spaces #f])
  (made-of 'alphanumeric (letters ascii-only) (digits ascii-only) (spaces ignore-spaces)))

(define (digit #:ascii-only [ascii-only #f])
  (made-of 'digit (digits ascii-only)))

(define (exclude . columns)
  (for/fold ([kept (all)]) ([column (in-list columns)])
    (with-release ([wider kept expr-drop])
      (if (selector? column)
          (selector-difference/who 'exclude wider column)
          (expr-exclude/who 'exclude wider (list column))))))

(define (expand-selector df selector)
  (selected-names 'expand-selector df selector))
