#lang racket/base

(module+ test
  (require rackunit
           (only-in racket/match match match-define)
           (only-in polars/tests/generic/operand-audit-nested-classes nested-audit)
           (only-in polars/tests/generic/operand-audit-nested-table
                    fixture-outcome nested-rows nested-series-outcomes python-polars-version)
           (only-in polars/tests/generic/operand-audit-record
                    audit-classes audit-row-key check-audit classify))

  (test-case "the fixtures are Python 1.42.1's series"
    (check-equal? python-polars-version "1.42.1")
    (for ([entry (in-list nested-series-outcomes)])
      (match-define (list label want) entry)
      (check-equal? (fixture-outcome label) want (format "fixture ~a" label))))

  (define strays (check-audit nested-audit))

  (define python-panics
    (for/list ([row (in-list nested-rows)]
               #:when (match row
                        [(list _ _ _ _ (list _ '(raises PanicException)) _ ...) #t]
                        [_ #f]))
      (audit-row-key row)))

  (test-case "every error names its operator, but the panics Python has too"
    (check-equal? (map car strays) python-panics)
    (for ([stray (in-list strays)])
      (match-define (list key message) stray)
      (check-regexp-match #rx"polars panicked: not implemented for dtype (Null|Boolean)$" message
                          (format "~s" key))))

  (test-case "each class refuses an outcome of another kind"
    (define rows-by-key
      (for/hash ([row (in-list nested-rows)]) (values (audit-row-key row) row)))
    (for ([forged
           (list
            (list '(+ list-int64 right 2) '(raises polars) 'error-kind)
            (list '(+ list-int64 right 2) '(series "n" (list int64) ((-5 4) (5) null))
                  'expression-form)
            (list '(+ list-int64 right 2) '(series "n" (list int64) ((-5 4) (3) null)) #f)
            (list '(+ list-int64 series list-int64) '(series "n" (list int64) ((-7 2) (3) null)) #f)
            (list '(+ list-uint8 right 2) '(series "n" (list uint8) ((2 252) (null) (7)))
                  'leaf-dtype)
            (list '(+ list-uint8 right 2) '(series "n" (list uint8) ((2 252) (null) (8))) #f)
            (list '(+ list-uint8 right 2) '(series "n" (list int64) ((2 252) (null) (7))) #f)
            (list '(* list-uint8 right 2) '(series "n" (list uint8) ((0 244) (null) (10)))
                  'leaf-wraps)
            (list '(* list-uint8 right 2) '(series "n" (list uint8) ((0 255) (null) (10))) #f)
            (list '(+ struct-int64 left "x") '(series "n" string ("x{-7,9}" "x{3,0}" null))
                  'result-name)
            (list '(+ struct-int64 left "x") '(series "n" string ("x{-7,9}" "x{3,1}" null)) #f)
            (list '(= list-int64 right (1 2)) '(raises contract) 'nested-value-refused)
            (list '(= list-int64 right (1 2)) '(raises polars) #f)
            (list '(= list-int64 right (1 2)) '(series "n" boolean (#t #f null)) #f)
            (list '(/ struct-one column-right null)
                  '(series "n" (struct ("x" float64)) ((("x" null)) (("x" null)) (("x" null))))
                  'struct-null-operand)
            (list '(/ struct-one column-right null)
                  '(series "n" (struct ("x" float64)) ((("x" 0.0)) (("x" null)) (("x" null)))) #f)
            (list '(/ struct-one column-right 2)
                  '(series "n" (struct ("x" float64)) (null null null)) #f)
            (list '(/ struct-nested series struct-nested) '(raises polars) #f)
            (list '(/ struct-mixed columns struct-mixed)
                  '(series "n" (struct ("x" float64) ("y" float64)) (null null null)) #f)
            (list '(mod list-int64 left "x") '(series "n" (list string) (("x" "x") ("x") null)) #f)
            (list '(and list-int64 left 2) '(series "n" (list int64) ((-7 2) (3) null))
                  'racket-short-circuit)
            (list '(and list-int64 right 2) '(series "n" (list int64) ((-7 2) (3) null)) #f)
            (list '(or list-int64 left (1 2)) '(value (1 2)) 'racket-short-circuit))])
      (match-define (list key got class) forged)
      (check-equal? (classify (audit-classes nested-audit) (hash-ref rows-by-key key) got) class
                    (format "~s gives ~s" key got)))))
