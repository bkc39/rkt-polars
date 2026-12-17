#lang racket/base

(module+ test
  (require rackunit
           (only-in racket/contract exn:fail:contract:blame?)
           (only-in polars/private/foreign polars-null)
           (only-in polars/private/generic/construction-errors
                    buildable-leaf? common-kind leaf-check raise-construction))

  (define (refusal thunk)
    (with-handlers ([exn:fail? (lambda (e)
                                 (list (exn-message e) (exn:fail:contract? e)
                                       (exn:fail:contract:blame? e)))])
      (thunk)
      'returned))

  (test-case "a leaf is buildable only when a flat constructor builds it"
    (for ([leaf (in-list '(int8 int16 int32 int64 uint8 uint16 uint32 uint64 float32 float64
                           boolean string null date time categorical (enum a b)
                           (datetime microseconds #f) (datetime nanoseconds "UTC")
                           (duration milliseconds)))])
      (check-true (buildable-leaf? leaf) (format "~s" leaf)))
    (for ([leaf (in-list '(unknown binary binary-offset (decimal 10 2)
                           (todo parameterized-dtype-support object) (list int64)))])
      (check-false (buildable-leaf? leaf) (format "~s" leaf))))

  (test-case "a refusal is one contract-error line naming the verb and the position"
    (check-equal? (refusal (lambda () (raise-construction 'series #f "expected ~a" 'x)))
                  '("series: expected x" #t #f))
    (check-equal? (refusal (lambda () (raise-construction 'series '(list _) "given ~e" "~a")))
                  '("series: given \"~a\" at '(list _)" #t #f)))

  (test-case "values of two kinds name the first value and the first of another kind"
    (check-equal? (common-kind 'series '(1 2.5) #f) 'real)
    (check-equal? (refusal (lambda () (common-kind 'series '(1 2 "x" #t) #f)))
                  '("series: cannot infer a dtype from 1 beside \"x\"" #t #f))
    (check-equal? (refusal (lambda () (common-kind 'series '(1 #f) #f)))
                  '("series: cannot infer a dtype from 1 beside #f" #t #f)))

  (test-case "a null leaf takes only polars-null, which the check pass passes before it"
    (check-equal? (refusal (lambda () (leaf-check 'series 'null 1 '(list _))))
                  '("series: expected polars-null?, given 1 at '(list _)" #t #f))
    (check-equal? (leaf-check 'series 'null polars-null #f) polars-null)))
