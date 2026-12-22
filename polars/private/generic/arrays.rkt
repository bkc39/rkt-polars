#lang racket/base

(require (only-in racket/contract/base ->* ->i -> contract-out or/c unsupplied-arg?)
         (only-in polars/private/expr Expr-ptr? expr-lit-i64)
         (submod polars/private/expr-array internal)
         (only-in polars/private/generic/expr-util
                  ->operand-expr column-result/c column/c define-column-op)
         (only-in polars/private/generic/nested-namespace define-nested-namespace slice-bounds))

(provide (contract-out
          [arr-head arr-count/c]
          [arr-tail arr-count/c]
          [arr-slice arr-slice/c]
          [arr-eval (->* (column/c Expr-ptr?) (#:as-list boolean?) column-result/c)]
          [arr->list (-> column/c column-result/c)]))

(define-nested-namespace arr
  #:eval (lambda (who e evaluation) (expr-arr-eval/who who e evaluation #f))
  #:eval-to-list (lambda (who e evaluation) (expr-arr-eval/who who e evaluation #t)))

(define (as-array-needs-literals as-array . counts)
  (or (not (eq? as-array #t))
      (for/and ([count (in-list counts)])
        (or (unsupplied-arg? count) (not count) (exact-integer? count)))
      "#:as-array needs a literal offset and length"))

(define arr-count/c
  (->i ([x column/c])
       ([n arr-length/c] #:as-array [as-array boolean?])
       #:pre/desc (n as-array) (as-array-needs-literals as-array n)
       [result column-result/c]))

(define arr-slice/c
  (->i ([x column/c] [offset arr-index/c])
       ([length (or/c #f arr-length/c)] #:as-array [as-array boolean?])
       #:pre/desc (offset length as-array) (as-array-needs-literals as-array offset length)
       [result column-result/c]))

(define-column-op (arr->list e) (expr-arr-to-list/who who e))

(define-column-op (arr-head e [n 5] #:as-array [as-array #f])
  (expr-arr-slice/who who e (expr-lit-i64 0) (->operand-expr who n) as-array))

(define-column-op (arr-tail e [n 5] #:as-array [as-array #f])
  (expr-arr-tail/who who e (->operand-expr who n) as-array))

(define-column-op (arr-slice e offset [length #f] #:as-array [as-array #f])
  (define-values (from count) (slice-bounds who offset length))
  (expr-arr-slice/who who e from count as-array))

(define-column-op (arr-eval e evaluation #:as-list [as-list #f])
  (expr-arr-eval/who who e evaluation as-list))
