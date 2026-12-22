#lang racket/base

(require (prefix-in base: (only-in racket/base list-tail))
         (only-in racket/list check-duplicates)
         (only-in racket/match match)
         (only-in racket/contract/base
                  -> ->* ->i any/c contract-out flat-named-contract or/c rename-contract
                  unsupplied-arg?)
         (only-in polars/private/c-integer int64/c [size/c integer-size/c] uint8/c)
         (only-in polars/private/expr Expr-ptr? expr-drop-nulls expr-filter expr-lit-i64
                  null-behavior/c)
         (submod polars/private/expr-list internal)
         (only-in polars/private/generic/core series?)
         (only-in polars/private/generic/expr-util
                  ->col-expr ->operand-expr col-expr/c column-result/c column/c define-column-op
                  field-count/c field-names/c)
         (only-in polars/private/generic/operands series-through-expr)
         (only-in polars/private/generic/nested-namespace
                  define-nested-namespace eval-elements slice-bounds))

(provide (contract-out
          [list-head (->* (column/c) (list-length/c) column-result/c)]
          [list-tail list-tail/c]
          [list-slice (->* (column/c list-index/c) ((or/c #f list-length/c)) column-result/c)]
          [list-drop-nulls (-> column/c column-result/c)]
          [list-eval (-> column/c Expr-ptr? column-result/c)]
          [list-agg (-> column/c Expr-ptr? column-result/c)]
          [list-filter (-> column/c Expr-ptr? column-result/c)]
          [list-item (->* (column/c) (#:allow-empty boolean?) column-result/c)]
          [list-median (-> column/c column-result/c)]
          [list-std (->* (column/c) (#:ddof uint8/c) column-result/c)]
          [list-var (->* (column/c) (#:ddof uint8/c) column-result/c)]
          [list-arg-min (-> column/c column-result/c)]
          [list-arg-max (-> column/c column-result/c)]
          [list-shift (->* (column/c) (list-index/c) column-result/c)]
          [list-diff (->* (column/c) (#:n int64/c #:null-behavior null-behavior/c)
                          column-result/c)]
          [list->array (-> column/c size/c column-result/c)]
          [list->struct
           (->i ([x column/c])
                (#:fields [fields (or/c #f field-names/c (-> exact-nonnegative-integer? string?))]
                 #:upper-bound [upper-bound (or/c #f field-count/c)])
                #:pre/desc (fields upper-bound)
                (let ([bounded? (and (not (unsupplied-arg? upper-bound)) upper-bound #t)])
                  (cond
                    [(and (list? fields) bounded?)
                     "a list of #:fields fixes the width; it takes no #:upper-bound"]
                    [(list? fields) #t]
                    [bounded? #t]
                    [else "needs #:fields as a list of names, or #:upper-bound"]))
                [result column-result/c])]
          [element (-> Expr-ptr?)]))

(define-nested-namespace list)

(define size/c (flat-named-contract 'size/c integer-size/c))

(define (plain-list? x) (or (null? x) (pair? x)))

(define list-tail/c
  (rename-contract
   (->i ([x (or/c null? pair? series? col-expr/c)])
        ([n (x) (if (plain-list? x) exact-nonnegative-integer? list-length/c)])
        #:pre/desc (x n)
        (or (not (plain-list? x))
            (not (unsupplied-arg? n))
            "a list needs the number of elements to drop")
        [result (x) (if (plain-list? x) any/c column-result/c)])
   'list-tail/c))

(define (element) (expr-element/who 'element))

(define-column-op (list-drop-nulls e) (eval-elements expr-list-eval/who who e expr-drop-nulls))

(define-column-op (list-eval e evaluation)
  (expr-list-eval/who who e evaluation))

(define-column-op (list-agg e evaluation)
  (expr-list-agg/who who e evaluation))

(define-column-op (list-filter e predicate)
  (eval-elements expr-list-eval/who who e
                 (lambda (elements) (expr-filter elements predicate))))

(define-column-op (list-item e #:allow-empty [allow-empty #f])
  (expr-list-item/who who e allow-empty))

(define-column-op (list-median e) (expr-list-median/who who e))
(define-column-op (list-std e #:ddof [ddof 1]) (expr-list-std/who who e ddof))
(define-column-op (list-var e #:ddof [ddof 1]) (expr-list-var/who who e ddof))
(define-column-op (list-arg-min e) (expr-list-arg-min/who who e))
(define-column-op (list-arg-max e) (expr-list-arg-max/who who e))

(define-column-op (list-shift e [n 1])
  (expr-list-shift/who who e (->operand-expr who n)))

(define-column-op (list-diff e #:n [n 1] #:null-behavior [null-behavior 'ignore])
  (expr-list-diff/who who e n (if (eq? null-behavior 'drop) 1 0)))

(define-column-op (list-head e [n 5])
  (expr-list-slice/who who e (expr-lit-i64 0) (->operand-expr who n)))

(define (list-tail x [n 5])
  (define who 'list-tail)
  (define (tail e) (expr-list-tail/who who e (->operand-expr who n)))
  (cond
    [(plain-list? x) (base:list-tail x n)]
    [(series? x) (series-through-expr who x tail)]
    [else (tail (->col-expr who x))]))

(define-column-op (list-slice e offset [length #f])
  (define-values (from count) (slice-bounds who offset length))
  (expr-list-slice/who who e from count))

(define-column-op (list->array e width)
  (expr-list-to-array/who who e width))

(define (struct-field-names fields upper-bound)
  (match fields
    [(? list?) fields]
    [(? procedure?)
     (define names (build-list upper-bound fields))
     (match (check-duplicates names)
       [#f names]
       [twice (raise-arguments-error 'list->struct "#:fields gave a name twice" "name" twice)])]
    [#f (build-list upper-bound (lambda (i) (format "field_~a" i)))]))

(define-column-op (list->struct e #:fields [fields #f] #:upper-bound [upper-bound #f])
  (expr-list-to-struct/who who e (struct-field-names fields upper-bound)))
