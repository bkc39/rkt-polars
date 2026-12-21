#lang racket/base

(require racket/generic
         (only-in racket/contract/base ->i and/c contract-out)
         (only-in racket/list check-duplicates)
         syntax/parse/define
         (for-syntax racket/base)
         (only-in ffi/unsafe prop:cpointer)
         (only-in polars/private/bulk in-series)
         (only-in (submod polars/private/bulk internal) series-nested-value)
         (only-in polars/private/expr-core lazyframe-dropped)
         polars/private/foreign
         (only-in (submod polars/private/foreign internal) dataframe-column/who dataframe-select/who)
         (only-in polars/private/resource utf-8-name/c)
         polars/private/generic/dtype
         (only-in polars/private/dtype-spelling nested-dtype? nested-dtype-spec/c normalize-dtype)
         (only-in polars/private/generic/nested-build build-nested-series infer-values-dtype)
         polars/private/generic/printing)

(provide (except-out (all-defined-out) series series-of)
         (contract-out
          [series (->i ([elements (dtype) (series-elements/c dtype)])
                       (#:name [name utf-8-name/c]
                        #:dtype [dtype (and/c datetime-zone/c nested-dtype-spec/c)])
                       [result series?])]))

(define unset (gensym 'unset))

(define-generics has-ref
  (ref has-ref [key] #:columns [columns] #:rows [rows]))

(define-generics sized
  (len sized))

(define-generics has-shape
  (shape has-shape))

(define-generics has-dtype
  (dtype has-dtype))

(define-generics has-null-count
  (null-count has-null-count))

;; ---------------------------------------------------------------------------
;; the series wrapper

(struct series-rec (ptr)
  #:reflection-name 'series
  #:property prop:cpointer 0                ; marshals as a _Series-ptr
  #:property prop:owned-pointer 0
  #:property prop:custom-write (write-owned 'series series-dropped series->printed)
  #:property prop:sequence (lambda (s) (in-series s #:wrap wrap-series))
  #:methods gen:has-ref
  [(define (ref s [key unset] #:columns [columns unset] #:rows [rows unset])
     (series-ref* s key columns rows))]
  #:methods gen:sized
  [(define (len s) (series-len s))]
  #:methods gen:has-shape
  [(define (shape s) (list (series-len s)))]
  #:methods gen:has-dtype
  [(define (dtype s) (series-dtype s))]
  #:methods gen:has-null-count
  [(define (null-count s) (series-null-count s))])

(define series? series-rec?)
(define (wrap-series ptr) (series-rec ptr))
(define (null-series? v) (and (series? v) (eq? (series-dtype v) 'null)))

;; ---------------------------------------------------------------------------
;; the dataframe wrapper

(struct dataframe-rec (ptr)
  #:reflection-name 'dataframe
  #:property prop:cpointer 0
  #:property prop:owned-pointer 0
  #:property prop:custom-write
  (write-owned 'dataframe dataframe-dropped
               (lambda (d) (printed-or-placeholder 'dataframe (lambda () (dataframe->string/raw d)))))
  #:methods gen:has-ref
  [(define (ref d [key unset] #:columns [columns unset] #:rows [rows unset])
     (dataframe-ref* d key columns rows))]
  #:methods gen:sized
  [(define (len d) (dataframe-height d))]
  #:methods gen:has-shape
  [(define (shape d)
     (define-values (rows cols) (dataframe-shape d))
     (list rows cols))])

(define (dataframe? v) (dataframe-rec? v))
(define (wrap-dataframe ptr) (dataframe-rec ptr))

(define (column-problem present names)
  (cond
    [(for/first ([name (in-list names)] #:unless (member name present)) name)
     => (lambda (name) (format "~s not found" name))]
    [(check-duplicates names) => (lambda (name) (format "~s named more than once" name))]
    [else #f]))

;; ---------------------------------------------------------------------------
;; the lazyframe wrapper

(struct lazyframe-rec (ptr)
  #:reflection-name 'lazyframe
  #:property prop:cpointer 0
  #:property prop:owned-pointer 0
  #:property prop:custom-write
  (write-owned 'lazyframe lazyframe-dropped (lambda (lf) "#<lazyframe>")))

(define (lazyframe? v) (lazyframe-rec? v))
(define (wrap-lazyframe ptr) (lazyframe-rec ptr))

(define (frame? v) (or (dataframe? v) (lazyframe? v)))

(define-syntax-parse-rule (define-wrapped name:id wrap:expr reader:expr)
  (define name (procedure-rename (compose1 wrap reader) 'name)))

;; ---------------------------------------------------------------------------
;; dataframe-only accessors (plain functions guarded on dataframe?).

(define (guard-dataframe who d)
  (unless (dataframe? d)
    (error who "expected a dataframe, got ~v" d)))

(define (width d)  (guard-dataframe 'width d)  (dataframe-width d))
(define (height d) (guard-dataframe 'height d) (dataframe-height d))
(define (column-name d i)
  (guard-dataframe 'column-name d)
  (dataframe-column-name d i))
(define (column-names d)
  (guard-dataframe 'column-names d)
  (dataframe-column-names d))

(define (shape/values x) (apply values (shape x)))

;; ---------------------------------------------------------------------------
;; series: keyword constructor with dtype inference (see dtype.rkt)

(define (series-of who elements #:name name #:dtype [dtype #f])
  (define rows (if dtype elements (element-list elements)))
  (define canonical (if dtype (normalize-dtype dtype who) (infer-values-dtype who rows)))
  (cond
    [(nested-dtype? canonical)
     (wrap-series (build-nested-series who name canonical (element-list rows)))]
    [else
     (define ctor (dtype->constructor who canonical (vector? elements)))
     (wrap-series (ctor name (coerce-elements canonical elements)))]))

(define (series elements #:name [name ""] #:dtype [dtype #f])
  (series-of 'series elements #:name name #:dtype dtype))

;; ---------------------------------------------------------------------------
;; ref dispatch helpers (referenced by the struct methods above)

(define (series-ref* s key columns rows)
  (unless (eq? columns unset)
    (error 'ref "a series has no columns to select"))
  (unless (eq? rows unset)
    (error 'ref "series row slicing not supported"))
  (when (eq? key unset)
    (error 'ref "ref on a series requires an index"))
  (series-value 'ref s key
                #:read-nested (lambda (who s index)
                                (series-nested-value who s index #:wrap wrap-series))))

(define (column-name-at who d index)
  (define width (dataframe-width d))
  (unless (< index width)
    (raise-arguments-error who "column index out of range" "index" index "width" width))
  (dataframe-column-name d index))

(define (column->name d c)
  (cond
    [(string? c) c]
    [(exact-nonnegative-integer? c) (column-name-at 'ref d c)]
    [else (error 'ref "dataframe column selector must be a string or index, got ~v" c)]))

(define (dataframe-ref* d key columns rows)
  (unless (eq? rows unset)
    (error 'ref "dataframe row slicing not yet implemented"))
  (define sel
    (cond
      [(not (eq? columns unset)) columns]
      [(not (eq? key unset)) key]
      [else (error 'ref "ref on a dataframe requires a column key or #:columns")]))
  (cond
    [(list? sel)
     (define names (map (lambda (c) (column->name d c)) sel))
     (wrap-dataframe
      (dataframe-select/who 'ref d names
                            #:problem (lambda () (column-problem (dataframe-column-names d) names))))]
    [else
     (define name (column->name d sel))
     (wrap-series
      (dataframe-column/who 'ref d name
                            #:problem (lambda ()
                                        (column-problem (dataframe-column-names d) (list name)))))]))

(module+ internal
  (provide series-of))
