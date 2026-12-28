#lang racket/base

(require racket/match
         syntax/parse/define
         (only-in racket/contract/base
                  -> ->* ->i any/c contract-name contract-out flat-contract-predicate
                  flat-named-contract get/build-late-neg-projection listof none/c or/c
                  unsupplied-arg?)
         (only-in racket/contract/combinator make-flat-contract)
         (prefix-in base: racket/base)
         (except-in racket/list drop)
         (only-in racket/list [drop list-drop])
         (only-in racket/contract/base contract-out)
         polars/private/foreign
         (only-in (submod polars/private/foreign internal)
                  dataframe-drop-columns/who dataframe-rename/who dataframe-with-column/who
                  series-rename/who)
         polars/private/expr
         (only-in (submod polars/private/expr internal)
                  collect-plan/who expr-unique/who lazyframe-collect/who)
         (only-in (submod polars/private/foreign internal)
                  dataframe-drop-nulls/who dataframe-head/who dataframe-slice/who
                  dataframe-tail/who dataframe-unique/who series-drop-nulls/who series-head/who
                  named series-reverse/who series-slice/who series-tail/who series-unique/who)
         (only-in polars/private/resource utf-8-name->string utf-8-name/c with-release)
         (only-in polars/private/expr-core explain/c lazyframe-explain/who selector?)
         polars/private/generic/core
         (only-in polars/private/c-integer int64/c size/c)
         (only-in polars/private/dtype-spelling cast-target/c)
         (only-in polars/private/generic/expr-util ->col-expr col-expr/c spliced)
         (only-in polars/private/generic/operands series-through-expr))

(provide (except-out (all-defined-out) cast clone-series define-frame-verb explain head tail slice
                     drop pivot unique
                     unpivot group-by agg rename rename! with-column)
         (contract-out
          [cast (-> (or/c Expr-ptr? series? string?) cast-target/c (or/c Expr-ptr? series?))]
          [head (-> rows-source/c size/c any/c)]
          [tail (-> rows-source/c size/c any/c)]
          [unique (->i ([x (or/c series? dataframe? col-expr/c)])
                       (#:maintain-order
                        [maintain-order (x) (if (dataframe? x) column-only/c boolean?)])
                       [result (x) (cond [(series? x) series?]
                                         [(dataframe? x) dataframe?]
                                         [else Expr-ptr?])])]
          [slice (-> rows-source/c int64/c size/c any/c)]
          [drop (->i ([x (or/c dataframe? list?)]
                      [arg (x) (if (dataframe? x) column-names/c any/c)])
                     [result any/c])]
          [pivot (->* (dataframe? #:on column-names/c
                                  #:index column-names/c
                                  #:values column-names/c)
                      (#:agg (or/c #f 'none 'first 'sum 'min 'max 'mean 'count))
                      dataframe?)]
          [unpivot (-> dataframe? #:on column-names/c #:index column-names/c dataframe?)]
          [with-column (-> dataframe? series? dataframe?)]
          [rename! (-> series? utf-8-name/c void?)]
          [group-by (-> (or/c dataframe? lazyframe?) col-expr/c col-expr/c ... grouped?)]
          [agg (-> grouped? Expr-ptr? ... (or/c dataframe? lazyframe?))]
          (rename rename rename (->i ([x (or/c series? dataframe?)] [a utf-8-name/c])
                                     ([b utf-8-name/c])
                                     #:pre/desc (x b)
                                     (or (series? x) (not (unsupplied-arg? b))
                                         "renaming a dataframe column needs old and new names")
                                     [result (or/c series? dataframe?)]))
          [explain (explain/c lazyframe?)]))

(define column-names/c
  (let* ([one/c (or/c utf-8-name/c selector?)]
         [many/c (listof one/c)]
         [either/c (or/c one/c many/c)]
         [one-projection (get/build-late-neg-projection one/c)]
         [many-projection (get/build-late-neg-projection many/c)])
    (make-flat-contract
     #:name (contract-name either/c)
     #:first-order (flat-contract-predicate either/c)
     #:late-neg-projection
     (lambda (blame)
       (define check-one (one-projection blame))
       (define check-many (many-projection blame))
       (lambda (v party) ((if (list? v) check-many check-one) v party))))))

(define column-only/c (flat-named-contract 'column-only/c none/c))

(define rows-source/c (or/c series? dataframe? lazyframe? Expr-ptr?))

(define (column-height-problem d s)
  (define height (dataframe-height d))
  (define n (series-len s))
  (and (not (memv n (list height 1)))
       (positive? (dataframe-width d))
       (format "unable to add a column of length ~a to a DataFrame of height ~a" n height)))

(define (rename-problem d old new)
  (define present (dataframe-column-names d))
  (cond
    [(column-problem present (list old)) => values]
    [(member new present) (format "column '~a' is duplicate" new)]
    [else #f]))

(define (collect-frame who d extend)
  (wrap-dataframe (collect-plan/who who d extend)))

(define (extend-frame who x extend)
  (if (dataframe? x) (collect-frame who x extend) (wrap-lazyframe (extend x))))

(define (filter . args)
  (match args
    [(list (? dataframe? d) (? Expr-ptr? pred))
     (collect-frame 'filter d (lambda (plan) (lazyframe-filter plan pred)))]
    [(list (? dataframe? d) (? series? mask))
     (with-release ([predicate (expr-lit-series mask) expr-drop])
       (collect-frame 'filter d (lambda (plan) (lazyframe-filter plan predicate))))]
    [(list (? lazyframe? lf) (? Expr-ptr? pred))
     (wrap-lazyframe (lazyframe-filter lf pred))]
    [(list (? Expr-ptr? e) (? Expr-ptr? pred))
     (expr-filter e pred)]   ; column-level filter; length-changing, use in select
    [_ (apply base:filter args)]))

(define-syntax-parse-rule (define-frame-verb (verb:id x:id arg:id ...)
                           series-op:id dataframe-op:id
                           [test:expr result:expr] ...)
  (define (verb x arg ...)
    (cond [(series? x)    (wrap-series    (series-op 'verb x arg ...))]
          [(dataframe? x) (wrap-dataframe (dataframe-op 'verb x arg ...))]
          [test result] ...)))

(define-frame-verb (head x n) series-head/who dataframe-head/who
  [(lazyframe? x) (wrap-lazyframe (lazyframe-head x n))]
  [else           (expr-head x #:n n)])

(define-frame-verb (tail x n) series-tail/who dataframe-tail/who
  [(lazyframe? x) (wrap-lazyframe (lazyframe-tail x n))]
  [else           (expr-tail x #:n n)])

(define-frame-verb (slice x offset length) series-slice/who dataframe-slice/who
  [(lazyframe? x) (wrap-lazyframe (lazyframe-slice x offset length))]
  [else           (expr-slice x offset length)])

(define (unique x #:maintain-order [maintain-order #f])
  (define (distinct e) (expr-unique/who 'unique e maintain-order))
  (cond
    [(dataframe? x) (wrap-dataframe (dataframe-unique/who 'unique x))]
    [(and (series? x) (not maintain-order)) (wrap-series (series-unique/who 'unique x))]
    [(series? x) (series-through-expr 'unique x distinct)]
    [else (distinct (->col-expr 'unique x))]))

(define-frame-verb (drop-nulls x) series-drop-nulls/who dataframe-drop-nulls/who
  [(Expr-ptr? x) (expr-drop-nulls x)]
  [else (error 'drop-nulls "expected a series, dataframe, or Expr, got ~v" x)])

(define (reverse x)
  (cond [(series? x)   (wrap-series (series-reverse/who 'reverse x))]
        [(Expr-ptr? x) (expr-reverse x)]
        [(list? x)     (base:reverse x)]
        [else (error 'reverse "expected a series, Expr, or list, got ~v" x)]))

;; --- dataframe column operations --------------------------------------------

;; Coerce select/with-columns specs into a flat Expr list: an Expr passes
;; through, a string/index is lifted via (col ...), a series is the column it
;; holds, a list splices.
(define (specs->exprs who d specs)
  (define (spec->expr s)
    (cond [(Expr-ptr? s) s]
          [(string? s) (col s)]
          [(series? s) (expr-lit-series s)]
          [(not (dataframe? d)) (error who "expected a column name, series, or Expr, got ~e" s)]
          [(exact-nonnegative-integer? s) (col (column-name-at who d s))]
          [else (error who "expected a column name, index, series, or Expr, got ~e" s)]))
  (map spec->expr (spliced specs)))

;; select: project / derive columns -> dataframe (Polars df.select).  Variadic
;; and expression-aware: each argument is a column name, index, an Expr, or a
;; list thereof.  Always a dataframe.
(define (select d . specs)
  (cond
    [(dataframe? d)
     (collect-frame 'select d (lambda (plan) (lazyframe-select plan (specs->exprs 'select d specs))))]
    [(lazyframe? d)
     (wrap-lazyframe (lazyframe-select d (specs->exprs 'select d specs)))]
    [else (error 'select "expected a dataframe or lazyframe, got ~v" d)]))

;; with-columns: add/replace columns in one pass (Polars df.with_columns).
;; Same variadic, expression-aware specs as select, but keeps the existing
;; columns and appends the (typically aliased) derived ones.
(define (with-columns d . specs)
  (cond
    [(dataframe? d)
     (collect-frame 'with-columns d
                    (lambda (plan) (lazyframe-with-columns plan (specs->exprs 'with-columns d specs))))]
    [(lazyframe? d)
     (wrap-lazyframe (lazyframe-with-columns d (specs->exprs 'with-columns d specs)))]
    [else (error 'with-columns "expected a dataframe or lazyframe, got ~v" d)]))

(define (selected-names who d selector)
  (define (plan lf) (lazyframe-select lf (list selector)))
  (with-release ([picked (collect-plan/who who d plan) dataframe-drop])
    (dataframe-column-names picked)))

;; A selector may repeat a name; a repeated plain name stays repeated, an error.
(define (->column-names who d columns)
  (define specs (if (list? columns) columns (list columns)))
  (define (spec->names spec)
    (if (selector? spec) (selected-names who d spec) (list (utf-8-name->string spec))))
  (define names (remove-duplicates (append-map spec->names specs)))
  (define plain (map utf-8-name->string (filter-not selector? specs)))
  (match (check-duplicates plain)
    [#f names]
    [repeated (append names (list repeated))]))

(define (drop x arg)
  (cond
    [(dataframe? x)
     (define names (->column-names 'drop x arg))
     (wrap-dataframe
      (dataframe-drop-columns/who
       'drop x names
       #:problem (lambda () (column-problem (dataframe-column-names x) names))))]
    [else (list-drop x arg)]))

(define (with-column d s)
  (wrap-dataframe
   (dataframe-with-column/who 'with-column d s
                              #:problem (lambda () (column-height-problem d s)))))

(define (cast x dtype)
  (cond [(Expr-ptr? x) (expr-cast-to 'cast x dtype)]
        [(series? x)   (wrap-series (series-cast-to 'cast x dtype))]
        [else          (expr-cast-to 'cast (col x) dtype)]))

(define (pivot d #:on on #:index index #:values values #:agg [agg 'first])
  (wrap-dataframe (pivot-frame 'pivot d (->column-names 'pivot d on)
                               (->column-names 'pivot d index)
                               (->column-names 'pivot d values) agg)))

(define (unpivot d #:on on #:index index)
  (wrap-dataframe (unpivot-frame 'unpivot d
                                 (and (not (null? on)) (->column-names 'unpivot d on))
                                 (->column-names 'unpivot d index))))

;; --- group-by / agg: the deferred, threading-compatible group handle --------
(struct grouped (frame keys) #:reflection-name 'grouped)

(define (group-by frame . keys)
  (grouped frame keys))

(define (agg g . agg-exprs)
  (define frame (grouped-frame g))
  (define keys (grouped-keys g))
  ;; dispatch on whether the grouped frame is eager or lazy
  (if (lazyframe? frame)
      (wrap-lazyframe (lazyframe-group-by-agg frame keys agg-exprs))
      (collect-frame 'agg frame (lambda (plan) (lazyframe-group-by-agg plan keys agg-exprs)))))

;; --- lazy: a DataFrame's deferred query plan, and back ----------------------
(define (lazy d)
  (guard-dataframe 'lazy d)
  (wrap-lazyframe (dataframe-lazy d)))

(define (collect lf)
  (unless (lazyframe? lf)
    (error 'collect "expected a lazyframe, got ~v" lf))
  (wrap-dataframe (lazyframe-collect/who 'collect lf)))

(define (explain lf #:optimized [optimized #t] #:format [format 'plain])
  (lazyframe-explain/who 'explain lf #:optimized optimized #:format format))

;; --- clone / rename ---------------------------------------------------------
(define (clone-series who s)
  (wrap-series (series-slice/who who s 0 (series-len s))))

(define (series-clone s)
  (clone-series 'series-clone s))

(define (clone x)
  (cond
    [(series? x) (clone-series 'clone x)]
    [else (error 'clone "expected a series, got ~v" x)]))

(define (rename! s new-name)
  (series-rename/who 'rename! s new-name))

(define (rename x a [b unset])
  (define name (utf-8-name->string a))
  (cond
    [(series? x)
     ((named 'rename name) (clone-series 'rename x))]
    [else
     (define new (utf-8-name->string b))
     (wrap-dataframe
      (dataframe-rename/who 'rename x name new
                            #:problem (lambda () (rename-problem x name new))))]))

(module+ internal
  (provide agg cast column-height-problem drop group-by head pivot rename slice tail unpivot
           with-column))
