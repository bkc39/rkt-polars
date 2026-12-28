#lang racket/base

(require ffi/unsafe
         ffi/unsafe/alloc
         (only-in polars/private/expr-core _Expr-ptr _Expr-ptr/null define-compat expr-drop)
         (only-in (submod polars/private/expr-core internal) define-reasoned-expr)
         (only-in polars/private/foreign time-unit-symbol->code)
         (only-in polars/private/resource _str _str-list _str/null)
         syntax/parse/define
         (for-syntax racket/base))

(define-syntax-parse-rule (define-skipping-row-wise-exprs name:id ...)
  (begin
    (define-reasoned-expr (name exprs ignore-nulls)
      (_fun (exprs : (_list i _Expr-ptr)) (_size = (length exprs)) _stdbool -> _Expr-ptr/null))
    ...))

(define-syntax-parse-rule (define-row-wise-exprs name:id ...)
  (begin
    (define-reasoned-expr (name exprs)
      (_fun (exprs : (_list i _Expr-ptr)) (_size = (length exprs)) -> _Expr-ptr/null))
    ...))

(define-skipping-row-wise-exprs expr-sum-horizontal expr-mean-horizontal)

(define-row-wise-exprs
  expr-min-horizontal expr-max-horizontal expr-any-horizontal expr-all-horizontal)

(define-reasoned-expr (expr-concat-str exprs separator ignore-nulls)
  (_fun (exprs : (_list i _Expr-ptr)) (_size = (length exprs)) _str _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-replace e old new)
  (_fun _Expr-ptr _Expr-ptr _Expr-ptr -> _Expr-ptr/null))

(define-reasoned-expr (expr-replace-strict e old new default return-dtype)
  (_fun _Expr-ptr _Expr-ptr _Expr-ptr _Expr-ptr/null _str/null -> _Expr-ptr/null))

(define-reasoned-expr (expr-int-range start end step dtype)
  (_fun _Expr-ptr _Expr-ptr _int64 _str -> _Expr-ptr/null))

(define _closed-ends (_enum '(both left right none) _uint8))

(define _time-unit (make-ctype _int32 time-unit-symbol->code #f))

(define-reasoned-expr (expr-date-range start end interval closed)
  (_fun _Expr-ptr _Expr-ptr _str _closed-ends -> _Expr-ptr/null))

(define-reasoned-expr (expr-datetime-range start end interval closed time-unit time-zone)
  (_fun _Expr-ptr _Expr-ptr _str _closed-ends _time-unit _str/null -> _Expr-ptr/null))

(define-reasoned-expr (expr-cut e breaks labels left-closed include-breaks)
  (_fun _Expr-ptr (breaks : (_list i _double*)) (_size = (length breaks)) _str-list _stdbool
        _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-qcut e quantiles labels left-closed allow-duplicates include-breaks)
  (_fun _Expr-ptr (quantiles : (_list i _double*)) (_size = (length quantiles)) _str-list
        _stdbool _stdbool _stdbool -> _Expr-ptr/null))

(define-reasoned-expr (expr-qcut-uniform e bins labels left-closed allow-duplicates
                                         include-breaks)
  (_fun _Expr-ptr _size _str-list _stdbool _stdbool _stdbool -> _Expr-ptr/null))

(define (_numbers/null type)
  (make-ctype _pointer (lambda (numbers) (and numbers (list->cblock numbers type))) #f))

(define _reduction
  (_enum '(mean sum min max quantile std var rank skew kurtosis) _uint8))

(define-reasoned-expr (expr-rolling e reduction option quantile seed window min-samples center
                                    weights)
  (_fun _Expr-ptr _reduction _uint8 _double* (_numbers/null _uint64) _size _size _stdbool
        (_numbers/null _double*) -> _Expr-ptr/null))

(define-reasoned-expr (expr-rolling-by e by reduction option quantile seed window min-samples
                                       closed)
  (_fun _Expr-ptr _Expr-ptr _reduction _uint8 _double* (_numbers/null _uint64) _str _size
        _closed-ends -> _Expr-ptr/null))

(define-reasoned-expr (expr-ewm e reduction alpha adjust bias min-samples ignore-nulls)
  (_fun _Expr-ptr (_enum '(mean std var) _uint8) _double* _stdbool _stdbool _size _stdbool
        -> _Expr-ptr/null))

(define-reasoned-expr (expr-ewm-mean-by e by half-life)
  (_fun _Expr-ptr _Expr-ptr _str -> _Expr-ptr/null))

(define-reasoned-expr (expr-rolling-index e index period offset closed)
  (_fun _Expr-ptr _Expr-ptr _str _str/null _closed-ends -> _Expr-ptr/null))

(module+ internal
  (provide _closed-ends))
