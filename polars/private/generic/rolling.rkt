#lang racket/base

(require (for-syntax racket/base)
         (only-in racket/contract/base
                  ->i contract-out flat-named-contract non-empty-listof or/c real-in
                  rename-contract unsupplied-arg?)
         (only-in racket/list index-of)
         (only-in racket/match match-define)
         syntax/parse/define
         (only-in polars/private/c-integer uint32/c uint64/c uint8/c)
         (only-in (submod polars/private/expr internal) expr-rolling-by/who expr-rolling/who)
         (only-in (submod polars/private/foreign internal) quantile-method/c quantile-methods)
         (only-in polars/private/generic/core series?)
         (only-in polars/private/generic/expr-util
                  call-with-key closed-ends/c column/c define-column-op finite-double? like/c
                  series-or-expr/c))

(define window/c
  (flat-named-contract 'window/c (or/c uint32/c string?)))

(define samples/c (or/c #f uint32/c))
(define weights/c (or/c #f (non-empty-listof finite-double?)))

(define rolling-rank-methods '(average min max dense random))
(define rolling-rank-method/c (apply or/c rolling-rank-methods))

(define (given v)
  (and (not (unsupplied-arg? v)) v))

(define (samples-mismatch window min-samples)
  (or (<= (or (given min-samples) 0) window)
      "#:min-samples is at most the window"))

(define (rows-mismatch window min-samples weights)
  (cond
    [(string? window) "a window that is a duration takes #:by, the column it measures"]
    [(and (given weights) (not (= (length weights) window)))
     "#:weights has a number for each row of the window"]
    [else (samples-mismatch window min-samples)]))

(define (window-mismatch window by min-samples weights center closed)
  (cond
    [(and (not (given by)) (given closed)) "#:closed takes #:by"]
    [(not (given by)) (rows-mismatch window min-samples weights)]
    [(not (string? window)) "with #:by the window is a duration, such as \"7d\""]
    [(given weights) "#:weights takes a window of rows, without #:by"]
    [(given center) "#:center takes a window of rows, without #:by"]
    [else #t]))

(define (full-window-mismatch window by min-samples weights center closed)
  (define mismatch (window-mismatch window by min-samples weights center closed))
  (cond
    [(string? mismatch) mismatch]
    [(and (given weights) (< (or (given min-samples) window) window))
     "#:weights takes full windows here: #:min-samples is the window"]
    [else #t]))

(define-syntax-parse-rule (define-rolling-contract name:id (lead ...) (option ...) mismatch:id)
  (define name
    (rename-contract
     (->i ([x column/c] lead ... [window window/c])
          (option ...
           #:by [by (x) (or/c #f (like/c x))]
           #:min-samples [min-samples samples/c]
           #:weights [weights weights/c]
           #:center [center boolean?]
           #:closed [closed closed-ends/c])
          #:pre/desc (window by min-samples weights center closed)
          (mismatch window by min-samples weights center closed)
          [result (x) (series-or-expr/c x series?)])
     'name)))

(define-rolling-contract rolling/c () () window-mismatch)
(define-rolling-contract rolling-median/c () () full-window-mismatch)
(define-rolling-contract rolling-quantile/c
  ([q (real-in 0 1)])
  (#:interpolation [interpolation quantile-method/c])
  full-window-mismatch)
(define-rolling-contract rolling-dispersion/c () (#:ddof [ddof uint8/c]) window-mismatch)

(provide
 (contract-out
  [rolling-mean rolling/c]
  [rolling-sum rolling/c]
  [rolling-min rolling/c]
  [rolling-max rolling/c]
  [rolling-median rolling-median/c]
  [rolling-quantile rolling-quantile/c]
  [rolling-std rolling-dispersion/c]
  [rolling-var rolling-dispersion/c]
  [rolling-rank
   (->i ([x column/c] [window window/c])
        (#:method [method rolling-rank-method/c]
         #:seed [seed (or/c #f uint64/c)]
         #:by [by (x) (or/c #f (like/c x))]
         #:min-samples [min-samples samples/c]
         #:center [center boolean?]
         #:closed [closed closed-ends/c])
        #:pre/desc (window by min-samples center closed)
        (window-mismatch window by min-samples #f center closed)
        [result (x) (series-or-expr/c x series?)])]
  [rolling-skew
   (->i ([x column/c] [window uint32/c])
        (#:bias [bias boolean?] #:min-samples [min-samples samples/c] #:center [center boolean?])
        #:pre/desc (window min-samples) (samples-mismatch window min-samples)
        [result (x) (series-or-expr/c x series?)])]
  [rolling-kurtosis
   (->i ([x column/c] [window uint32/c])
        (#:fisher [fisher boolean?]
         #:bias [bias boolean?]
         #:min-samples [min-samples samples/c]
         #:center [center boolean?])
        #:pre/desc (window min-samples) (samples-mismatch window min-samples)
        [result (x) (series-or-expr/c x series?)])]))

(struct reduction (kind option quantile seed))

(define (reduce kind [option 0] #:quantile [quantile 0] #:seed [seed #f])
  (reduction kind option quantile (and seed (list seed))))

(define (reduce-quantile q method)
  (reduce 'quantile (index-of quantile-methods method) #:quantile q))

(define (rolled who e window r #:by [by #f] #:min-samples min-samples #:weights [weights #f]
                #:center center #:closed [closed 'right])
  (match-define (reduction kind option quantile seed) r)
  (define fewest (if (eq? kind 'sum) 0 1))
  (if by
      (call-with-key who by
                     (lambda (key)
                       (expr-rolling-by/who who e key kind option quantile seed window
                                            (or min-samples fewest) closed)))
      (expr-rolling/who who e kind option quantile seed window (or min-samples window) center
                        weights)))

(define-syntax-parse-rule (define-rolling (name:id lead:id ... (~seq key:keyword option) ...)
                            r:expr)
  (define-column-op (name e lead ... window (~@ key option) ...
                          #:by [by #f] #:min-samples [min-samples #f] #:weights [weights #f]
                          #:center [center #f] #:closed [closed 'right])
    (rolled 'name e window r #:by by #:min-samples min-samples #:weights weights #:center center
            #:closed closed)))

(define-rolling (rolling-mean) (reduce 'mean))
(define-rolling (rolling-sum) (reduce 'sum))
(define-rolling (rolling-min) (reduce 'min))
(define-rolling (rolling-max) (reduce 'max))
(define-rolling (rolling-median) (reduce-quantile 1/2 'linear))
(define-rolling (rolling-quantile q #:interpolation [interpolation 'nearest])
  (reduce-quantile q interpolation))
(define-rolling (rolling-std #:ddof [ddof 1]) (reduce 'std ddof))
(define-rolling (rolling-var #:ddof [ddof 1]) (reduce 'var ddof))

(define-column-op (rolling-rank e window #:method [method 'average] #:seed [seed #f] #:by [by #f]
                                #:min-samples [min-samples #f] #:center [center #f]
                                #:closed [closed 'right])
  (rolled who e window (reduce 'rank (index-of rolling-rank-methods method) #:seed seed)
          #:by by #:min-samples min-samples #:center center #:closed closed))

(define (flags bias fisher)
  (+ (if bias 1 0) (if fisher 2 0)))

(define-column-op (rolling-skew e window #:bias [bias #t] #:min-samples [min-samples #f]
                                #:center [center #f])
  (rolled who e window (reduce 'skew (flags bias #f))
          #:min-samples min-samples #:center center))

(define-column-op (rolling-kurtosis e window #:fisher [fisher #t] #:bias [bias #t]
                                    #:min-samples [min-samples #f] #:center [center #f])
  (rolled who e window (reduce 'kurtosis (flags bias fisher))
          #:min-samples min-samples #:center center))
