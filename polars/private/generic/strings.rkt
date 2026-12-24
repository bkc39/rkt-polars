#lang racket/base

(require racket/contract/base
         (only-in racket/match match)
         polars/private/foreign
         polars/private/expr
         (only-in polars/private/c-integer int64/c nonnegative-int64/c positive-size/c size/c)
         (only-in polars/private/dtype-spelling
                  canonical-element cast-spelling? dtype-spec->text)
         (only-in polars/private/dtype-text dtype-elements)
         (only-in polars/private/expr-core time-unit/c)
         (only-in polars/private/expr-str parse-datetime)
         (only-in (submod polars/private/expr-str internal)
                  expr-str->date/who expr-str->time/who expr-str-extract-groups/who
                  expr-str-json-decode/who expr-str-split-exact/who expr-str-split/who
                  expr-str-splitn/who)
         (only-in polars/private/generic/core series? wrap-series)
         (only-in polars/private/generic/operands series-through-expr)
         (only-in polars/private/resource utf-8-name/c)
         (only-in (submod polars/private/series-ops internal) series-str-json-decode/who)
         polars/private/generic/expr-util)

(define str-parse/c
  (->* (column/c)
       (#:format (or/c #f utf-8-name/c) #:strict boolean? #:exact boolean? #:cache boolean?)
       column-result/c))

(define utc-zone-names '("UTC" "utc" "+00:00" "00:00"))

(define (json-decodable-element? d)
  (match d
    [(or 'binary 'binary-offset) #f]
    [(list 'datetime _ (? string? zone)) (and (member zone utc-zone-names) #t)]
    [_ (andmap json-decodable-element? (dtype-elements d))]))

(define (json-decodable-dtype? d)
  (and (cast-spelling? d) (json-decodable-element? (canonical-element d))))

(define json-decode-dtype/c (flat-named-contract 'json-decode-dtype/c json-decodable-dtype?))

(define unary/c (-> column/c column-result/c))
(define binary/c (-> column/c any/c column-result/c))
(define replace/c (->* (column/c any/c any/c) (#:literal any/c) column-result/c))

(provide (contract-out
          [str-to-lowercase unary/c]
          [str-to-uppercase unary/c]
          [str-len-bytes unary/c]
          [str-len-chars unary/c]
          [str-contains binary/c]
          [str-starts-with binary/c]
          [str-ends-with binary/c]
          [str-strip-chars (->* (column/c) (any/c) column-result/c)]
          [str-strip-prefix binary/c]
          [str-strip-suffix binary/c]
          [str-replace replace/c]
          [str-replace-all replace/c]
          [str-head binary/c]
          [str-tail binary/c]
          [str-find (->* (column/c any/c) (#:strict any/c) column-result/c)]
          [str-find-literal binary/c]
          [str-count-matches (->* (column/c any/c) (#:literal any/c) column-result/c)]
          [str->date str-parse/c]
          [str->time str-parse/c]
          [str-extract (->* (column/c any/c) (#:group-index size/c) column-result/c)]
          [str-extract-groups (-> column/c string? column-result/c)]
          [str-split (->i ([x column/c] [by (or/c string? Expr-ptr?)])
                          (#:inclusive [inclusive boolean?]
                           #:literal [literal boolean?]
                           #:strict [strict boolean?])
                          #:pre/desc (literal strict)
                          (or (unsupplied-arg? strict)
                              (and (not (unsupplied-arg? literal)) (not literal))
                              "#:strict applies to a regular expression; give #:literal #f")
                          [result column-result/c])]
          [str-split-exact (->* (column/c (or/c string? Expr-ptr?) field-count/c)
                                (#:inclusive boolean?)
                                column-result/c)]
          [str-splitn (-> column/c (or/c string? Expr-ptr?) field-count/c column-result/c)]
          [str-json-decode
           (->i ([x column/c])
                ([dtype json-decode-dtype/c]
                 #:infer-schema-length [rows (or/c #f positive-size/c)])
                #:pre/desc (x dtype rows)
                (cond
                  [(not (unsupplied-arg? dtype))
                   (or (unsupplied-arg? rows)
                       "#:infer-schema-length infers a dtype; it takes none given")]
                  [(series? x) #t]
                  [else "an expression needs the dtype; only a series infers one"])
                [result (x) (series-or-expr/c x series?)])]
          [str-slice (->* (column/c (or/c Expr-ptr? int64/c))
                          ((or/c #f polars-null? Expr-ptr? nonnegative-int64/c))
                          column-result/c)]
          [str->datetime (->* (column/c)
                              (#:format (or/c #f utf-8-name/c)
                               #:unit time-unit/c
                               #:time-zone (or/c #f time-zone-name/c)
                               #:ambiguous (or/c 'raise 'earliest 'latest 'null)
                               #:strict boolean?
                               #:exact boolean?
                               #:cache boolean?)
                              column-result/c)]))

(define-column-unops
  [str-to-lowercase expr-str-to-lowercase]
  [str-to-uppercase expr-str-to-uppercase]
  [str-len-bytes expr-str-len-bytes]
  [str-len-chars expr-str-len-chars])

(define-column-op (str-contains e pattern) (expr-str-contains e (->expr/who who pattern)))
(define-column-op (str-starts-with e prefix) (expr-str-starts-with e (->expr/who who prefix)))
(define-column-op (str-ends-with e suffix) (expr-str-ends-with e (->expr/who who suffix)))

(define-column-op (str-strip-chars e [chars #f])
  (expr-str-strip-chars e (and chars (->expr/who who chars))))
(define-column-op (str-strip-prefix e prefix) (expr-str-strip-prefix e (->expr/who who prefix)))
(define-column-op (str-strip-suffix e suffix) (expr-str-strip-suffix e (->expr/who who suffix)))

(define-column-op (str-replace e pat value #:literal [literal #f])
  (expr-str-replace e (->expr/who who pat) (->expr/who who value) #:literal literal))
(define-column-op (str-replace-all e pat value #:literal [literal #f])
  (expr-str-replace-all e (->expr/who who pat) (->expr/who who value) #:literal literal))

(define-column-op (str-extract e pat #:group-index [group-index 1])
  (expr-str-extract e (->expr/who who pat) #:group-index group-index))

(define-column-op (str-extract-groups e pattern)
  (expr-str-extract-groups/who who e pattern))

(define-column-op (str-split e by #:inclusive [inclusive #f] #:literal [literal #t]
                             #:strict [strict #t])
  (expr-str-split/who who e (->expr/who who by) inclusive literal strict))

(define-column-op (str-split-exact e by n #:inclusive [inclusive #f])
  (expr-str-split-exact/who who e (->expr/who who by) n inclusive))

(define-column-op (str-splitn e by n)
  (expr-str-splitn/who who e (->expr/who who by) n))

(define ((json-decoded-series dtype rows) who s build)
  (if dtype
      (series-through-expr who s build)
      (wrap-series (series-str-json-decode/who who s (and rows #t) (or rows 0)))))

(define-column-op (str-json-decode e [dtype #f] #:infer-schema-length [rows 100])
  #:series (json-decoded-series dtype rows)
  (expr-str-json-decode/who who e (dtype-spec->text dtype)))

(define-column-op (str-slice e offset [length #f]) (expr-str-slice e offset length))
(define-column-op (str-head e n) (expr-str-head e (->expr/who who n)))
(define-column-op (str-tail e n) (expr-str-tail e (->expr/who who n)))

(define-column-op (str-find e pat #:strict [strict #t])
  (expr-str-find e (->expr/who who pat) #:strict strict))
(define-column-op (str-find-literal e pat) (expr-str-find-literal e (->expr/who who pat)))
(define-column-op (str-count-matches e pat #:literal [literal #f])
  (expr-str-count-matches e (->expr/who who pat) #:literal literal))

(define-column-op (str->date e #:format [format #f] #:strict [strict #t]
                             #:exact [exact #t] #:cache [cache #t])
  (expr-str->date/who who e format strict exact cache))
(define-column-op (str->datetime e #:format [format #f] #:unit [unit 'microseconds]
                                 #:time-zone [time-zone #f] #:ambiguous [ambiguous 'raise]
                                 #:strict [strict #t] #:exact [exact #t] #:cache [cache #t])
  (parse-datetime who e format unit time-zone ambiguous strict exact cache))
(define-column-op (str->time e #:format [format #f] #:strict [strict #t]
                             #:exact [exact #t] #:cache [cache #t])
  (expr-str->time/who who e format strict exact cache))

(module+ internal
  (provide str->datetime str-extract str-slice))
