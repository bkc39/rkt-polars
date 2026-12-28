#lang racket/base

(module+ test
  (require rackunit
           (only-in racket/list list-set)
           (only-in racket/match match-define)
           (only-in polars/private/expr-core Expr-ptr? col expr-drop expr-drop-count)
           (only-in (submod polars/private/expr internal)
                    expr-all-horizontal/who expr-any-horizontal/who expr-arg-sort/who
                    expr-arr-agg/who expr-arr-contains/who expr-arr-eval/who expr-arr-get/who
                    expr-arr-join/who expr-arr-len/who expr-arr-max/who expr-arr-mean/who
                    expr-arr-min/who expr-arr-slice/who expr-arr-sort/who expr-arr-sum/who
                    expr-arr-tail/who expr-arr-to-list/who expr-bool-all/who expr-bool-any/who
                    expr-bottom-k/who expr-coalesce/who expr-concat-str/who expr-corr/who
                    expr-cov/who expr-cut/who expr-date-range/who expr-datetime-range/who
                    expr-element/who expr-ewm-mean-by/who expr-ewm/who expr-field/who
                    expr-int-range/who expr-interpolate/who expr-len/who expr-list-agg/who
                    expr-list-arg-max/who expr-list-arg-min/who expr-list-contains/who
                    expr-list-diff/who expr-list-eval/who expr-list-get/who expr-list-item/who
                    expr-list-join/who expr-list-len/who expr-list-max/who expr-list-mean/who
                    expr-list-median/who expr-list-min/who expr-list-shift/who expr-list-slice/who
                    expr-list-sort/who expr-list-std/who expr-list-sum/who expr-list-tail/who
                    expr-list-to-array/who expr-list-to-struct/who expr-list-var/who
                    expr-max-horizontal/who expr-mean-horizontal/who expr-min-horizontal/who
                    expr-mode/who expr-name-map-fields-with/who expr-name-map-with/who
                    expr-name-prefix-fields/who expr-name-prefix/who expr-name-replace/who
                    expr-name-suffix-fields/who expr-name-suffix/who expr-name-to-lowercase/who
                    expr-name-to-uppercase/who expr-named-as/who expr-over-with-options/who
                    expr-qcut-uniform/who expr-qcut/who expr-quantile/who expr-replace-strict/who
                    expr-replace/who expr-rle-id/who expr-rle/who expr-rolling-by/who
                    expr-rolling-index/who expr-rolling/who expr-row-count/who
                    expr-struct-field-by-index/who
                    expr-struct-field/who expr-struct-json-encode/who
                    expr-struct-rename-fields/who expr-struct-with-fields/who
                    expr-sum-horizontal/who expr-top-k/who expr-unique/who expr-value-counts/who
                    selector-array/who selector-by-index/who selector-by-name/who
                    selector-combine/who selector-datetime/who selector-dtype-family/who
                    selector-duration/who selector-list/who selector-matches/who)
           (only-in (submod polars/private/expr-core internal)
                    expr-cols/who expr-dtype-cols/who expr-exclude-selector/who expr-lit-scalar/who)
           (only-in (submod polars/private/expr-str internal) expr-str-extract-groups/who)
           (only-in polars/private/owned series-drop-count)
           (only-in (submod polars/private/owned internal) series-drop)
           (only-in (submod polars/private/series-ops internal) series-str-json-decode/who)
           (only-in polars series)
           (only-in polars/tests/test-helpers drops-during drops-once))

  (define (check-releases entries)
    (for ([row (in-list entries)])
      (match-define (list entry args ...) row)
      (check-equal? (drops-once expr-drop-count expr-drop (lambda () (apply entry 'test args))) 1
                    (format "~a" entry))
      (for ([position (in-naturals)] [arg (in-list args)] #:when (Expr-ptr? arg))
        (define (refuse)
          (check-exn exn:fail?
                     (lambda () (apply entry 'test (list-set args position #f)))
                     (format "~a ~a" entry position)))
        (check-equal? (drops-during expr-drop-count refuse) 0 (format "~a ~a" entry position)))))

  (test-case "the list entry points release their results once, and nothing when refused"
    (define x (col "x"))
    (define list-entries
      (list (list expr-element/who)
            (list expr-list-eval/who x x)
            (list expr-list-agg/who x x)
            (list expr-list-len/who x)
            (list expr-list-sum/who x)
            (list expr-list-mean/who x)
            (list expr-list-min/who x)
            (list expr-list-max/who x)
            (list expr-list-median/who x)
            (list expr-list-arg-min/who x)
            (list expr-list-arg-max/who x)
            (list expr-list-std/who x 1)
            (list expr-list-var/who x 1)
            (list expr-list-shift/who x x)
            (list expr-list-diff/who x -1 1)
            (list expr-list-item/who x #t)
            (list expr-list-get/who x x #t)
            (list expr-list-slice/who x x x)
            (list expr-list-tail/who x x)
            (list expr-list-contains/who x x #t)
            (list expr-list-sort/who x #t #f)
            (list expr-list-join/who x x #t)
            (list expr-unique/who x #t)
            (list expr-bool-any/who x #t)
            (list expr-bool-all/who x #t)))
    (for ([row (in-list list-entries)])
      (match-define (list entry args ...) row)
      (check-equal? (drops-once expr-drop-count expr-drop (lambda () (apply entry 'test args))) 1
                    (format "~a" entry)))
    (for ([row (in-list (cdr list-entries))])
      (match-define (list entry args ...) row)
      (for ([position (in-naturals)] [arg (in-list args)] #:when (Expr-ptr? arg))
        (define (refuse)
          (check-exn exn:fail?
                     (lambda () (apply entry 'test (list-set args position #f)))
                     (format "~a ~a" entry position)))
        (check-equal? (drops-during expr-drop-count refuse) 0 (format "~a ~a" entry position)))))

  (test-case "array and struct entries release a result once, and nothing when refused"
    (define x (col "x"))
    (define entries
      (list (list expr-arr-len/who x)
            (list expr-arr-sum/who x)
            (list expr-arr-mean/who x)
            (list expr-arr-min/who x)
            (list expr-arr-max/who x)
            (list expr-arr-to-list/who x)
            (list expr-arr-get/who x x #t)
            (list expr-arr-slice/who x x x #f)
            (list expr-arr-tail/who x x #f)
            (list expr-arr-contains/who x x #t)
            (list expr-arr-sort/who x #t #f)
            (list expr-arr-join/who x x #t)
            (list expr-arr-eval/who x x #f)
            (list expr-arr-agg/who x x)
            (list expr-list-to-array/who x 2)
            (list expr-struct-field/who x '("a" "b"))
            (list expr-struct-field-by-index/who x -1)
            (list expr-struct-rename-fields/who x '("a"))
            (list expr-struct-json-encode/who x)
            (list expr-field/who '("a" "b"))
            (list expr-struct-with-fields/who x (list x x))
            (list expr-name-prefix-fields/who x "a_")
            (list expr-name-suffix-fields/who x "_b")))
    (check-releases entries)
    (check-exn #rx"^test: .*struct.field needs a name"
               (lambda () (expr-struct-field/who 'test x '())))
    (define (refuse-null-field)
      (check-exn exn:fail? (lambda () (expr-struct-with-fields/who 'test x (list x #f)))))
    (check-equal? (drops-during expr-drop-count refuse-null-field) 0)
    (check-exn #rx"^test: .*field needs a name" (lambda () (expr-field/who 'test '()))))

  (test-case "the aggregation entries release a result once, and nothing when refused"
    (define x (col "x"))
    (check-releases (list (list expr-row-count/who)
                          (list expr-len/who x)
                          (list expr-quantile/who x x 'nearest)
                          (list expr-mode/who x #t)
                          (list expr-top-k/who x x)
                          (list expr-bottom-k/who x x)
                          (list expr-arg-sort/who x #t #f)
                          (list expr-corr/who x x 'pearson)
                          (list expr-cov/who x x 1)
                          (list expr-coalesce/who (list x x))
                          (list expr-interpolate/who x 'linear))))

  (test-case "the row-wise entries release a result once, and nothing when refused"
    (define x (col "x"))
    (define inputs (list x x))
    (check-releases (list (list expr-sum-horizontal/who inputs #t)
                          (list expr-mean-horizontal/who inputs #t)
                          (list expr-min-horizontal/who inputs)
                          (list expr-max-horizontal/who inputs)
                          (list expr-any-horizontal/who inputs)
                          (list expr-all-horizontal/who inputs)
                          (list expr-concat-str/who inputs "-" #f)))
    (for ([entry (in-list (list expr-min-horizontal/who expr-any-horizontal/who))])
      (check-equal? (drops-during expr-drop-count
                                  (lambda ()
                                    (check-exn #rx"^test: .*at least one input"
                                               (lambda () (entry 'test '())))))
                    0)))

  (test-case "the replace entries release a result once, and nothing when refused"
    (define x (col "x"))
    (check-releases (list (list expr-replace/who x x x)
                          (list expr-replace-strict/who x x x #f #f)
                          (list expr-replace-strict/who x x x #f "uint8")))
    (check-equal? (drops-once expr-drop-count expr-drop
                              (lambda () (expr-replace-strict/who 'test x x x x #f)))
                  1))

  (test-case "the range entries release a result once, and nothing when refused"
    (define x (col "x"))
    (check-releases (list (list expr-int-range/who x x 1 "int64")
                          (list expr-date-range/who x x "1d" 'both)
                          (list expr-datetime-range/who x x "1h" 'left #f #f)
                          (list expr-datetime-range/who x x "1h" 'none 'nanoseconds "UTC")))
    (for ([refused (in-list (list (lambda () (expr-date-range/who 'test x x "1h" 'both))
                                  (lambda () (expr-datetime-range/who 'test x x "" 'both #f "No"))))])
      (check-equal? (drops-during expr-drop-count
                                  (lambda () (check-exn #rx"^test: " refused)))
                    0)))

  (test-case "the bin entries release a result once, and nothing when refused"
    (define x (col "x"))
    (check-releases (list (list expr-cut/who x '(1 2.5) '("a" "b" "c") #f #f)
                          (list expr-cut/who x '() '() #t #t)
                          (list expr-qcut/who x '(1/2) '() #f #t #f)
                          (list expr-qcut-uniform/who x 4 '() #f #f #t))))

  (test-case "the rolling and ewm entries release a result once, and nothing when refused"
    (define x (col "x"))
    (check-releases
     (list (list expr-rolling/who x 'mean 0 0 #f 3 1 #t #f)
           (list expr-rolling/who x 'quantile 1 1/2 #f 2 2 #f '(1 0.5))
           (list expr-rolling/who x 'rank 4 0 '(7) 3 3 #f #f)
           (list expr-rolling/who x 'kurtosis 3 0 #f 4 4 #f #f)
           (list expr-rolling-by/who x x 'sum 0 0 #f "7d" 0 'right)
           (list expr-rolling-by/who x x 'rank 4 0 '(7) "2i" 1 'both)
           (list expr-rolling-index/who x x "7d" #f 'right)
           (list expr-rolling-index/who x x "2i" "-1i" 'both)
           (list expr-ewm/who x 'var 0.5 #t #f 1 #f)
           (list expr-ewm-mean-by/who x x "1d")))
    (for ([refused (in-list
                    (list (lambda () (expr-rolling/who 'test x 'quantile 9 0 #f 2 2 #f #f))
                          (lambda () (expr-rolling-by/who 'test x x 'skew 1 0 #f "2d" 1 'right))
                          (lambda () (expr-rolling-by/who 'test x x 'sum 0 0 #f "often" 1 'right))
                          (lambda () (expr-rolling-index/who 'test x x "often" #f 'right))
                          (lambda () (expr-rolling-index/who 'test x x "7d" "late" 'right))
                          (lambda () (expr-ewm-mean-by/who 'test x x "often"))))])
      (check-equal? (drops-during expr-drop-count
                                  (lambda () (check-exn #rx"^test: " refused)))
                    0)))

  (test-case "the naming entries release a result once, and nothing when refused"
    (define x (col "x"))
    (check-releases (list (list expr-name-prefix/who x "a_")
                          (list expr-name-suffix/who x "_b")
                          (list expr-name-replace/who x "^x" "y" #f)
                          (list expr-name-to-lowercase/who x)
                          (list expr-name-to-uppercase/who x)
                          (list expr-name-map-with/who x values)
                          (list expr-name-map-fields-with/who x values)
                          (list expr-named-as/who x (col "y")))))

  (test-case "the window entry releases a result once, and nothing when refused"
    (define x (col "x"))
    (check-releases
     (for*/list ([(keys order) (in-parallel `((,x) () (,x)) `(() (,x) (,x)))]
                 [mapping (in-list '("group-to-rows" "explode" "join"))])
       (list expr-over-with-options/who x keys order #t #f mapping)))
    (for ([refused (in-list
                    (list (lambda () (expr-over-with-options/who 'test x '() '() #f #f "join"))
                          (lambda () (expr-over-with-options/who 'test x (list x) '() #f #f "up"))))])
      (check-equal? (drops-during expr-drop-count
                                  (lambda () (check-exn #rx"^test: " refused)))
                    0)))

  (test-case "the selector entries release a result once, and nothing when refused"
    (define a (col 'i64))
    (define b (col 'f64))
    (check-releases (list (list expr-cols/who '("x" "y"))
                          (list expr-dtype-cols/who '("int64" "string"))
                          (list expr-exclude-selector/who a b)
                          (list selector-by-name/who '("x") #t)
                          (list selector-by-index/who '(0 -1) #f)
                          (list selector-matches/who "^x")
                          (list selector-dtype-family/who "numeric")
                          (list selector-duration/who 7)
                          (list selector-datetime/who 7 '("UTC") #f #t)
                          (list selector-combine/who "union" a b)))
    (for ([inner (list #f a)])
      (define (build) (selector-list/who 'test inner))
      (check-equal? (drops-once expr-drop-count expr-drop build) 1)
      (check-equal? (drops-once expr-drop-count expr-drop
                                (lambda () (selector-array/who 'test inner 2)))
                    1))
    (define by-name (selector-by-name/who 'test '("x") #t))
    (for ([refused (list (lambda () (expr-dtype-cols/who 'test '("?")))
                         (lambda () (selector-dtype-family/who 'test "fruit"))
                         (lambda () (selector-list/who 'test by-name))
                         (lambda () (selector-datetime/who 'test 7 '("No/Zone") #f #f)))])
      (check-equal? (drops-during expr-drop-count (lambda () (check-exn #rx"^test: " refused))) 0)))

  (test-case "the struct-result entries release a result once, and nothing when refused"
    (define x (col "x"))
    (define entries
      (list (list expr-value-counts/who x #t #f "count" #f)
            (list expr-rle/who x)
            (list expr-rle-id/who x)
            (list expr-str-extract-groups/who x "(a)")
            (list expr-list-to-struct/who x '("a" "b"))))
    (check-releases entries)
    (define (refuse-pattern)
      (check-exn #rx"^test: .*unclosed group" (lambda () (expr-str-extract-groups/who 'test x "("))))
    (check-equal? (drops-during expr-drop-count refuse-pattern) 0))

  (test-case "series-str-json-decode releases its result once, and nothing when refused"
    (define texts (series '("1" "2")))
    (check-equal? (drops-once series-drop-count series-drop
                              (lambda () (series-str-json-decode/who 'test texts #t 100)))
                  1)
    (define (refuse)
      (check-exn #rx"^test: infer schema length must be positive"
                 (lambda () (series-str-json-decode/who 'test texts #t 0)))
      (check-exn #rx"^test: .*expected `String`, got `i64`"
                 (lambda () (series-str-json-decode/who 'test (series '(1)) #f 0))))
    (check-equal? (drops-during series-drop-count refuse) 0))

  (test-case "expr-lit-scalar releases a literal once, and nothing when refused"
    (define one-row (series '((1 2))))
    (define (build-and-drop)
      (for ([_ (in-range 10000)])
        (expr-drop (expr-lit-scalar/who 'test one-row))))
    (check-equal? (drops-during expr-drop-count build-and-drop) 10000)
    (check-equal? (drops-once expr-drop-count expr-drop
                              (lambda () (expr-lit-scalar/who 'test one-row)))
                  1)
    (define (refuse-two-rows)
      (check-exn #rx"^test: expr_lit_scalar takes a one-row series, got 2 rows$"
                 (lambda () (expr-lit-scalar/who 'test (series '((1) (2)))))))
    (check-equal? (drops-during expr-drop-count refuse-two-rows) 0)))
