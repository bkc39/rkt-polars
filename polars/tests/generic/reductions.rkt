#lang racket/base

(module+ test
  (require (only-in polars
                    + / cast collect corr count cov dataframe->hash expr->string gen:sized lazy
                    len lit median over quantile series->list sized? sort with-columns)
           rackunit
           racket/runtime-path
           (only-in racket/file file->value)
           (only-in racket/list make-list)
           (only-in gregor date)
           (only-in racket/match match match-define)
           (only-in racket/contract/base contract-name)
           (only-in polars/private/c-integer uint8/c)
           (only-in polars/private/expr-core expr-drop-count)
           (only-in polars/private/foreign
                    dataframe-drop-count series-drop-count series-head series-min-f64
                    series-n-unique series-quantile series-slice series-std series-sum-f64
                    series-sum-i32 series-var)
           (only-in polars/private/generic/clauses dataframe)
           (only-in polars/private/generic/core
                    column-names dtype ref series wrap-series)
           (only-in polars/private/generic/reshape agg group-by select)
           (only-in threading ~>)
           (only-in polars/private/generic/reductions alias first last max mean min sum)
           (only-in (submod polars/private/generic/reductions internal) n-unique std var)
           (only-in polars/tests/generic/test-fixtures
                    Expr-ptr? col datetime floats ints past-chrono-zoned polars-null prices
                    nul-names rktd-value series-cells settle!)
           (prefix-in contracted: polars/private/generic/reductions))
  (define small (series '(1 2 3) #:dtype 'i8))
  (define flags (series '(#t #f #t)))
  (settle!)
  (let ([exprs (expr-drop-count)] [frames (dataframe-drop-count)] [columns (series-drop-count)])
    (check-equal? (sum small) 6)
    (check >= (- (expr-drop-count) exprs) 3)
    (check >= (- (dataframe-drop-count) frames) 2)
    (check >= (- (series-drop-count) columns) 1))
  (settle!)
  (let ([columns (series-drop-count)])
    (check-= (std flags) (sqrt 1/3) 1e-12)
    (check >= (- (series-drop-count) columns) 1))
  (check-exn #rx"^max: cannot read a datetime in \"Europe/Brussels\": polars panicked: "
             (lambda () (max past-chrono-zoned)))
  (check-exn #rx"^min: cannot read a datetime in \"Europe/Brussels\": polars panicked: "
             (lambda () (min past-chrono-zoned)))
  ;; reductions dispatch on dtype (numeric series)
  (check-equal? (sum ints) 10)
  (check-equal? (max floats) 8.0)
  (check-equal? (min ints) 1)
  (check-equal? (mean ints) 2.5)
  (check-pred flonum? (mean ints))
  ;; numeric fallback preserves racket/base behaviour
  (check-equal? (max 1 2 3) 3)
  (check-equal? (min 4 2 9) 2)
  (check-equal? (sum 1 2 3) 6)
  (check-equal? (sum) 0)
  (check-equal? (mean 2 4) 3)
  ;; non-numeric min/max via the expr engine (matches Polars)
  (check-equal? (min (series '("banana" "apple" "cherry"))) "apple")
  (check-equal? (max (series '("banana" "apple" "cherry"))) "cherry")
  ;; Expr aggregators accept an Expr or a bare column name
  (check-pred Expr-ptr? (sum "value"))
  (check-pred Expr-ptr? (mean (col "value")))
  (check-pred Expr-ptr? (n-unique "group"))
  ;; first / last keep their list-accessor behaviour
  (check-equal? (first '(1 2 3)) 1)
  (check-equal? (last '(1 2 3)) 3)
  (check-pred Expr-ptr? (first (col "value")))
  ;; std / var eager on a series (with #:ddof)
  (let ([s (series '(1.0 2.0 3.0 4.0))])     ; deviations from mean 2.5 sum-sq = 5.0
    (check-= (var s) (/ 5.0 3.0) 1e-9)        ; sample (ddof=1)
    (check-= (var s #:ddof 0) 1.25 1e-9)      ; population (ddof=0)
    (check-= (std s #:ddof 0) (sqrt 1.25) 1e-9))

  (define nothing (series (list polars-null polars-null) #:name "n"))
  (define no-rows (series '() #:dtype 'int64))
  (check-equal? (list (sum nothing) (mean nothing) (min nothing) (max nothing))
                (make-list 4 polars-null))
  (check-equal? (list (sum no-rows) (mean no-rows) (min no-rows) (max no-rows))
                (list 0 polars-null polars-null polars-null))
  (check-equal? (sum (series '(#t #f #t))) 2)
  (check-equal? (sum (series '(100 100 100) #:dtype 'int8)) 300)
  (check-equal? (mean (series '("a" "b"))) polars-null)
  (check-exn #rx"^sum: unsupported dtype for reduction: 'string$"
             (lambda () (sum (series '("a" "b")))))
  (check-equal? (list (std nothing) (var nothing) (n-unique nothing)) (list polars-null polars-null 1))
  (check-equal? (list (std (series '(5))) (std (series '(#t #f)))
                      (n-unique (series (list 1 polars-null))))
                (list polars-null 0.7071067811865476 2))
  (check-exn #rx"^var: unsupported dtype for reduction: 'string$"
             (lambda () (var (series '("a" "b")))))
  (define gaps (series (list polars-null polars-null) #:dtype 'float64))
  (check-equal? (list (series-min-f64 gaps) (series-sum-f64 gaps) (min gaps))
                (list #f 0.0 polars-null))
  (check-exn #rx"^series-sum-i32: invalid series dtype: expected `Int32`, got `i64`"
             (lambda () (series-sum-i32 (series '(1 2)))))
  (check-equal? (series-n-unique (series (list 1 2 2 polars-null))) 3)
  (check-exn #rx"^series-n-unique: contract violation" (lambda () (series-n-unique '(1 2 2))))
  (define spread (series '(1.0 2.0 3.0 4.0)))
  (check-= (series-std spread) (sqrt (/ 5.0 3.0)) 1e-12)
  (check-equal? (series-var spread #:ddof 0) 1.25)
  (check-false (series-std (series '("a" "b"))))
  (check-exn #rx"^series-var: contract violation\n  expected: \\(integer-in 0 255\\)"
             (lambda () (series-var spread #:ddof 256)))
  (define ranks (series '(1 2 3 4 5)))
  (check-equal? (list (series-quantile ranks 0.3)
                      (series-quantile ranks 0.3 #:interpolation 'linear))
                '(2.0 2.2))
  (check-equal? (series-quantile ranks 0.3 #:interpolation 'equiprobable) 2.0)
  (check-exn #rx"^series-quantile: contract violation\n  expected: \\(or/c \\(quote nearest\\)"
             (lambda () (series-quantile ranks 0.3 #:interpolation 'cubic)))
  (define nested
    (~> (dataframe [g '(1 1 2)] [v '(3.0 4.0 5.0)])
        (group-by "g")
        (agg (col "v"))
        (ref "v")))
  (check-exn #rx"^series-quantile: cannot cast List type"
             (lambda () (series-quantile nested 0.5)))
  (check-exn #rx"^mean: arity mismatch" (lambda () (contracted:mean)))
  (check-exn #rx"^std: contract violation" (lambda () (contracted:std (series '(1 2)) #:ddof -1)))
  (for* ([reduce (list contracted:std contracted:var)]
         [x (list (series '(1 2 3)) (col "v") (series '(1.0 2.0) #:dtype 'float32))])
    (check-exn (regexp (format "^~a: contract violation\n  expected: ~a\n"
                               (object-name reduce)
                               (regexp-quote (format "~s" (contract-name uint8/c)))))
               (lambda () (reduce x #:ddof 256))))
  (check-equal? (mean (series (list (date 2020 1 2) (date 2020 1 1))))
                (datetime 2020 1 1 12 0 0 0))
  (check-exn #rx"^n-unique: contract violation" (lambda () (contracted:n-unique 3)))
  (check-equal? (contracted:sum 1 2 3) 6)
  (define release-counters (list series-drop-count dataframe-drop-count expr-drop-count))
  (define (releases-across reduce s)
    (settle!)
    (define before (map (lambda (counter) (counter)) release-counters))
    (reduce s)
    (map (lambda (counter was) (- (counter) was)) release-counters before))
  (check-equal? (releases-across std (series '(#t #f #t))) '(1 0 0))
  (check-equal? (releases-across var (series '(#t #f #t))) '(1 0 0))
  (check-equal? (releases-across sum (series '(1 2) #:dtype 'int8)) '(1 2 3))
  (check-equal? (releases-across mean (series '("a" "b"))) '(0 0 0))
  (check-equal? (releases-across min (series '("b" "a"))) '(1 2 3))
  (define-runtime-path expected-file "../../scribblings/data/reductions-expected.rktd")
  (define double-epsilon (expt 2.0 -52))
  (define reducers (hash 'sum sum 'mean mean 'min min 'max max 'std std 'var var
                         'n-unique n-unique 'first first 'last last))
  (define (check-reduction op s expected #:ddof [ddof #f])
    (define reduce (hash-ref reducers op))
    (define label (format "~a of ~a ~v ddof ~a" op (dtype s) (series-cells s) ddof))
    (define (run) (if ddof (reduce s #:ddof ddof) (reduce s)))
    (match expected
      ['error (check-exn (regexp (format "^~a: " op)) run label)]
      [(? flonum?) (check-= (run) expected (* 4 double-epsilon (abs expected)) label)]
      [_ (check-equal? (run) (rktd-value expected) label)]))
  (define (check-reduction-table inputs expectations)
    (for* ([expectation (in-list expectations)]
           [cell (in-list (map cons inputs (cdr expectation)))])
      (check-reduction (car expectation) (car cell) (cdr cell))))
  (match-define `((cases ,cases ...) (decimal ,decimal-table ...) (singles ,singles ...))
    (file->value expected-file))
  (for ([row (in-list cases)])
    (match-define (list dt partial expectations ...) row)
    (define (rows->series rows) (series (map rktd-value rows) #:dtype dt))
    (check-reduction-table (map rows->series (list '() '(null null) partial)) expectations))
  (check-reduction-table (list (wrap-series (series-head prices 0))
                               (wrap-series (series-slice prices 2 1))
                               prices)
                         decimal-table)
  (for ([single (in-list singles)])
    (match-define (list op dt rows ddof expected) single)
    (check-reduction op (series (map rktd-value rows) #:dtype dt) expected #:ddof ddof))
  (define named (dataframe [a '(1 2)]))
  (for ([n (in-list nul-names)])
    (check-equal? (column-names (select named (alias (col "a") n))) (list n))
    (check-equal? (column-names (select named (alias (sum "a") n))) (list n)))

  (define requests
    (dataframe [shop '("Oslo" "Oslo" "Oslo" "Rome" "Rome")]
               [ms (list 10 20 polars-null 5 40)]))
  (define latencies (ref requests "ms"))

  (define (per-shop . exprs)
    (dataframe->hash (sort (apply agg (group-by requests "shop") exprs) "shop")))

  (test-case "len counts rows, and a column's values with their nulls"
    (check-equal? (per-shop (len) (alias (len "ms") "ms") (alias (len (col "ms")) "expr")
                            (alias (count "ms") "count"))
                  (hash "shop" #("Oslo" "Rome") "len" #(3 2) "ms" #(3 2) "expr" #(3 2)
                        "count" #(2 2)))
    (check-equal? (series->list (ref (select requests (len)) "len")) '(5))
    (check-equal? (dtype (ref (select requests (len)) "len")) 'uint32)
    (check-equal? (series->list (ref (with-columns requests (over (len) "shop")) "len"))
                  '(3 3 3 2 2))
    (check-equal? (series->list (ref (collect (select (lazy requests) (len))) "len")) '(5))
    (check-equal? (series->list (ref (select (dataframe) (len)) "len")) '(0)))

  (test-case "len of a value is still a number"
    (check-equal? (len requests) 5)
    (check-equal? (len latencies) 5)
    (struct crate (bottles)
      #:methods gen:sized
      [(define (len c) (length (crate-bottles c)))])
    (check-pred sized? (crate '(a b)))
    (check-equal? (len (crate '(a b))) 2)
    (check-exn #rx"^len: contract violation" (lambda () (len 5)))
    (check-exn #rx"^len: contract violation" (lambda () (len (lazy requests)))))

  (test-case "quantile answers each group as Python does"
    (check-equal? (per-shop (alias (quantile "ms" 0.95) "p95")
                            (alias (quantile (col "ms") 95/100 #:interpolation 'linear) "linear")
                            (alias (quantile "ms" (/ (max "ms") 40.0)) "own"))
                  (hash "shop" #("Oslo" "Rome") "p95" #(20.0 40.0) "linear" #(19.5 38.25)
                        "own" #(20.0 40.0))))

  (test-case "quantile of a series is a number, or a list for a list"
    (define s (series (list 1 2 3 4 polars-null)))
    (check-equal? (quantile s 0.5) 3.0)
    (check-equal? (quantile s '(0.25 1/2)) '(2.0 3.0))
    (check-equal? (quantile s '()) '())
    (check-equal? (for/list ([method (in-list '(nearest lower higher midpoint linear equiprobable))])
                    (quantile s 0.4 #:interpolation method))
                  '(2.0 2.0 3.0 2.5 2.2 2.0))
    (check-equal? (quantile (series '() #:dtype 'i64) 0.5) polars-null)
    (check-equal? (quantile (series (list (date 2020 1 1) (date 2020 1 3))) 0.5) (datetime 2020 1 3))
    (check-equal? (list (count s) (median s)) '(4 2.5))
    (define prices (cast (series '(1.5 2.5)) '(decimal 10 2)))
    (check-equal? (list (quantile prices 0.5) (quantile prices '(0.5 1))) '(2.5 (2.5 2.5)))
    (check-equal? (quantile (cast (series (list polars-null)) '(decimal 10 2)) '(0.5))
                  (list polars-null))
    (check-exn #rx"^quantile: .*not supported for dtype `str`"
               (lambda () (quantile (series '("a")) 0.5))))

  (test-case "median of values without one is null, as mean is"
    (for ([s (in-list (list (series '("a")) (cast (series '("a")) 'categorical)
                            (cast (series '("a")) '(enum a)) (series '((1 2)))
                            (series (list (hash "x" 1))) (cast (series '("a")) 'binary)
                            (series (list polars-null))))])
      (check-equal? (list (median s) (mean s)) (list polars-null polars-null)))
    (check-equal? (median (series '(#t #f))) 0.5))

  (test-case "a list of quantiles is one list cell of a column"
    (check-equal? (series->list (ref (select requests (quantile "ms" '(0.25 0.75))) "ms"))
                  '((10.0 20.0)))
    (check-exn #rx"^agg: .*numeric" (lambda () (per-shop (quantile "ms" '(0.5 1))))))

  (test-case "quantile refuses a fraction outside 0 to 1 and an unknown method"
    (for ([q (in-list '(95 -0.1 +nan.0 (0.5 2) "0.5"))])
      (check-exn #rx"^quantile: contract violation.*quantile/c" (lambda () (quantile "ms" q))))
    (check-exn #rx"^quantile: contract violation"
               (lambda () (quantile "ms" 0.5 #:interpolation 'cubic)))
    (check-pred Expr-ptr? (quantile "ms" (+ (lit 0.25) (lit 0.25))))
    (check-equal? (expr->string (len)) "len()"))

  (test-case "the reference's quantile, count and len examples"
    (check-equal? (list (quantile latencies 0.5) (quantile latencies '(0 1))) '(20.0 (5.0 40.0)))
    (check-equal? (list (count (series (list 1 polars-null))) (median (series '(1 2)))) '(1 1.5))
    (define visits
      (dataframe [city '("Oslo" "Oslo" "Rome")] [rating (list 4 polars-null 5)]))
    (check-equal? (len visits) 3)
    (check-equal? (~> visits
                      (group-by "city")
                      (agg (len) (alias (len "rating") "ratings") (alias (count "rating") "rated"))
                      (sort "city")
                      dataframe->hash)
                  (hash "city" #("Oslo" "Rome") "len" #(2 1) "ratings" #(2 1) "rated" #(1 1))))

  (let ()
    (define frame
      (dataframe [g '("x" "x" "y" "y" "y")]
                 [a (list 3 1 polars-null 3 2)]
                 [b '(1 2 3 4 5)]))
    (define ranked (ref frame "a"))

    (test-case "corr and cov of two columns, two series, and each group"
      (define pairs (dataframe [g '("x" "x" "x" "y" "y")] [p '(1 2 3 1 2)] [q '(2 4 6 5 3)]))
      (define left (ref pairs "p"))
      (define right (ref pairs "q"))
      (check-= (corr left right) 0.5669467095138409 1e-12)
      (check-= (cov left right) 0.75 1e-12)
      (check-= (cov left right #:ddof 0) 0.6 1e-12)
      (check-= (corr ranked (ref frame "b")) 0.0 1e-12)
      (check-= (corr ranked (ref frame "b") #:method 'spearman) -0.21081851067789195 1e-12)
      (check-equal? (dataframe->hash
                     (sort (agg (group-by pairs "g")
                                (alias (corr "p" "q") "corr")
                                (cov (col "p") "q"))
                           "g"))
                    (hash "g" #("x" "y") "corr" #(1.0 -1.0) "p" #(2.0 -1.0)))
      (check-equal? (cov (series '(1 2)) (series '(1 2)) #:ddof 2) polars-null)
      (check-equal? (corr (series '(1)) (series '(1))) +nan.0))

    (test-case "corr takes two series or none, of one length"
      (check-exn #rx"^corr: contract violation" (lambda () (corr ranked "b")))
      (check-exn #rx"^cov: contract violation" (lambda () (cov "b" ranked)))
      (check-exn #rx"^corr: contract violation" (lambda () (corr "a" "b" #:method 'kendall)))
      (check-exn #rx"^corr: .*different lengths" (lambda () (corr ranked (series '(1 2)))))))

  (test-case "the reference's corr and cov examples"
    (define plants
      (dataframe [cm '(10 20 30 40)] [leaves (list 4 9 polars-null 14)]))
    (define related
      (select plants
              (alias (corr "cm" "leaves") "corr")
              (alias (corr "cm" "leaves" #:method 'spearman) "rank-corr")
              (alias (cov "cm" "leaves") "cov")))
    (for ([(name expected) (in-hash (hash "corr" 0.9819805060619656 "rank-corr" 1.0 "cov" 75.0))])
      (check-= (first (ref related name)) expected 1e-12))
    (check-= (corr (ref plants "cm") (ref plants "leaves")) 0.9819805060619656 1e-12)
    (check-exn #rx"^corr: contract violation" (lambda () (corr (ref plants "cm") "leaves")))))
