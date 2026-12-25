#lang racket/base

(module+ test
  (require rackunit
           (only-in gregor date datetime)
           (only-in polars
                    + / Expr-ptr? agg alias col collect count dataframe dataframe->hash dtype expr->string
                    gen:sized group-by lazy len lit median over polars-null quantile ref select series
                    series->list sized? sort with-columns)
           (only-in threading ~>))

  (define requests
    (dataframe [shop '("Oslo" "Oslo" "Oslo" "Rome" "Rome")]
               [ms (list 10 20 polars-null 5 40)]))
  (define latencies (ref requests "ms"))

  (define (per-shop . exprs)
    (dataframe->hash (sort (apply agg (group-by requests "shop") exprs) "shop")))

  (test-case "len counts rows, and a column's values with their nulls"
    (check-equal? (per-shop (len) (alias (len "ms") "ms") (alias (len (col "ms")) "expr")
                            (alias (count "ms") "count"))
                  (hash "shop" '("Oslo" "Rome") "len" '(3 2) "ms" '(3 2) "expr" '(3 2)
                        "count" '(2 2)))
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
                            (alias (quantile "ms" (/ (col "ms") (lit 40.0))) "own"))
                  (hash "shop" '("Oslo" "Rome") "p95" '(20.0 40.0) "linear" '(19.5 38.25)
                        "own" '(20.0 40.0))))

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
    (check-exn #rx"^quantile: .*not supported for dtype `str`"
               (lambda () (quantile (series '("a")) 0.5))))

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
    (check-equal? (expr->string (len)) "len()")))
