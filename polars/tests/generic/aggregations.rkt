#lang racket/base

(module+ test
  (require rackunit
           (only-in gregor date datetime)
           (only-in polars
                    + / Expr-ptr? agg alias arg-sort bottom-k col collect corr count cov dataframe
                    dataframe->hash dataframe->rows dtype expr->string gather gen:sized group-by lazy
                    lazyframe? len lit median mode over polars-null quantile ref select series
                    series->list sized? sort top-k with-columns)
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
    (check-equal? (expr->string (len)) "len()"))

  (define frame
    (dataframe [g '("x" "x" "y" "y" "y")]
               [a (list 3 1 polars-null 3 2)]
               [b '(1 2 3 4 5)]))
  (define ranked (ref frame "a"))

  (test-case "mode gives every most frequent value"
    (check-equal? (series->list (mode ranked)) '(3))
    (check-equal? (series->list (mode (series (list polars-null polars-null 1)))) (list polars-null))
    (check-equal? (series->list (mode (series '("b" "a" "b" "a")) #:maintain-order #t)) '("b" "a"))
    (check-equal? (series->list (ref (select frame (mode (col "a"))) "a")) '(3)))

  (test-case "arg-sort gives row numbers"
    (check-equal? (series->list (arg-sort ranked)) '(2 1 4 0 3))
    (check-equal? (series->list (arg-sort ranked #:descending #t #:nulls-last #t)) '(0 3 4 1 2))
    (check-equal? (dtype (arg-sort ranked)) 'uint32)
    (check-equal? (series->list (ref (select frame (gather "b" (arg-sort "a"))) "b")) '(3 2 5 1 4)))

  (test-case "top-k and bottom-k of a column and a series"
    (check-equal? (series->list (top-k ranked 2)) '(3 3))
    (check-equal? (series->list (top-k ranked 0)) '())
    (check-equal? (len (top-k (series '(1 2 3 4 5 6 7)))) 5)
    (check-equal? (len (bottom-k (series '(1 2 3 4 5 6 7)))) 5)
    (check-equal? (series->list (bottom-k (series '("b" "a" "c")) 1)) '("a"))
    (check-equal? (series->list (ref (select frame (top-k "a" (/ (len) 2))) "a")) '(3 3)))

  (test-case "top-k and bottom-k of a frame's rows, nulls last"
    (define (rows d) (map vector->list (dataframe->rows d)))
    (check-equal? (rows (top-k frame 3 #:by "a")) '(("x" 3 1) ("y" 3 4) ("y" 2 5)))
    (check-equal? (rows (bottom-k frame #:by "a"))
                  `(("x" 1 2) ("y" 2 5) ("x" 3 1) ("y" 3 4) ("y" ,polars-null 3)))
    (check-equal? (rows (top-k frame 3 #:by '("a" "b") #:reverse '(#f #t)))
                  '(("x" 3 1) ("y" 3 4) ("y" 2 5)))
    (check-equal? (rows (bottom-k frame 2 #:by '("g" "b") #:reverse '(#t #f)))
                  `(("y" ,polars-null 3) ("y" 3 4)))
    (define plan (top-k (lazy frame) 1 #:by '("a" "b")))
    (check-pred lazyframe? plan)
    (check-equal? (rows (collect plan)) '(("y" 3 4)))
    (check-exn #rx"^top-k: .*nope" (lambda () (top-k frame 1 #:by "nope"))))

  (test-case "top-k names what a frame or a column does not take"
    (define (refused pattern thunk)
      (check-exn (regexp (string-append "^(top|bottom)-k: contract violation.*" pattern)) thunk))
    (refused "need sort keys, #:by" (lambda () (top-k frame 2)))
    (refused "need sort keys, #:by" (lambda () (bottom-k (lazy frame) 2)))
    (refused "length of #:reverse \\(1\\)"
             (lambda () (top-k frame 2 #:by '("a" "b") #:reverse '(#f))))
    (refused "frame-only/c" (lambda () (top-k "a" 2 #:by "b")))
    (refused "frame-only/c" (lambda () (bottom-k ranked 2 #:reverse #t)))
    (refused "k" (lambda () (top-k ranked -1))))

  (test-case "corr and cov of two columns, two series, and each group"
    (define pairs (dataframe [g '("x" "x" "x" "y" "y")] [p '(1 2 3 1 2)] [q '(2 4 6 5 3)]))
    (define left (ref pairs "p"))
    (define right (ref pairs "q"))
    (check-= (corr left right) 0.3585685828003181 1e-12)
    (check-= (cov left right) 0.5 1e-12)
    (check-= (cov left right #:ddof 0) 0.4 1e-12)
    (check-= (corr ranked (ref frame "b")) 0.0 1e-12)
    (check-= (corr ranked (ref frame "b") #:method 'spearman) -0.21081851067789195 1e-12)
    (check-equal? (dataframe->hash
                   (sort (agg (group-by pairs "g") (alias (corr "p" "q") "corr") (cov (col "p") "q"))
                         "g"))
                  (hash "g" '("x" "y") "corr" '(1.0 -1.0) "p" '(2.0 -1.0)))
    (check-equal? (corr (series '(1)) (series '(1))) +nan.0))

  (test-case "corr takes two series or none, of one length"
    (check-exn #rx"^corr: contract violation" (lambda () (corr ranked "b")))
    (check-exn #rx"^cov: contract violation" (lambda () (cov "b" ranked)))
    (check-exn #rx"^corr: contract violation" (lambda () (corr "a" "b" #:method 'kendall)))
    (check-exn #rx"^corr: .*different lengths" (lambda () (corr ranked (series '(1 2)))))))
