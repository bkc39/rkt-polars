#lang racket/base

;; Rows per group, values with and without nulls, and percentiles.
;;
;; Inside `nix develop`:
;;   racket examples/86-counts-and-quantiles.rkt

(require polars)

(define requests
  (dataframe [route '("/cart" "/cart" "/cart" "/home" "/home" "/home" "/home")]
             [ms (list 120 polars-null 480 12 15 11 90)]))

(displayln
 (~> requests
     (group-by "route")
     (agg (len)
          (alias (count "ms") "timed")
          (alias (median "ms") "median")
          (alias (quantile "ms" 0.95) "p95")
          (alias (quantile "ms" 0.95 #:interpolation 'linear) "p95-linear"))
     (sort "route")))

(displayln (with-columns requests (alias (over (len) "route") "requests")))

(define timings (ref requests "ms"))
(displayln (list (len timings) (count timings) (quantile timings '(0.5 0.95))))

(with-handlers ([exn:fail:contract? (lambda (e) (displayln (exn-message e)))])
  (quantile timings 95))
