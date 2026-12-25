#lang racket/base

;; The largest rows and values, the order that sorts a column, and correlations.
;;
;; Inside `nix develop`:
;;   racket examples/87-top-k-and-correlation.rkt

(require polars)

(define cities
  (dataframe [city '("Oslo" "Rome" "Bern" "Lima" "Cork")]
             [country '("NO" "IT" "CH" "PE" "IE")]
             [people (list 709 2748 134 10092 polars-null)]
             [area '(454 1285 52 2672 40)]))

(displayln (top-k cities 2 #:by "people"))
(displayln (bottom-k cities 2 #:by '("people" "city") #:reverse '(#f #t)))
(displayln (select cities (sort (top-k "area" 3) #:descending #t)))
(displayln (select cities (gather "city" (arg-sort "area"))))

(displayln (select cities
                   (alias (corr "people" "area") "corr")
                   (alias (corr "people" "area" #:method 'spearman) "rank-corr")
                   (alias (cov "people" "area") "cov")))
(displayln (corr (ref cities "area") (ref cities "area")))

(define votes (series '("tea" "coffee" "tea" "water" "coffee")))
(displayln (mode votes #:maintain-order #t))

(with-handlers ([exn:fail:contract? (lambda (e) (displayln (exn-message e)))])
  (top-k cities 2))
