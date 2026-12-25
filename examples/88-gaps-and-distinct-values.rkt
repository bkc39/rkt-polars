#lang racket/base

;; Nulls filled by interpolation or from another column, and distinct values.
;;
;; Inside `nix develop`:
;;   racket examples/88-gaps-and-distinct-values.rkt

(require polars)

(define tides
  (dataframe [port '("Cork" "Cork" "Cork" "Cork" "Kiel" "Kiel" "Kiel")]
             [gauge (list 120 polars-null polars-null 180 90 polars-null 96)]
             [manual (list polars-null 131 polars-null polars-null polars-null 95 polars-null)]))

(displayln
 (with-columns tides
   (alias (coalesce "gauge" "manual" 0) "known")
   (alias (over (interpolate "gauge") "port") "linear")
   (alias (interpolate "gauge" #:method 'nearest) "nearest")))

(define stays
  (dataframe [guest '("Ada" "Bo" "Ada" "Ada" "Bo")]
             [city '("Oslo" "Rome" "Bern" "Oslo" "Rome")]))

(displayln (~> stays
               (group-by "guest")
               (agg (unique "city" #:maintain-order #t))
               (sort "guest")))
(displayln (unique (ref stays "city") #:maintain-order #t))
(displayln (coalesce (ref tides "manual") (ref tides "gauge")))

(with-handlers ([exn:fail:contract? (lambda (e) (displayln (exn-message e)))])
  (unique stays #:maintain-order #t))
