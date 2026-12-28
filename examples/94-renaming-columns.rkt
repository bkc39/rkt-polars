#lang racket/base

;; Many columns renamed at once, with several statistics of each side by side.
;;
;; Inside `nix develop`:
;;   racket examples/94-renaming-columns.rkt

(require (only-in racket/string string-replace)
         polars
         (prefix-in cs: polars/selectors))

(define rides
  (dataframe [rider_name '("Ada" "Bo" "Ada" "Bo")]
             [ride_km '(12.5 8.0 20.0 11.0)]
             [ride_hours '(0.5 0.4 1.0 0.5)]))

(displayln (~> rides
               (group-by "rider_name")
               (agg (~> (cs:float) mean (name-prefix "mean_"))
                    (~> (cs:float) max (name-suffix "_max")))
               (sort "rider_name")))

(displayln (with-columns rides (~> (cs:float) cum-sum (over "rider_name") (name-suffix "_total"))))

(displayln (select rides (name-replace (all) #rx"^ride_" "")))

(define (heading name)
  (string-titlecase (string-replace name "_" " ")))
(displayln (select rides (name-map (all) heading)))

(define trips (dataframe [trip (list (hash "km" 3.5 "hours" 0.25))]))
(displayln (select trips (name-map-fields "trip" heading)))

(with-handlers ([exn:fail? (lambda (e) (displayln (exn-message e)))])
  (select rides (name-replace (cs:float) #rx"_.*" "")))
