#lang racket/base

;; rkt-polars user guide — Time series: Resampling
;; Mirrors https://docs.pola.rs/user-guide/transformations/time-series/resampling/
;; and resampling.py.
;;
;; Inside `nix develop`:
;;   racket user-guide/time-series/resampling.rkt

(require gregor
         polars)

(define readings
  (dataframe
   ["time" (datetime-range (datetime 2021 12 16) (datetime 2021 12 16 3) "30m" #:eager #t)]
   ["groups" '("a" "a" "a" "b" "b" "a" "a")]
   ["values" '(1.0 2.0 3.0 4.0 5.0 6.0 7.0)]))
(displayln readings)

;; --- upsampling, then filling forward ------------------------------------
(displayln
 (~> readings
     (upsample "time" #:every "15m")
     (with-columns (forward-fill (all)))))

;; --- upsampling, then interpolating --------------------------------------
(displayln
 (~> readings
     (upsample "time" #:every "15m")
     (with-columns (interpolate (all)))
     (with-columns (forward-fill (all)))))
