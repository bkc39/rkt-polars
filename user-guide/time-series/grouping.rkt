#lang racket/base

;; rkt-polars user guide — Time series: Grouping
;; Mirrors https://docs.pola.rs/user-guide/transformations/time-series/rolling/
;; and grouping.py.
;;
;; Inside `nix develop`:
;;   racket user-guide/time-series/grouping.rkt

(require gregor
         racket/runtime-path
         polars)

(define-runtime-path data-dir "../../polars/scribblings/data")

(define stock
  (~> (build-path data-dir "apple_stock.csv")
      (read-csv #:try-parse-dates #t)
      (sort "Date")))

;; --- grouping by fixed windows -------------------------------------------
(displayln
 (~> stock
     (group-by-dynamic "Date" #:every "1y")
     (agg (mean "Close"))
     (with-columns (~> (col "Date") dt-year (alias "year")))))
(displayln
 (~> stock
     (group-by-dynamic "Date" #:every "1y" #:label 'datapoint)
     (agg (mean "Close"))
     (head 3)))

;; --- expressions in dynamic groups ---------------------------------------
(define days-2021
  (dataframe ["time" (date-range (date 2021 1 1) (date 2021 12 31) "1d" #:eager #t)]))
(displayln
 (~> days-2021
     (group-by-dynamic "time" #:every "1mo" #:period "1mo" #:closed 'left)
     (agg (~> (col "time") cum-count reverse (head 3) (alias "day/eom"))
          (~> (last "time") dt-day (alias "days_in_month")))))

;; --- grouping by rolling windows -----------------------------------------
(displayln
 (~> (dataframe [day (list (date 2021 1 6) (date 2021 1 10))]
                [sold '(3 4)])
     (rolling "day" #:period "5d")
     (agg (sum "sold"))))

;; --- combining groups ----------------------------------------------------
(define half-hours
  (dataframe
   ["time" (datetime-range (datetime 2021 12 16) (datetime 2021 12 16 3) "30m" #:eager #t)]
   ["groups" '("a" "a" "a" "b" "b" "a" "a")]))
(displayln half-hours)
(displayln
 (~> half-hours
     (group-by-dynamic "time" #:every "1h" #:closed 'both #:group-by "groups"
                       #:include-boundaries #t)
     (agg (len))))
