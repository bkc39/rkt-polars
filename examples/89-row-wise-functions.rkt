#lang racket/base

;; Totals, extremes, conditions and text across the columns of each row.
;;
;; Inside `nix develop`:
;;   racket examples/89-row-wise-functions.rkt

(require polars)

(define shops
  (dataframe [city '("Cork" "Kiel" "Bern")]
             [street (list "Pier 1" polars-null "Marktgasse 5")]
             [q1 (list 120 80 polars-null)]
             [q2 (list 95 polars-null polars-null)]
             [q3 '(130 70 40)]))

(displayln
 (select shops
         "city"
         (alias (sum-horizontal "q1" "q2" "q3") "total")
         (alias (sum-horizontal "q1" "q2" "q3" #:ignore-nulls #f) "complete-total")
         (alias (mean-horizontal "q1" "q2" "q3") "mean")
         (alias (min-horizontal "q1" "q2" "q3") "worst")
         (alias (max-horizontal "q1" "q2" "q3" 100) "at-least-100")))

(displayln (filter shops (any-horizontal (is-null (all)))))
(displayln (filter shops (all-horizontal (is-not-null (all)))))

(displayln
 (select shops
         (alias (concat-str "street" "city" #:separator ", ") "address")
         (alias (concat-str "street" "city" #:separator ", " #:ignore-nulls #t) "label")))

(with-handlers ([exn:fail:contract? (lambda (e) (displayln (exn-message e)))])
  (sum-horizontal))
