#lang racket/base

;; Numbers sorted into bins, at given breaks and at their own quantiles.
;;
;; Inside `nix develop`:
;;   racket examples/92-binning-numbers.rkt

(require polars)

(define riders
  (dataframe [rider '("Ada" "Bo" "Cy" "Di" "Eve" "Flo")]
             [age (list 12 34 65 71 18 polars-null)]
             [km '(3 41 18 7 60 22)]))

(define banded
  (with-columns riders
    (alias (cut "age" '(18 65) #:labels '("child" "adult" "senior") #:left-closed #t) "fare")
    (alias (qcut "km" 3 #:labels '("short" "medium" "long")) "trip")))
(displayln banded)

(displayln (~> banded
               (group-by "fare")
               (agg (alias (len) "riders") (mean "km"))
               (sort "fare")))

(~> (ref riders "age") (cut '(18 65)) displayln)
(~> (ref riders "km") (qcut '(0.5) #:include-breaks #t) struct-unnest displayln)

(with-handlers ([exn:fail:contract? (lambda (e) (displayln (exn-message e)))])
  (cut "age" '(18 65) #:labels '("young" "old")))
