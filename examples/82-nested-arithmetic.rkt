#lang racket/base

;; Arithmetic on List and Array columns, nested literals, and nested scalar results.
;;
;; Inside `nix develop`:
;;   racket examples/82-nested-arithmetic.rkt

(require polars)

(define scores
  (dataframe [player '("Ann" "Ben" "Cy")]
             [rounds '((3 5) (4 4) (6 2))]
             [bonus '(1 0 2)]))
(displayln (select scores "player"
                   (alias (+ (col "rounds") (col "bonus")) "with_bonus")
                   (alias (* (col "rounds") '(10 1)) "weighted")
                   (alias (/ (col "rounds") 2) "halved")))

(define points (ref scores "rounds"))
(displayln (- points (series '((1 1) (1 1) (1 1)))))
(displayln (select scores "player" (alias (lit (hash "unit" "pts" "scale" 10)) "meta")))

(displayln (list (first points) (last points) (mean points)))
