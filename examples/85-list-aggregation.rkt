#lang racket/base

;; A value per list, lists filtered and differenced, and the same functions on a series.
;;
;; Inside `nix develop`:
;;   racket examples/85-list-aggregation.rkt

(require polars)

(define weather
  (dataframe [city '("Oslo" "Rome" "Bern")]
             [temps (list (list 3 7 polars-null 12) '(21 25) '())]))

(define spread (- (max (element)) (min (element))))

(displayln (select weather "city"
                   (alias (list-median "temps") "median")
                   (alias (list-std "temps") "std")
                   (alias (list-agg "temps" spread) "spread")))
(displayln (select weather "city"
                   (alias (list-filter "temps" (> (element) 5)) "warm")
                   (alias (list-diff "temps") "change")
                   (alias (list-diff "temps" #:null-behavior 'drop) "dropped")))
(displayln (with-columns weather
             (~> "temps" (list-get (list-arg-max "temps") #:null-on-oob #t) (alias "warmest"))))

(define readings (ref weather "temps"))

(displayln (list-median readings))
(displayln (~> readings (list-filter (is-not-null (element))) (list-agg spread)))

(define payloads
  (series (list "{\"city\":\"Oslo\",\"temps\":[3,7]}" polars-null "{\"city\":\"Rome\",\"temps\":[]}")
          #:name "payload"))
(define decoded (str-json-decode payloads))

(displayln (dtype decoded))
(displayln (~> decoded (struct-field "temps") list-len))

(with-handlers ([exn:fail? (lambda (e) (displayln (exn-message e)))])
  (list-item readings))
