#lang racket/base

;; value-counts, rle, rle-id, str-extract-groups and list->struct: functions that give structs.
;;
;; Inside `nix develop`:
;;   racket examples/81-struct-results.rkt

(require polars)

(define colors (dataframe [color '("red" "blue" "red" "green" "blue" "blue")]))
(displayln (select colors (value-counts "color" #:sort #t)))
(displayln (~> colors (select (value-counts "color" #:sort #t #:normalize #t)) (unnest "color")))
(displayln (value-counts (ref colors "color") #:sort #t #:name "n"))

(define runs (dataframe [v (list 1 1 2 1 polars-null 1 3 3)]))
(displayln (~> runs (select (rle "v")) (unnest "v")))
(displayln (~> runs
               (with-columns (alias (rle-id "v") "run"))
               (group-by "run")
               (agg (alias (first "v") "v") (alias (count "v") "n"))
               (sort "run")))

(define votes
  (dataframe [url (list "http://vote.com/ballon_dor?candidate=messi&ref=python"
                        "http://vote.com/ballon_dor?candidate=weghorst&ref=polars"
                        "http://vote.com/ballon_dor?error=404&ref=rust"
                        polars-null)]))
(displayln (~> votes
               (select (str-extract-groups "url" "candidate=(?<candidate>\\w+)&ref=(?<ref>\\w+)"))
               (unnest "url")))

(define weather
  (dataframe [city '("Oslo" "Rome" "Bern")]
             [temps (list (list 3 7 polars-null) '(21 25) '())]))
(displayln (select weather "city" (list->struct "temps" #:fields '("first" "second"))))
(displayln (select weather "city"
                   (list->struct "temps" #:fields (lambda (i) (format "t~a" i)) #:upper-bound 2)))
