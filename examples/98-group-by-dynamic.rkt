#lang racket/base

;; Sales grouped by month, and by the week before each one.
;;
;; Inside `nix develop`:
;;   racket examples/98-group-by-dynamic.rkt

(require polars
         (only-in gregor date))

(define sales
  (dataframe [day (list (date 2024 1 30) (date 2024 1 31) (date 2024 2 3) (date 2024 2 8)
                        (date 2024 3 1))]
             [shop '("north" "south" "north" "south" "north")]
             [sold '(10 20 30 40 50)]))

(displayln
 (~> sales
     (group-by-dynamic "day" #:every "1mo" #:group-by "shop")
     (agg (sum "sold"))
     (sort '("shop" "day"))))

(displayln
 (~> sales
     (group-by-dynamic "day" #:every "1w" #:period "2w" #:start-by 'monday
                       #:include-boundaries #t)
     (agg (sum "sold") (alias (count "sold") "sales"))))

(displayln
 (~> (lazy sales)
     (rolling "day" #:period "7d")
     (agg (sum "sold"))
     collect))

(displayln
 (with-columns sales
   (~> (sum "sold") (rolling "day" #:period "7d") (alias "week"))
   (~> (col "sold") (- (rolling (mean "sold") "day" #:period "7d")) (alias "above"))))

(with-handlers ([exn:fail:contract? (lambda (e) (displayln (exn-message e)))])
  (rolling (sum "sold") "day" #:period "7d" #:group-by "shop"))
