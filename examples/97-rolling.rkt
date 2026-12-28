#lang racket/base

;; Sales smoothed over the days before each one.
;;
;; Inside `nix develop`:
;;   racket examples/97-rolling.rkt

(require polars
         (only-in gregor date))

(define (march . days)
  (map (lambda (day) (date 2024 3 day)) days))

(define sales
  (dataframe [shop '("north" "north" "north" "north" "north" "south" "south" "south" "south")]
             [day (append (march 1 3 7 8 12) (march 2 8 9 20))]
             [sold '(10 20 30 40 50 5 15 25 35)]))

(displayln
 (with-columns sales
   (~> (rolling-sum "sold" "7d" #:by "day") (over "shop") (alias "week"))
   (~> (rolling-mean "sold" 3 #:min-samples 1) (over "shop") (alias "last-3"))
   (~> (ewm-mean "sold" #:com 1) (over "shop") (alias "smooth"))))

(define north (~> sales (filter (= (col "shop") "north")) (ref "sold")))
(displayln (rolling-median north 3 #:center #t))
(displayln (rolling-rank north 4 #:method 'max))

(with-handlers ([exn:fail:contract? (lambda (e) (displayln (exn-message e)))])
  (rolling-mean north "7d"))
