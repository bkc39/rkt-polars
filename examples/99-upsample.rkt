#lang racket/base

;; Sales at every day, and at every day of each shop.
;;
;; Inside `nix develop`:
;;   racket examples/99-upsample.rkt

(require polars
         (only-in gregor date))

(define sales
  (dataframe [day (list (date 2024 1 1) (date 2024 1 2) (date 2024 1 4) (date 2024 1 6))]
             [shop '("north" "south" "north" "south")]
             [sold '(10 20 40 60)]))

(define daily (upsample sales "day" #:every "1d"))
(displayln daily)
(displayln (with-columns daily (fill-null "sold" 0)))
(displayln (with-columns daily (forward-fill (all))))
(displayln (with-columns daily (interpolate "sold")))

(displayln
 (~> sales
     (upsample "day" #:every "1d" #:group-by "shop" #:maintain-order #t)
     (with-columns (over (forward-fill "sold") "shop"))))

(displayln (upsample (dataframe [k '(0 5 20)] [v '(1 2 3)]) "k" #:every "5i"))

(with-handlers ([exn:fail? (lambda (e) (displayln (exn-message e)))])
  (upsample (sort sales "sold" #:descending #t) "day" #:every "1d"))
