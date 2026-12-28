#lang racket/base

;; Running totals by date, and three places a group's values can go.
;;
;; Inside `nix develop`:
;;   racket examples/96-ordered-windows.rkt

(require polars
         (only-in gregor date))

(define takings
  (dataframe [shop '("quay" "mill" "quay" "mill" "quay")]
             [day (list (date 2026 3 3) (date 2026 3 1) (date 2026 3 1)
                        (date 2026 3 2) (date 2026 3 2))]
             [sold '(120 80 95 60 110)]))

(displayln
 (with-columns takings
   (~> (cum-sum "sold") (over "shop" #:order-by "day") (alias "shop-to-date"))
   (~> (cum-sum "sold") (over #:order-by '("day" "shop")) (alias "all-to-date"))
   (~> (first "sold") (over "shop" #:order-by "day" #:descending #t) (alias "latest"))))

(displayln
 (with-columns takings
   (~> (sort "sold") (over "shop" #:mapping-strategy 'join) (alias "shop-sales"))))

(displayln
 (select takings
         (~> (all)
             (sort-by #:by "sold" #:descending #t)
             (head 2)
             (over "shop" #:mapping-strategy 'explode))))

(with-handlers ([exn:fail? (lambda (e) (displayln (exn-message e)))])
  (select takings (over (head (col "sold") 1) "shop")))
