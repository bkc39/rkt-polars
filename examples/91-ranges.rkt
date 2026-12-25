#lang racket/base

;; Row numbers, calendars and clock times from ranges.
;;
;; Inside `nix develop`:
;;   racket examples/91-ranges.rkt

(require polars
         (only-in gregor date datetime))

(define arrivals
  (dataframe [gate '("A" "B" "A" "A")]
             [day (list (date 2024 2 27) (date 2024 2 28) (date 2024 3 1) (date 2024 3 2))]))

(displayln
 (with-columns arrivals
   (alias (int-range (len)) "row")
   (~> (int-range 1 (+ (len) 1)) (over "gate") (alias "nth-at-gate"))))

(define calendar (select arrivals (date-range (min "day") (max "day"))))
(displayln (join calendar arrivals #:on '("day") #:how 'left))

(displayln (date-range (date 2024 1 31) (date 2024 6 30) "1mo" #:eager #t))
(displayln (datetime-range (datetime 2024 3 31) (datetime 2024 3 31 4) "1h"
                           #:time-zone "Europe/Paris" #:closed 'left #:eager #t))
(displayln (int-range 10 0 -5 #:dtype 'i32 #:eager #t))

(with-handlers ([exn:fail? (lambda (e) (displayln (exn-message e)))])
  (date-range (date 2024 1 1) (date 2024 1 2) "6h"))
