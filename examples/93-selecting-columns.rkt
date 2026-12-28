#lang racket/base

;; Columns picked by dtype and by name, and the sets selectors make.
;;
;; Inside `nix develop`:
;;   racket examples/93-selecting-columns.rkt

(require polars
         (prefix-in cs: polars/selectors))

(define penguins
  (dataframe [id '(1 2 3)]
             [species '("Adelie" "Gentoo" "Chinstrap")]
             [bill_length '(39.1 47.5 46.5)]
             [bill_depth '(18.7 15.0 17.9)]
             [body_mass '(3750 5000 3500)]))

(displayln (select penguins (col "species" "id")))
(displayln (select penguins (~> (col 'f64) (/ 10) (round #:decimals 2))))

(define measures (- (cs:numeric) (cs:by-name "id")))
(displayln measures)
(displayln (cs:expand-selector penguins measures))
(displayln (~> penguins
               (with-columns (/ (cs:float) (max (cs:float))))
               (sort "body_mass")))

(displayln (select penguins (or (cs:string) (cs:starts-with "bill"))))
(displayln (drop penguins (and (cs:float) (cs:ends-with "depth"))))
(displayln (unpivot penguins #:on (cs:float) #:index "species"))

(with-handlers ([exn:fail? (lambda (e) (displayln (exn-message e)))])
  (select penguins (cs:by-name "wing_span")))
