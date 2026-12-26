#lang racket/base

;; Values swapped for others: codes for names, and marked gaps for nulls.
;;
;; Inside `nix develop`:
;;   racket examples/90-replacing-values.rkt

(require polars)

(define readings
  (dataframe [station '("CRK" "KEL" "CRK" "BRN")]
             [wind '("N" "NE" "calm" "N")]
             [celsius '(11 -99 13 4)]))

(displayln
 (with-columns readings
   (replace "celsius" -99 polars-null)
   (replace "station" (hash "CRK" "Cork" "KEL" "Kiel"))))

(displayln
 (select readings
         (alias (replace-strict "station" '("CRK" "KEL" "BRN") '("IE" "DE" "CH")) "country")
         (alias (replace-strict "wind" (hash "N" 0 "NE" 45 "E" 90) #:default polars-null
                                #:return-dtype 'u16)
                "degrees")))

(~> (ref readings "wind") (replace "calm" "none") displayln)

(with-handlers ([exn:fail? (lambda (e) (displayln (exn-message e)))])
  (select readings (replace-strict "wind" (hash "N" 0 "NE" 45))))
