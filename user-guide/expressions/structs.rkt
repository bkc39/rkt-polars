#lang racket/base

;; rkt-polars user guide — Expressions: Structs
;; Mirrors https://docs.pola.rs/user-guide/expressions/structs/
;; and structs.py.
;;
;; Inside `nix develop`:
;;   racket user-guide/expressions/structs.rkt

(require polars)

(define (report thunk)
  (with-handlers ([exn:fail? (lambda (e) (displayln (exn-message e)))])
    (thunk)))

;; --- structs -------------------------------------------------------------
(define ratings
  (dataframe [Movie '("Cars" "IT" "ET" "Cars" "Up" "IT" "Cars" "ET" "Up" "Cars")]
             [Theatre '("NE" "ME" "IL" "ND" "NE" "SD" "NE" "IL" "IL" "NE")]
             [Avg_Rating '(4.5 4.4 4.6 4.3 4.8 4.7 4.5 4.9 4.7 4.6)]
             [Count '(30 27 26 29 31 28 28 26 33 28)]))
(displayln ratings)

;; --- encountering the data type Struct -----------------------------------
(displayln (select ratings (value-counts "Theatre" #:sort #t)))

(displayln (~> ratings (select (value-counts "Theatre" #:sort #t)) (unnest "Theatre")))

;; --- inferring the data type Struct from dictionaries --------------------
;; A hash has no order, so #:dtype gives the fields in Python's order.
(define rating-series
  (series (list (hash "Movie" "Cars" "Theatre" "NE" "Avg_Rating" 4.5)
                (hash "Movie" "Toy Story" "Theatre" "ME" "Avg_Rating" 4.9))
          #:name "ratings"
          #:dtype '(struct [Movie str] [Theatre str] [Avg_Rating f64])))
(displayln rating-series)

;; API gap: no strict=False, so the String "4.7" is refused; Python widens the field to String.
(displayln (series (list (hash "Movie" "Cars" "Theatre" "NE" "Avg_Rating" 4.5)
                         (hash "Mov" "Toy Story" "Theatre" "ME" "Avg_Rating" 4.9)
                         (hash "Movie" "Snow White" "Theatre" "IL" "Avg_Rating" 4.7))
                   #:name "ratings"))
(report (lambda () (series (list (hash "Avg_Rating" 4.5) (hash "Avg_Rating" "4.7"))
                           #:name "ratings")))

;; --- extracting individual values of a Struct ----------------------------
;; API gap: struct-field takes no series (#431).
(displayln (select (dataframe rating-series) (struct-field "ratings" "Movie")))

;; --- renaming the fields of a Struct -------------------------------------
(define renamed
  (select (dataframe rating-series) (struct-rename-fields "ratings" '("Film" "State" "Value"))))
(displayln renamed)

(displayln (unnest renamed "ratings"))

;; --- identifying duplicate rows ------------------------------------------
(displayln (filter ratings (is-duplicated (as-struct "Movie" "Theatre"))))

;; --- multi-column ranking ------------------------------------------------
(displayln
 (~> ratings
     (with-columns (~> (as-struct "Count" "Avg_Rating")
                       (rank #:method 'dense #:descending #t)
                       (over "Movie" "Theatre")
                       (alias "Rank")))
     (filter (is-duplicated (as-struct "Movie" "Theatre")))))

;; --- using multiple columns in a single expression -----------------------
;; API gap: no map_elements; a loop over the Struct's cells calls ack.
(define (ack m n)
  (cond [(zero? m) (add1 n)]
        [(zero? n) (ack (sub1 m) 1)]
        [else (ack (sub1 m) (ack m (sub1 n)))]))

(define args (dataframe [m '(0 0 0 1 1 1 2)] [n '(2 3 4 1 2 3 1)]))
(displayln
 (hstack args
         (series (for/list ([mn (in-series (~> args (select (as-struct "m" "n")) (ref "m")))])
                   (ack (hash-ref mn "m") (hash-ref mn "n")))
                 #:name "ack")))
