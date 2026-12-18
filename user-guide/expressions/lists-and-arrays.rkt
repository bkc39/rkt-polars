#lang racket/base

;; rkt-polars user guide — Expressions: Lists and arrays
;; Mirrors
;; https://docs.pola.rs/user-guide/expressions/lists-and-arrays/
;; and lists_and_arrays.py.
;;
;; Inside `nix develop`:
;;   racket user-guide/expressions/lists-and-arrays.rkt

(require gregor
         polars)

;; --- the data type List --------------------------------------------------
(displayln
 (dataframe [names '(("Anne" "Averill" "Adams")
                     ("Brandon" "Brooke" "Borden" "Branson")
                     ("Camila" "Campbell")
                     ("Dennis" "Doyle"))]
            [children_ages '((5 7) () () (8 11 18))]
            [medical_appointments (list '() '() '() (list (datetime 2022 5 22 16 30)))]))

;; --- the data type Array -------------------------------------------------
;; A cell is a vector, nested for more dimensions.
(displayln
 (dataframe [bit_flags '(#(#t #t #t #t #f) #(#f #t #t #t #t)) #:dtype '(array bool 5)]
            [tic_tac_toe '(#(#(" " "x" "o") #(" " "x" " ") #("o" "x" " "))
                           #(#("o" "x" "x") #(" " "o" "x") #(" " " " "o")))
                         #:dtype '(array (array str 3) 3)]))

;; --- programmatically creating lists -------------------------------------
;; API gap: no str-split (#414); the station readings are built as lists.
(define weather
  (dataframe [station (for/list ([i (in-range 1 6)]) (format "Station ~a" i))]
             [temperatures '(("20" "5" "5" "E1" "7" "13" "19" "9" "6" "20")
                             ("18" "8" "16" "11" "23" "E2" "8" "E2" "E2" "E2" "90" "70" "40")
                             ("19" "24" "E9" "16" "6" "12" "10" "22")
                             ("E2" "E0" "15" "7" "8" "10" "E1" "24" "17" "13" "6")
                             ("14" "8" "E0" "16" "22" "24" "E1"))]))

(displayln weather)

(displayln (explode weather "temperatures" #:empty-as-null #f))

;; --- operating on lists --------------------------------------------------
(displayln
 (with-columns weather
   (~> "temperatures" (list-head 3) (alias "head"))
   (~> "temperatures" (list-tail 3) (alias "tail"))
   (~> "temperatures" (list-slice -3 2) (alias "two_next_to_last"))))

;; --- element-wise computation within lists -------------------------------
;; cast turns an unconvertible value into null, as strict=False does.
(define result
  (with-columns weather
    (~> "temperatures"
        (list-eval (is-null (cast (element) 'i64)))
        list-sum
        (alias "errors"))))

(displayln result)

(define result2
  (with-columns weather
    (~> "temperatures"
        (list-eval (str-contains (element) "(?i)[a-z]"))
        list-sum
        (alias "errors"))))

;; A regular expression finds the same errors.  API gap: no DataFrame.equals;
;; compare the columns.
(displayln (equal? (series->list (ref result "errors")) (series->list (ref result2 "errors"))))

;; --- aggregation & sorting -----------------------------------------------
(define families
  (dataframe [children (list (list (hash "name" "Anne" "age" 5) (hash "name" "Averill" "age" 7))
                             (list (hash "name" "Brandon" "age" 12) (hash "name" "Brooke" "age" 9)
                                   (hash "name" "Branson" "age" 11))
                             (list (hash "name" "Camila" "age" 19))
                             (list (hash "name" "Dennis" "age" 8) (hash "name" "Doyle" "age" 11)
                                   (hash "name" "Dina" "age" 18)))
                       #:dtype '(list (struct [name str] [age i64]))]))

;; API gap: no list.agg (#431); list-min and list-max take the ages instead.
(define ages (list-eval "children" (struct-field (element) "age")))

(displayln
 (select families
         (~> "children"
             (list-eval (~> (element)
                            (sort-by #:by (struct-field (element) "age") #:descending #t)
                            (struct-field "name")))
             (alias "names_by_age"))
         (alias (list-min ages) "min_age")
         (alias (list-max ages) "max_age")))

;; API gap: no entropy, so the list-entropy example is left out.

;; --- row-wise computations -----------------------------------------------
(define weather-by-day
  (dataframe [station (for/list ([i (in-range 1 11)]) (format "Station ~a" i))]
             [day_1 '(17 11 8 22 9 21 20 8 8 17)]
             [day_2 '(15 11 10 8 7 14 18 21 15 13)]
             [day_3 '(16 15 24 24 8 23 19 23 16 10)]))

(displayln weather-by-day)

(define rank-pct
  (round (/ (rank (element) #:descending #t) (count (element))) #:decimals 2))

;; API gap: list-eval has no parallel=True; the result is the same.
(displayln
 (~> weather-by-day
     (with-columns (alias (concat-list (exclude (all) "station")) "all_temps"))
     (select (exclude (all) "all_temps")
             (~> "all_temps" (list-eval rank-pct) (alias "temps_rank")))))

;; --- creating an array column --------------------------------------------
;; A vector is a List row unless #:dtype names an Array; list->array converts a
;; List column.  API gap: no NumPy, so no Array inferred from an n-d array.

;; --- the namespace arr ---------------------------------------------------
(define favourites
  (dataframe [first_last '(#("Anne" "Adams") #("Brandon" "Branson") #("Camila" "Campbell")
                           #("Dennis" "Doyle"))
                         #:dtype '(array str 2)]
             [fav_numbers '(#(42 0 1) #(2 3 5) #(13 21 34) #(73 3 7)) #:dtype '(array i32 3)]))

(displayln
 (select favourites
         (alias (arr-join "first_last" " ") "name")
         (arr-sort "fav_numbers")
         (alias (arr-max "fav_numbers") "largest_fav")
         (alias (arr-sum "fav_numbers") "summed")
         (alias (arr-contains "fav_numbers" 3) "likes_3")))
