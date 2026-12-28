#lang racket/base

;; rkt-polars user guide — Expressions: Window functions
;; Mirrors https://docs.pola.rs/user-guide/expressions/window-functions/
;; and window_functions.py.
;;
;; Inside `nix develop`:
;;   racket user-guide/expressions/window-functions.rkt

(require polars)

;; The first rows of upstream's Pokémon table, with its types as an Enum.
(define-enum types
  Grass Water Fire Normal Ground Electric Psychic Fighting Bug Steel
  Flying Dragon Dark Ghost Poison Rock Ice Fairy)
(define pokemon
  (dataframe [Name
              '("Bulbasaur" "Ivysaur" "Venusaur" "Charmander" "Charmeleon"
                "Charizard" "Mega Charizard X" "Squirtle"
                "Wartortle" "Blastoise")]
             ["Type 1" '(Grass Grass Grass Fire Fire Fire Fire Water Water Water) #:dtype types]
             ["Type 2"
              (list 'Poison 'Poison 'Poison polars-null polars-null
                    'Flying 'Dragon polars-null polars-null polars-null)
              #:dtype types]
             [Attack '(49 62 82 52 64 84 130 48 63 83)]
             [Speed '(45 60 80 65 80 100 100 43 58 78)]))

(displayln pokemon)

;; --- operations per group ------------------------------------------------
(displayln
 (select pokemon
         "Name" "Type 1"
         (~> (col "Speed")
             (rank #:method 'dense #:descending #t)
             (over "Type 1")
             (alias "Speed rank"))))

(displayln
 (select pokemon
         "Name" "Type 1" "Type 2"
         (~> (col "Speed")
             (rank #:method 'dense #:descending #t)
             (over "Type 1" "Type 2")
             (alias "Speed rank"))))

;; --- mapping results to dataframe rows -----------------------------------
(define athletes
  (dataframe [athlete '("A" "B" "C" "D" "E" "F")]
             [country '("PT" "NL" "NL" "PT" "PT" "NL")]
             ["rank" '(6 1 5 4 2 3)]))

(displayln athletes)

;; group_to_rows, the default
(displayln
 (select athletes
         (~> (col "athlete" "rank")
             (sort-by #:by (col "rank"))
             (over (col "country")))
         (col "country")))

;; explode
(displayln
 (select athletes
         (~> (all)
             (sort-by #:by (col "rank"))
             (over (col "country") #:mapping-strategy 'explode))))

;; join
(displayln
 (with-columns athletes
   (~> (col "rank") sort (over (col "country") #:mapping-strategy 'join))))

;; --- windowed aggregation expressions ------------------------------------
(displayln
 (select pokemon
         "Name" "Type 1" "Speed"
         (~> (col "Speed") mean (over (col "Type 1")) (alias "Mean speed in group"))))

;; --- more examples -------------------------------------------------------
(displayln
 (~> pokemon
     (sort "Type 1")
     (select (~> (col "Type 1") (head 3) (over "Type 1" #:mapping-strategy 'explode))
             (~> (col "Name")
                 (sort-by #:by (col "Speed") #:descending #t)
                 (head 3)
                 (over "Type 1" #:mapping-strategy 'explode)
                 (alias "fastest/group"))
             (~> (col "Name")
                 (sort-by #:by (col "Attack") #:descending #t)
                 (head 3)
                 (over "Type 1" #:mapping-strategy 'explode)
                 (alias "strongest/group"))
             (~> (col "Name")
                 sort
                 (head 3)
                 (over "Type 1" #:mapping-strategy 'explode)
                 (alias "sorted_by_alphabet")))))
