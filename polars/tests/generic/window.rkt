#lang racket/base

(module+ test
  (require rackunit (only-in threading ~>)
           (only-in polars/private/generic/window [over provided-over])
           (only-in (submod polars/private/generic/window internal) over)
           (only-in polars/private/generic/clauses dataframe)
           (only-in polars/private/generic/core column-names height series)
           (only-in polars/private/generic/nested explode)
           (only-in polars/private/generic/operators > p- p/)
           (only-in polars/private/generic/ordering sort sort-by)
           (only-in polars/private/generic/reductions alias max sum)
           (only-in polars/private/generic/reshape
                    agg collect group-by head lazy select with-columns)
           (only-in polars/tests/generic/test-fixtures Expr-ptr? col column ops-df))
  (define total (~> (col "value") sum (over "group") (alias "group_total")))
  (check-pred Expr-ptr? total)
  (define df (with-columns ops-df total))
  (check-equal? (height df) (height ops-df))
  (check-equal? (column-names df) '("group" "value" "cost" "group_total"))
  (check-equal? (column df "group_total") '(35 35 37 37 18))
  (check-equal? (column (with-columns ops-df (~> (col "value") max (over "group") (alias "m"))) "m")
                '(25 25 30 30 18))
  (define agged (~> ops-df (group-by "group") (agg (alias (sum "value") "group_total"))))
  (define totals (for/hash ([g (column agged "group")] [t (column agged "group_total")])
                   (values g t)))
  (check-equal? (column df "group_total")
                (for/list ([g (column df "group")]) (hash-ref totals g)))
  (check-equal? (column (select ops-df (alias (over "value" "group") "w")) "w")
                (column ops-df "value"))
  (define gh (dataframe [g '("a" "a" "a" "b")] [h '("x" "y" "x" "x")] [v '(1 2 3 4) #:dtype 'i32]))
  (check-equal? (column (with-columns gh (~> (col "v") sum (over "g" "h") (alias "t"))) "t")
                '(4 2 4 4))
  (check-equal? (column (with-columns ops-df
                          (~> (col "value") sum (over (> (col "value") 15)) (alias "t")))
                        "t")
                '(17 73 17 73 73))
  (define by-col
    (with-columns ops-df (~> (col "value") sum (over (col "group")) (alias "group_total"))))
  (check-equal? (column-names by-col) (column-names df))
  (check-equal? (column by-col "group_total") (column df "group_total"))
  (check-equal? (column (~> ops-df lazy (with-columns total) collect) "group_total")
                (column df "group_total"))
  (check-equal? (column-names (~> ops-df (group-by "group") (agg (p/ (sum "cost")))))
                '("group" "cost"))
  (check-equal? (column-names (~> ops-df (group-by "group") (agg (p/ (col #rx"^(value|cost)$")))))
                '("group" "value" "cost"))
  (check-equal? (column-names (~> ops-df (group-by "group") (agg (p- (sum "value")))))
                '("group" "value"))
  (check-equal? (column-names (select ops-df (over (p/ (sum "cost")) "group"))) '("cost"))
  (check-equal? (column-names (select ops-df (over (p/ (col #rx"^(value|cost)$")) "group")))
                '("value" "cost"))
  (check-equal? (column (select ops-df (over (p- (sum "value")) "group")) "value")
                '(-35 -35 -37 -37 -18))
  (test-case "the guide's three names a type are Python's over with the explode mapping"
    (define pokemon
      (dataframe [Name '("Bulbasaur" "Ivysaur" "Venusaur" "Charmander" "Charmeleon" "Charizard"
                         "Mega Charizard X" "Squirtle" "Wartortle" "Blastoise")]
                 ["Type 1" '(Grass Grass Grass Fire Fire Fire Fire Water Water Water)
                           #:dtype '(enum Grass Water Fire)]
                 [Attack '(49 62 82 52 64 84 130 48 63 83)]
                 [Speed '(45 60 80 65 80 100 100 43 58 78)]))
    (define top
      (~> pokemon
          (group-by "Type 1")
          (agg (~> (col "Name") (sort-by #:by "Speed" #:descending #t) (head 3)
                   (alias "fastest/group"))
               (~> (col "Name") (sort-by #:by "Attack" #:descending #t) (head 3)
                   (alias "strongest/group"))
               (~> (col "Name") sort (head 3) (alias "sorted_by_alphabet")))
          (sort "Type 1")
          (explode "fastest/group" "strongest/group" "sorted_by_alphabet")))
    (check-equal? (column-names top)
                  '("Type 1" "fastest/group" "strongest/group" "sorted_by_alphabet"))
    (check-equal? (for/list ([name (in-list (column-names top))]) (column top name))
                  '((Grass Grass Grass Water Water Water Fire Fire Fire)
                    ("Venusaur" "Ivysaur" "Bulbasaur" "Blastoise" "Wartortle" "Squirtle"
                     "Charizard" "Mega Charizard X" "Charmeleon")
                    ("Venusaur" "Ivysaur" "Bulbasaur" "Blastoise" "Wartortle" "Squirtle"
                     "Mega Charizard X" "Charizard" "Charmeleon")
                    ("Bulbasaur" "Ivysaur" "Venusaur" "Blastoise" "Squirtle" "Wartortle"
                     "Charizard" "Charmander" "Charmeleon"))))
  (check-exn #rx"^over: contract violation" (lambda () (provided-over 42 "group")))
  (check-exn #rx"^over: contract violation" (lambda () (provided-over (col "value") 'group)))
  (check-exn #rx"^over: contract violation" (lambda () (provided-over (col "value") "group" 7)))
  (check-exn #rx"^over: contract violation.*at least 2 non-keyword arguments"
             (lambda () (provided-over (col "value")))))
