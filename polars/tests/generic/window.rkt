#lang racket/base

(module+ test
  (require rackunit (only-in threading ~>)
           (only-in polars all)
           (only-in polars/private/generic/window [over provided-over])
           (only-in (submod polars/private/generic/window internal) over)
           (only-in polars/private/generic/clauses dataframe)
           (only-in polars/private/generic/core column-names height series series?)
           (only-in polars/private/bulk series->list)
           (only-in polars/private/generic/operators > p* p- p/)
           (only-in polars/private/generic/cumulative cum-sum)
           (only-in polars/private/generic/ordering sort sort-by)
           (only-in syntax/parse/define define-syntax-parse-rule)
           (for-syntax (only-in syntax/parse expr) racket/base)
           (only-in polars/private/generic/reductions alias first max sum)
           (only-in polars/private/generic/reshape
                    agg collect group-by head lazy select with-columns)
           (only-in polars/tests/generic/test-fixtures Expr-ptr? col column ops-df polars-null))
  (define (cells df name)
    (for/list ([cell (in-list (column df name))])
      (if (series? cell) (series->list cell) cell)))
  (define (columns df)
    (for/list ([name (in-list (column-names df))]) (cells df name)))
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
  (test-case "the guide's three names a type"
    (define pokemon
      (dataframe [Name '("Bulbasaur" "Ivysaur" "Venusaur" "Charmander" "Charmeleon" "Charizard"
                         "Mega Charizard X" "Squirtle" "Wartortle" "Blastoise")]
                 ["Type 1" '(Grass Grass Grass Fire Fire Fire Fire Water Water Water)
                           #:dtype '(enum Grass Water Fire)]
                 [Attack '(49 62 82 52 64 84 130 48 63 83)]
                 [Speed '(45 60 80 65 80 100 100 43 58 78)]))
    (define top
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
    (check-equal? (column-names top)
                  '("Type 1" "fastest/group" "strongest/group" "sorted_by_alphabet"))
    (check-equal? (columns top)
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
  (check-exn #rx"^over: contract violation.*a window needs a key or #:order-by"
             (lambda () (provided-over (col "value"))))

  (define sales
    (dataframe [store '("a" "b" "a" "b")]
               [day (list 2 2 1 polars-null)]
               [sold '(10 20 30 40)]))
  (define-syntax-parse-rule (check-window expected:expr arg ...)
    (let ([e (provided-over arg ...)])
      (check-equal? (cells (select sales (alias e "w")) "w") expected)
      (check-equal? (~> sales lazy (select (alias e "w")) collect (cells "w")) expected)))

  (test-case "a window computed in an order"
    (define total (cum-sum "sold"))
    (check-window '(10 20 40 60) total "store")
    (check-window '(40 60 30 40) total "store" #:order-by "day")
    (check-window '(40 20 30 60) total "store" #:order-by "day" #:nulls-last #t)
    (check-window '(10 20 40 60) total "store" #:order-by "day" #:descending #t #:nulls-last #t)
    (check-window '(40 60 30 40) total "store" #:order-by (list "day" (col "sold")))
    (check-window '(40 60 30 40) total "store" #:order-by '("day" "sold") #:nulls-last #t)
    (check-window '(40 60 30 40) total "store" #:order-by (p* (col "sold") -1))
    (check-window '(100 90 70 40) total #:order-by "sold" #:descending #t)
    (check-window '(10 40 10 40) (first "sold") "store" #:order-by "day" #:descending #t))

  (test-case "the three ways to map a window's values"
    (check-window '(10 20 30 40) "sold" "store" #:mapping-strategy 'group-to-rows)
    (check-window '(10 30 20 40) "sold" "store" #:mapping-strategy 'explode)
    (check-window '(10 20) (head (col "sold") 1) "store" #:mapping-strategy 'explode)
    (check-window '((10 30) (20 40) (10 30) (20 40)) "sold" "store" #:mapping-strategy 'join)
    (check-window '(40 60 40 60) (sum "sold") "store" #:mapping-strategy 'join)
    (check-window '((30 10) (40 20) (30 10) (40 20))
                  "sold" "store" #:order-by "sold" #:descending #t #:mapping-strategy 'join))

  (test-case "an order may change which group is exploded first"
    (define moved
      (dataframe [store '("a" "b" "a" "b")] [day '(2 1 1 2)] [sold '(10 20 30 40)]))
    (check-equal? (columns
                   (select moved
                           (over "store" "store" #:mapping-strategy 'explode)
                           (over "sold" "store" #:order-by "day" #:mapping-strategy 'explode)))
                  '(("a" "a" "b" "b") (20 40 30 10))))

  (test-case "what a window refuses"
    (define-syntax-parse-rule (check-refused rx:expr call:expr)
      (check-exn rx (lambda () call)))
    (check-refused #rx"^over: contract violation.*quote explode"
                   (provided-over "sold" "store" #:mapping-strategy 'group_to_rows))
    (check-refused #rx"^over: contract violation.*sort-keys/c"
                   (provided-over "sold" "store" #:order-by '()))
    (check-refused #rx"^over: contract violation.*boolean[?]"
                   (provided-over "sold" "store" #:order-by "day" #:descending '(#t)))
    (check-refused #rx"^select: .*length of the window expression did not match"
                   (select sales (over (head (col "sold") 1) "store")))
    (check-refused #rx"^select: .*unable to find column \"zz\""
                   (select sales (over "sold" "store" #:order-by "zz")))
    (check-refused #rx"^select: .*order by expression evaluated to a length: 1"
                   (select sales (over "sold" "store" #:order-by (head (col "sold") 1)))))

  (test-case "the reference's ordered and mapped windows"
    (define sales
      (dataframe [store '("a" "b" "a" "b")] [day '(2 2 1 1)] [sold '(10 20 30 40)]))
    (define running
      (with-columns sales
        (~> (cum-sum "sold") (over "store" #:order-by "day") (alias "to_date"))
        (~> (cum-sum "sold") (over #:order-by '("day" "store")) (alias "all"))))
    (check-equal? (column running "to_date") '(40 60 30 40))
    (check-equal? (column running "all") '(80 100 30 70))
    (define dated
      (dataframe [store '("a" "b" "a" "a" "b")]
                 [day (list 2 2 polars-null 1 1)]
                 [sold '(10 20 30 40 50)]))
    (define back
      (with-columns dated
        (~> (cum-sum "sold")
            (over "store" #:order-by "day" #:descending #t)
            (alias "undated_first"))
        (~> (cum-sum "sold")
            (over "store" #:order-by "day" #:descending #t #:nulls-last #t)
            (alias "undated_last"))))
    (check-equal? (column back "undated_first") '(40 20 30 80 70))
    (check-equal? (column back "undated_last") '(10 20 80 50 70))
    (check-equal? (~> sales
                      (with-columns (~> "sold" (over "store" #:mapping-strategy 'join)
                                        (alias "of_store")))
                      (cells "of_store"))
                  '((10 30) (20 40) (10 30) (20 40)))
    (define exploded
      (select sales (~> (all) (sort-by #:by "day") (over "store" #:mapping-strategy 'explode))))
    (check-equal? (columns exploded)
                  '(("a" "a" "b" "b") (1 2 1 2) (30 10 40 20))))

  (test-case "the guide's athletes, mapped three ways"
    (define athletes
      (dataframe [athlete '("A" "B" "C" "D" "E" "F")]
                 [country '("PT" "NL" "NL" "PT" "PT" "NL")]
                 ["rank" '(6 1 5 4 2 3)]))
    (check-equal? (columns (select athletes
                                   (~> (col "athlete" "rank")
                                       (sort-by #:by (col "rank"))
                                       (over (col "country")))
                                   (col "country")))
                  '(("E" "B" "F" "D" "A" "C") (2 1 3 4 6 5) ("PT" "NL" "NL" "PT" "PT" "NL")))
    (check-equal? (columns (select athletes
                                   (~> (all)
                                       (sort-by #:by (col "rank"))
                                       (over (col "country") #:mapping-strategy 'explode))))
                  '(("E" "D" "A" "B" "F" "C") ("PT" "PT" "PT" "NL" "NL" "NL") (2 4 6 1 3 5)))
    (check-equal? (cells (with-columns athletes
                           (~> (col "rank") sort
                               (over (col "country") #:mapping-strategy 'join)))
                         "rank")
                  '((2 4 6) (1 3 5) (1 3 5) (2 4 6) (2 4 6) (1 3 5)))))
