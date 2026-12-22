#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in racket/list filter-map)
           (for-syntax racket/base)
           (only-in racket/runtime-path define-runtime-path)
           syntax/parse/define
           (only-in polars polars-null)
           (only-in polars/tests/generic/frame-table
                    columns-of contract-refusal-checker make-runner manual-definitions
                    manual-examples manual-runner refusal-checker source-forms)
           (only-in polars/tests/test-helpers raised-by))

  (define N polars-null)

  (define run (manual-runner 'lines "s" '(lines pairs payloads)))

  (define check-refused (refusal-checker run))

  (define check-contract-refused (contract-refusal-checker run))

  (define (structs-of names rows)
    (for/list ([row (in-list rows)])
      (for/hash ([name (in-list names)] [v (in-list row)]) (values name v))))

  (define two-fields '(struct ("field_0" string) ("field_1" string)))

  (test-case "the reference gives what it shows"
    (for ([row (in-list
                `([(select lines (str-split "s" " ") (alias (str-split "s" " " #:inclusive #t)
                                                            "inclusive"))
                   (("s" (list string) (("a" "b" "c") ("") ,N ("" "a" "")))
                    ("inclusive" (list string) (("a " "b " "c") () ,N (" " "a "))))]
                  [(select lines (alias (str-split "s" "") "chars")
                           (alias (str-split "s" (col "by")) "by-column"))
                   (("chars" (list string) (("a" " " "b" " " "c") () ,N (" " "a" " ")))
                    ("by-column" (list string) (("a" "b" "c") ("") ,N (" " " "))))]
                  [(select lines (str-split "s" "\\s+" #:literal #f)
                           (alias (str-split "s" "\\s+" #:literal #f #:inclusive #t) "inclusive"))
                   (("s" (list string) (("a" "b" "c") ("") ,N ("" "a" "")))
                    ("inclusive" (list string) (("a " "b " "c") ("") ,N (" " "a "))))]
                  [(select pairs (str-split-exact "s" "_" 1))
                   (("s" ,two-fields ,(structs-of '("field_0" "field_1")
                                                  `(("a" "1") ("b" ,N) (,N ,N) ("c" "2")))))]
                  [(~> pairs (select (str-split-exact "s" "_" 1)) (unnest "s"))
                   (("field_0" string ("a" "b" ,N "c")) ("field_1" string ("1" ,N ,N "2")))]
                  [(~> pairs (select (str-splitn "s" "_" 2)) (unnest "s"))
                   (("field_0" string ("a" "b" ,N "c")) ("field_1" string ("1" ,N ,N "2_x")))]
                  [(select payloads (str-json-decode "j" '(struct [a i64] [b bool])))
                   (("j" (struct ("a" int64) ("b" boolean))
                         (,(hash "a" 1 "b" #t) ,N ,(hash "a" 2 "b" #f))))]
                  [(select (dataframe [j '("[1,2]" "[]" "null")]) (str-json-decode "j" '(list i64)))
                   (("j" (list int64) ((1 2) () ,N)))]
                  [(select (dataframe [j '("1" "[2,3]")]) (str-json-decode "j" '(list i64)))
                   (("j" (list int64) ((1) (2 3))))]
                  [(select (dataframe [j '("1" "true" "\"x\"")]) (str-json-decode "j" 'str))
                   (("j" string ("1" "true" "x")))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run form)) expected))))

  (test-case "the reference's errors name the caller, or the verb that ran the plan"
    (for ([row (in-list '([(str-split "s" 1) "(or/c string? Expr-ptr?)"]
                          [(str-split-exact "s" "_" -1) "split-count/c"]
                          [(str-json-decode "j" '(array i64 2)) "json-decode-dtype/c"]
                          [(str-json-decode "j" '(datetime microseconds "Europe/London"))
                           "json-decode-dtype/c"]))])
      (apply check-contract-refused row))
    (check-refused '(select (dataframe [j '("{\"a\":")]) (str-json-decode "j" '(struct [a i64])))
                   'select "error deserializing JSON"))

  (test-case "the reference's row index counts the rows the expression is given"
    (define (filtered verbs)
      `(~> (dataframe [g '(1 2 2)] [j '("1,2" "3" "4,5")])
           ,@verbs
           (filter (= (col "g") 2))
           (select (str-json-decode "j" 'i64))))
    (check-refused (filtered '()) 'select "row 1 is not a single JSON value")
    (check-refused `(collect ,(filtered '(lazy))) 'collect "row 1 is not a single JSON value"))

  (define-runtime-path expressions-path "../../scribblings/guide/expressions.scrbl")
  (define-runtime-path getting-started-path "../../scribblings/guide/getting-started.scrbl")
  (define-runtime-path example-path "../../../examples/83-strings-to-nested.rkt")

  (define run-structs
    (make-runner (manual-definitions expressions-path '(ratings rating-series renamed args ack))))

  (define guide-examples (manual-examples expressions-path))

  (define-syntax-parse-rule (guide-example pattern)
    (match (filter (match-lambda [pattern #t] [_ #f]) guide-examples)
      [(list form) form]))

  (define theatre-counts (guide-example (list '~> 'ratings _ (list 'unnest "Theatre"))))

  (define partial-series
    (guide-example (list 'series (list 'list _ (list 'hash "Mov" _ ...) _) _ ...)))

  (define mixed-series
    (guide-example (list 'series (list 'list (list 'hash "Avg_Rating" _) ...) _ ...)))

  (define ack-table (guide-example (list 'hstack 'args _)))

  (define rating-hashes
    (list (hash "Movie" "Cars" "Theatre" "NE" "Avg_Rating" 4.5)
          (hash "Movie" "Toy Story" "Theatre" "ME" "Avg_Rating" 4.9)))

  (test-case "the guide's Structs section gives what Python's structs.py does"
    (for ([row (in-list
                `([(head ,theatre-counts 2)
                   (("Theatre" string ("NE" "IL")) ("count" uint32 (4 3)))]
                  [(sort ,theatre-counts "Theatre")
                   (("Theatre" string ("IL" "ME" "ND" "NE" "SD")) ("count" uint32 (3 1 1 4 1)))]
                  [rating-series
                   (("ratings" (struct ("Movie" string) ("Theatre" string) ("Avg_Rating" float64))
                               ,rating-hashes))]
                  [(unnest (dataframe ,partial-series) "ratings")
                   (("Avg_Rating" float64 (4.5 4.9 4.7)) ("Mov" string (,N "Toy Story" ,N))
                    ("Movie" string ("Cars" ,N "Snow White")) ("Theatre" string ("NE" "ME" "IL")))]
                  [(select (dataframe rating-series) (struct-field "ratings" "Movie"))
                   (("Movie" string ("Cars" "Toy Story")))]
                  [(unnest renamed "ratings")
                   (("Film" string ("Cars" "Toy Story")) ("State" string ("NE" "ME"))
                    ("Value" float64 (4.5 4.9)))]
                  [(select (filter ratings (is-duplicated (as-struct "Movie" "Theatre")))
                           "Movie" "Count")
                   (("Movie" string ("Cars" "ET" "Cars" "ET" "Cars"))
                    ("Count" int64 (30 26 28 26 28)))]
                  [(select (~> ratings
                               (with-columns (~> (as-struct "Count" "Avg_Rating")
                                                 (rank #:method 'dense #:descending #t)
                                                 (over "Movie" "Theatre")
                                                 (alias "Rank")))
                               (filter (is-duplicated (as-struct "Movie" "Theatre"))))
                           "Rank")
                   (("Rank" uint32 (1 2 3 1 2)))]
                  [(select ,ack-table "ack")
                   (("ack" int64 (3 4 5 3 4 5 5)))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run-structs form)) expected))))

  (test-case "the guide's Structs section refuses a String beside a Float64 field"
    (check-exn (raised-by 'series "cannot infer a dtype from 4.5 beside \"4.7\"")
               (lambda () (run-structs mixed-series))))

  (define run-getting-started
    (make-runner (manual-definitions getting-started-path '(df decade)) #:require '(gregor)))

  (test-case "Getting started's more complex query takes each first name with str-split"
    (check-equal?
     (columns-of
      (run-getting-started
       '(sort (~> df
                  (with-columns decade (~> "name" (str-split " ") list-first))
                  (select (exclude (all) "birthdate"))
                  (group-by "decade")
                  (agg (col "name")
                       (~> (col "weight") mean (round #:decimals 2) (alias "avg_weight"))
                       (~> (col "height") mean (round #:decimals 2) (alias "avg_height"))))
              "decade")))
     '(("decade" int32 (1980 1990))
       ("name" (list string) (("Ben" "Chloe" "Daniel") ("Alice")))
       ("avg_weight" float64 (69.73 57.9))
       ("avg_height" float64 (1.72 1.56)))))

  (define example-forms (source-forms example-path))

  (define run-example (make-runner (manual-definitions example-path)))

  (test-case "example 83 gives what it prints"
    (check-equal?
     (filter-map (match-lambda [(list 'displayln form) (columns-of (run-example form))] [_ #f])
                 example-forms)
     `((("id" int64 (1 2 3)) ("tags" (list string) (("red" "large") ("blue") ,N))
        ("n" uint32 (2 1 ,N)))
       (("id" int64 (1 1 2 3)) ("tags" string ("red" "large" "blue" ,N)))
       (("id" int64 (1 2 3)) ("key" string ("a" "b" ,N)) ("value" string ("1" "2" ,N)))
       (("id" int64 (1 2 3)) ("key" string ("a" "b" ,N)) ("rest" string ("1" "2=x" ,N)))
       (("id" int64 (1 2 3)) ("qty" int64 (2 1 ,N)) ("sizes" (list int64) ((1 2) () ,N)))
       (("s" (list string) (("a" "b" "c"))))))))
