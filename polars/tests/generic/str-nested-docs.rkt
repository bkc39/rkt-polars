#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in racket/list append-map filter-map)
           (for-syntax racket/base)
           (only-in racket/runtime-path define-runtime-path)
           (only-in polars polars-null)
           (only-in polars/tests/generic/frame-table columns-of make-runner manual-definitions
                    manual-runner refusal-checker)
           (only-in polars/tests/test-helpers contains-all? contract-violation-of raised-by
                    read-manual read-source))

  (define N polars-null)

  (define run (manual-runner 'lines "s" '(lines pairs payloads)))

  (define check-refused (refusal-checker run))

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
                  [(select lines (str-split "s" "\\s+" #:literal #f))
                   (("s" (list string) (("a" "b" "c") ("") ,N ("" "a" ""))))]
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
                   (("j" (list int64) ((1 2) () ,N)))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run form)) expected))))

  (test-case "the reference's errors name the caller, or the verb that ran the plan"
    (for ([row (in-list '([(str-split "s" 1) str-split "(or/c string? Expr-ptr?)"]
                          [(str-split-exact "s" "_" -1) str-split-exact "split-count/c"]
                          [(str-json-decode "j" '(array i64 2)) str-json-decode
                           "json-decode-dtype/c"]))])
      (match-define (list form who text) row)
      (check-exn (lambda (e)
                   (and ((contract-violation-of who) e)
                        (contains-all? (exn-message e) (list text))))
                 (lambda () (run form))
                 (format "~s" form)))
    (check-refused '(select (dataframe [j '("{\"a\":")]) (str-json-decode "j" '(struct [a i64])))
                   'select "error deserializing JSON"))

  (define-runtime-path expressions-path "../../scribblings/guide/expressions.scrbl")
  (define-runtime-path getting-started-path "../../scribblings/guide/getting-started.scrbl")
  (define-runtime-path example-path "../../../examples/83-strings-to-nested.rkt")

  (define (kept-definitions path names)
    (filter (match-lambda [(list name _) (memq name names)]) (manual-definitions path)))

  (define (procedure-definitions path names)
    (let find ([form (read-manual path)])
      (match form
        [(list 'define (and header (cons name _)) body ...)
         #:when (memq name names)
         (list (cons header body))]
        [(list parts ...) (append-map find parts)]
        [_ '()])))

  (define run-structs
    (make-runner (append (kept-definitions expressions-path '(ratings rating-series renamed args))
                         (procedure-definitions expressions-path '(ack)))))

  (define rating-hashes
    (list (hash "Movie" "Cars" "Theatre" "NE" "Avg_Rating" 4.5)
          (hash "Movie" "Toy Story" "Theatre" "ME" "Avg_Rating" 4.9)))

  (test-case "the guide's Structs section gives what Python's structs.py does"
    (for ([row (in-list
                `([(head (~> ratings (select (value-counts "Theatre" #:sort #t)) (unnest "Theatre"))
                         2)
                   (("Theatre" string ("NE" "IL")) ("count" uint32 (4 3)))]
                  [(sort (~> ratings (select (value-counts "Theatre" #:sort #t)) (unnest "Theatre"))
                         "Theatre")
                   (("Theatre" string ("IL" "ME" "ND" "NE" "SD")) ("count" uint32 (3 1 1 4 1)))]
                  [rating-series
                   (("ratings" (struct ("Movie" string) ("Theatre" string) ("Avg_Rating" float64))
                               ,rating-hashes))]
                  [(unnest (dataframe
                            (series (list (hash "Movie" "Cars" "Theatre" "NE" "Avg_Rating" 4.5)
                                          (hash "Mov" "Toy Story" "Theatre" "ME" "Avg_Rating" 4.9)
                                          (hash "Movie" "Snow White" "Theatre" "IL"
                                                "Avg_Rating" 4.7))
                                    #:name "ratings"))
                           "ratings")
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
                  [(select (hstack args
                                   (series (for/list ([mn (in-series (ref (select args
                                                                                  (as-struct "m" "n"))
                                                                          "m"))])
                                             (ack (hash-ref mn "m") (hash-ref mn "n")))
                                           #:name "ack"))
                           "ack")
                   (("ack" int64 (3 4 5 3 4 5 5)))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run-structs form)) expected))))

  (test-case "the guide's Structs section refuses a String beside a Float64 field"
    (check-exn (raised-by 'series "cannot infer a dtype from 4.5 beside \"4.7\"")
               (lambda ()
                 (run-structs '(series (list (hash "Avg_Rating" 4.5) (hash "Avg_Rating" "4.7"))
                                       #:name "ratings")))))

  (define run-getting-started
    (make-runner (kept-definitions getting-started-path '(df decade)) #:require '(gregor)))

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

  (define example-forms
    (match (read-source example-path)
      [(list 'module _ _ (list '#%module-begin forms ...)) forms]))

  (define run-example
    (make-runner (filter-map (match-lambda [(list 'define (? symbol? name) value) (list name value)]
                                           [_ #f])
                             example-forms)))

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
