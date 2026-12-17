#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in polars polars-null)
           (only-in polars/tests/generic/frame-table columns-of)
           (only-in polars/tests/generic/nested-verbs-table run)
           (only-in polars/tests/test-helpers contract-violation-of who-prefix))

  (define N polars-null)

  (define posts
    '(dataframe [id '("a" "b" "c")] [tags (list '("x" "y") '() polars-null)]))
  (define residents
    '(dataframe [name '("Ann" "Bob")] [home (list (hash "city" "Oslo" "zip" 1) polars-null)]))
  (define points
    '(dataframe [x '(1 2)] [y (list 3 polars-null)]))
  (define keyed
    '(dataframe [k '("a" "b" "a")] [v '(3 1 2)]))

  (test-case "the reference and example 77 give what they show"
    (for ([row (in-list
                `([(explode ,posts "tags")
                   (("id" string ("a" "a" "b" "c")) ("tags" string ("x" "y" ,N ,N)))]
                  [(explode ,posts "tags" #:empty-as-null #f #:keep-nulls #f)
                   (("id" string ("a" "a")) ("tags" string ("x" "y")))]
                  [(~> ,posts (select (~> (col "tags") explode)))
                   (("tags" string ("x" "y" ,N ,N)))]
                  [(explode (series (list '(1 2) '() polars-null)))
                   (("" int64 (1 2 ,N ,N)))]
                  [(unnest ,residents "home")
                   (("name" string ("Ann" "Bob")) ("city" string ("Oslo" ,N)) ("zip" int64 (1 ,N)))]
                  [(unnest ,residents #:separator "_")
                   (("name" string ("Ann" "Bob"))
                    ("home_city" string ("Oslo" ,N))
                    ("home_zip" int64 (1 ,N)))]
                  [(select ,keyed (implode "v")) (("v" (list int64) ((3 1 2))))]
                  [(~> ,keyed (group-by "k") (agg (~> (col "v") sort implode)) (sort "k"))
                   (("k" string ("a" "b")) ("v" (list int64) ((2 3) (1))))]
                  [(implode (ref ,keyed "v")) (("v" (list int64) ((3 1 2))))]
                  [(select ,points (alias (as-struct "x" "y") "pt"))
                   (("pt" (struct ("x" int64) ("y" int64)) (,(hash "x" 1 "y" 3) ,(hash "x" 2 "y" N))))]
                  [(select ,points (as-struct (alias "x" "a") (alias (+ (col "y") 1) "b")))
                   (("a" (struct ("a" int64) ("b" int64)) (,(hash "a" 1 "b" 4) ,(hash "a" 2 "b" N))))]
                  [(select ,points (cast (as-struct "x" "y") '(struct [x f64] [y i64])))
                   (("x" (struct ("x" float64) ("y" int64))
                         (,(hash "x" 1.0 "y" 3) ,(hash "x" 2.0 "y" N))))]
                  [(with-columns ,points (alias (concat-list "x" "y" 0) "xs"))
                   (("x" int64 (1 2)) ("y" int64 (3 ,N)) ("xs" (list int64) ((1 3 0) (2 ,N 0))))]
                  [(select (dataframe [a '((1 2) (3))] [b (list '(4) polars-null)])
                           (concat-list "a" "b"))
                   (("a" (list int64) ((1 2 4) ,N)))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run form)) expected))))

  (test-case "the reference's errors name the verb called"
    (for ([row (in-list
                `([explode (explode ,posts "id")]
                  [unnest (unnest (dataframe [zip '(2)]
                                             [home (list (hash "city" "Oslo" "zip" 1))])
                                  "home")]
                  [select (select ,points (as-struct "x" (alias "y" "x")))]
                  [select (select (dataframe [a '((1 2) (3 4)) #:dtype '(array i64 2)] [n '(5 6)])
                                  (concat-list "a" "n"))]))])
      (match-define (list who form) row)
      (check-exn (regexp (who-prefix who)) (lambda () (run form)) (format "~s" form)))
    (check-exn (contract-violation-of 'implode) (lambda () (run '(implode 1))))))
