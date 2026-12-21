#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in polars polars-null polars-null?)
           (only-in polars/tests/generic/frame-table columns-of manual-runner refusal-checker)
           (only-in polars/tests/test-helpers contains-all? contract-violation-of))

  (define N polars-null)

  (define run (manual-runner 'colors 'color '(colors runs votes weather)))

  (define check-refused (refusal-checker run))

  (define color-counts
    `(("color" (struct ("color" string) ("count" uint32))
               (,(hash "color" "blue" "count" 3) ,(hash "color" "red" "count" 2)
                ,(hash "color" "green" "count" 1)))))

  (define (runs-of lens values)
    (for/list ([n (in-list lens)] [v (in-list values)]) (hash "len" n "value" v)))

  (define (groups-of names rows)
    (for/list ([row (in-list rows)])
      (if (polars-null? row)
          row
          (for/hash ([name (in-list names)] [v (in-list row)]) (values name v)))))

  (define vote-rows `(("messi" "python") ("weghorst" "polars") (,N ,N) ,N))

  (define first-second
    `(("temps" (struct ("first" int64) ("second" int64))
               ,(groups-of '("first" "second") `((3 7) (21 25) (,N ,N))))))

  (test-case "the reference and example 81 give what they show"
    (for ([row (in-list
                `([(select colors (value-counts "color" #:sort #t)) ,color-counts]
                  [(~> colors
                       (select (value-counts "color" #:sort #t #:normalize #t))
                       (unnest "color"))
                   (("color" string ("blue" "red" "green"))
                    ("proportion" float64 (0.5 0.3333333333333333 0.16666666666666666)))]
                  [(value-counts (ref colors "color") #:sort #t #:name "n")
                   (("color" string ("blue" "red" "green")) ("n" uint32 (3 2 1)))]
                  [(select runs (rle "v"))
                   (("v" (struct ("len" uint32) ("value" int64))
                         ,(runs-of '(2 1 1 1 1 2) (list 1 2 1 N 1 3))))]
                  [(~> runs (select (rle "v")) (unnest "v"))
                   (("len" uint32 (2 1 1 1 1 2)) ("value" int64 (1 2 1 ,N 1 3)))]
                  [(with-columns runs (alias (rle-id "v") "run"))
                   (("v" int64 (1 1 2 1 ,N 1 3 3)) ("run" uint32 (0 0 1 2 3 4 5 5)))]
                  [(rle-id (ref runs "v")) (("v" uint32 (0 0 1 2 3 4 5 5)))]
                  [(select votes
                           (str-extract-groups "url" "candidate=(?<candidate>\\w+)&ref=(?<ref>\\w+)"))
                   (("url" (struct ("candidate" string) ("ref" string))
                           ,(groups-of '("candidate" "ref") vote-rows)))]
                  [(~> votes (select (str-extract-groups "url" "candidate=(\\w+)&ref=(\\w+)"))
                       (unnest "url"))
                   (("1" string ("messi" "weghorst" ,N ,N)) ("2" string ("python" "polars" ,N ,N)))]
                  [(select weather (list->struct "temps" #:fields '("first" "second")))
                   ,first-second]
                  [(select weather (list->struct "temps" #:upper-bound 3))
                   (("temps" (struct ("field_0" int64) ("field_1" int64) ("field_2" int64))
                             ,(groups-of '("field_0" "field_1" "field_2")
                                         `((3 7 ,N) (21 25 ,N) (,N ,N ,N)))))]
                  [(select weather (list->struct "temps" #:fields (lambda (i) (format "t~a" i))
                                                 #:upper-bound 2))
                   (("temps" (struct ("t0" int64) ("t1" int64))
                             ,(groups-of '("t0" "t1") `((3 7) (21 25) (,N ,N)))))]
                  [(~> runs
                       (with-columns (alias (rle-id "v") "run"))
                       (group-by "run")
                       (agg (alias (first "v") "v") (alias (count "v") "n"))
                       (sort "run"))
                   (("run" uint32 (0 1 2 3 4 5)) ("v" int64 (1 2 1 ,N 1 3))
                    ("n" uint32 (2 1 1 0 1 2)))]
                  [(~> votes
                       (select (str-extract-groups "url"
                                                   "candidate=(?<candidate>\\w+)&ref=(?<ref>\\w+)"))
                       (unnest "url"))
                   (("candidate" string ("messi" "weghorst" ,N ,N))
                    ("ref" string ("python" "polars" ,N ,N)))]
                  [(select weather "city" (list->struct "temps" #:fields '("first" "second")))
                   (("city" string ("Oslo" "Rome" "Bern")) ,@first-second)]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run form)) expected))))

  (test-case "the reference's errors name the verb that ran the plan, or the caller"
    (check-refused '(select colors (value-counts "color" #:name "color")) 'select
                   "duplicate column names; change #:name to fix")
    (check-refused '(with-columns runs (rle "v")) 'with-columns
                   "unable to add a column of length 6 to a DataFrame of height 8")
    (check-refused '(str-extract-groups "url" "candidate=(") 'str-extract-groups "unclosed group")
    (check-exn (lambda (e)
                 (and ((contract-violation-of 'list->struct) e)
                      (contains-all? (exn-message e)
                                     '("needs #:fields as a list of names, or #:upper-bound"))))
               (lambda () (run '(list->struct "temps"))))))
