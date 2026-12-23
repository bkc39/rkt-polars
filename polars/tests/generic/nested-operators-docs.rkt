#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in racket/list make-list)
           (only-in polars polars-null)
           (only-in polars/tests/generic/frame-table columns-of manual-runner refusal-checker))

  (define run (manual-runner 'people 'id '(people)))

  (define check-refused (refusal-checker run))

  (define l '(series '((1 2) (3)) #:name "l"))

  (test-case "the reference's nested arithmetic, literals and scalar readers give what they show"
    (for ([row (in-list
                `([(select people (col "id") (lit '(1 2)))
                   (("id" int32 (1 2 3)) ("literal" (list int64) ((1 2) (1 2) (1 2))))]
                  [(select people (lit (hash "unit" "kg" "scale" 2)))
                   (("literal" (struct ("scale" int64) ("unit" string))
                               (,(hash "scale" 2 "unit" "kg"))))]
                  [(~> (dataframe [pair '((1 2) (3 4))]) (select (+ (col "pair") '(10 20))))
                   (("pair" (list int64) ((11 22) (13 24))))]
                  [(= (series '((1 2) (3))) (series '((1 2) (4)))) (("" boolean (#t #f)))]
                  [(+ ,l (series '((10 20) (30)))) (("l" (list int64) ((11 22) (33))))]
                  [(* ,l 2) (("l" (list int64) ((2 4) (6))))]
                  [(/ ,l 2) (("l" (list float64) ((0.5 1.0) (1.5))))]
                  [(~> (dataframe [u '((250)) #:dtype '(list u8)])
                       (select (+ (col "u") (cast (lit 1) 'int32))))
                   (("u" (list int32) ((251))))]
                  [(/ (series (list (hash "a" -7 "b" 1.5))) (series (list (hash "a" 2 "b" 0.5))))
                   (("" (struct ("a" float64) ("b" float64)) (,(hash "a" -3.5 "b" 3.0))))]
                  [(~> (dataframe [s (list (hash "a" -7 "b" 9))] [t (list (hash "a" 2 "b" 0))])
                       (select (/ (col "s") (col "t"))))
                   (("s" (struct ("a" float64) ("b" float64)) (,(hash "a" -3.5 "b" +inf.0))))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run form)) expected))))

  (define scores
    '(dataframe [player '("Ann" "Ben" "Cy")] [rounds '((3 5) (4 4) (6 2))] [bonus '(1 0 2)]))

  (test-case "example 82 gives what it prints"
    (check-equal? (columns-of (run `(select ,scores "player"
                                            (alias (+ (col "rounds") (col "bonus")) "with_bonus")
                                            (alias (* (col "rounds") '(10 1)) "weighted")
                                            (alias (/ (col "rounds") 2) "halved"))))
                  '(("player" string ("Ann" "Ben" "Cy"))
                    ("with_bonus" (list int64) ((4 6) (4 4) (8 4)))
                    ("weighted" (list int64) ((30 5) (40 4) (60 2)))
                    ("halved" (list float64) ((1.5 2.5) (2.0 2.0) (3.0 1.0)))))
    (check-equal? (columns-of (run `(- (ref ,scores "rounds") (series '((1 1) (1 1) (1 1))))))
                  '(("rounds" (list int64) ((2 4) (3 3) (5 1)))))
    (check-equal? (columns-of (run `(select ,scores "player"
                                            (alias (lit (hash "unit" "pts" "scale" 10)) "meta"))))
                  `(("player" string ("Ann" "Ben" "Cy"))
                    ("meta" (struct ("scale" int64) ("unit" string))
                            ,(make-list 3 (hash "scale" 10 "unit" "pts")))))
    (check-equal? (run `(let ([points (ref ,scores "rounds")])
                          (list (first points) (last points) (mean points))))
                  (list '(3 5) '(6 2) polars-null)))

  (test-case "the reference's scalar readers give plain values"
    (for ([row (in-list `([(mean (series '((1 2) (3)))) ,polars-null]
                          [(first (series '((1 2) (3)))) (1 2)]
                          [(last (series (list (hash "a" 1) (hash "a" 2)))) ,(hash "a" 2)]
                          [(last (series '() #:dtype 'i64)) ,polars-null]
                          [(first '(1 2 3)) 1]))])
      (match-define (list form expected) row)
      (check-equal? (run form) expected (format "~s" form))))

  (test-case "the reference's nested errors name the operator and carry Polars' reason"
    (check-refused '(lit (list 1 #\a)) 'lit "(list _)")
    (check-refused '(< (series '((1 2))) (series '((3 4)))) '< "cannot perform '<' comparison")
    (check-refused '(+ (series '((1 2))) (series (list (vector 1 2)) #:dtype '(array i64 2)))
                   '+ "add operation not supported for dtypes: list[i64] != array[i64, 2]")
    (check-refused '(+ (series '((1 2))) (series '((1)))) '+
                   "list lengths differed at index 0: 2 != 1")
    (check-refused '(select (dataframe [s (list (hash "a" "x"))]) (/ (col "s") 2)) 'select
                   "cannot div two structs with non-numeric fields")
    (check-refused '(min (series '((1 2) (3)))) 'min
                   "`min` operation not supported for dtype `list[i64]`")))
