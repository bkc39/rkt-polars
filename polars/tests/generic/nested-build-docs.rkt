#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in racket/contract exn:fail:contract:blame?)
           (only-in polars dataframe dtype polars-null ref series series->list))

  (define N polars-null)

  (define (built s)
    (list (dtype s) (series->list s)))

  (define (scores) (series '((1 2) (3) ()) #:dtype '(list u8)))

  (define (frame)
    (dataframe ["tags" '(("a" "z") () ("q"))]
               ["point" (list (hash "x" 1.5 "y" "p") polars-null (hash "x" -2.0))]))

  (test-case "the reference and guide examples build what they show"
    (for ([row (in-list
                `((,(lambda () (series '((1 2) (3) ())))
                   ((list int64) ((1 2) (3) ())))
                  (,(lambda () (series (list (hash "x" 1.5) (hash "y" "p") polars-null)))
                   ((struct ("x" float64) ("y" string))
                    (,(hash "x" 1.5 "y" N) ,(hash "x" N "y" "p") ,N)))
                  (,(lambda () (series '((1 2) (3)) #:dtype '(list i8)))
                   ((list int8) ((1 2) (3))))
                  (,scores ((list uint8) ((1 2) (3) ())))
                  (,(lambda () (series (for/list ([cell (scores)]) cell)))
                   ((list uint8) ((1 2) (3) ())))
                  (,(lambda () (series (list (hash "b" 1) (hash "a" "x"))))
                   ((struct ("a" string) ("b" int64))
                    (,(hash "a" N "b" 1) ,(hash "a" "x" "b" N))))
                  (,(lambda () (series (list '(1 2) (vector 3 polars-null) polars-null)
                                       #:dtype '(array i64 2)))
                   ((array int64 2) (#(1 2) #(3 ,N) ,N)))
                  (,(lambda () (ref (frame) "tags")) ((list string) (("a" "z") () ("q"))))
                  (,(lambda () (ref (frame) "point"))
                   ((struct ("x" float64) ("y" string))
                    (,(hash "x" 1.5 "y" "p") ,N ,(hash "x" -2.0 "y" N))))
                  (,(lambda () (series (list (hash "a" 1 "b" '(2 3)) (hash "a" 4 "b" '()))))
                   ((struct ("a" int64) ("b" (list int64)))
                    (,(hash "a" 1 "b" '(2 3)) ,(hash "a" 4 "b" '()))))))])
      (match-define (list build expected) row)
      (check-equal? (built (build)) expected)))

  (test-case "the reference's refusals name series in one line"
    (for ([row (in-list
                `(("series: cannot infer a dtype from '(1) beside 2"
                   ,(lambda () (series '((1) 2))))
                  ("series: expected 2 elements for '(array int64 2), given '(1 2 3)"
                   ,(lambda () (series (list '(1 2 3)) #:dtype '(array i64 2))))
                  ("series: no field \"z\" in '(struct (\"a\" int64))"
                   ,(lambda () (series (list (hash "a" 1 "z" 2)) #:dtype '(struct [a i64]))))
                  ("series: cannot infer a dtype from 1 beside \"x\" at '(struct (\"a\" _))"
                   ,(lambda () (series (list (hash "a" 1) (hash "a" "x")))))))])
      (match-define (list message thunk) row)
      (check-exn (lambda (e)
                   (and (exn:fail:contract? e)
                        (not (exn:fail:contract:blame? e))
                        (equal? (exn-message e) message)))
                 thunk
                 message))))
