#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in racket/contract exn:fail:contract:blame?)
           (only-in polars column-names dataframe dtype polars-null ref series series->list))

  (define N polars-null)

  (define (column-of frame name)
    (define c (ref frame name))
    (list (dtype c) (series->list c)))

  (test-case "a clause builds a nested column with and without #:dtype"
    (define frame
      (dataframe [tags '(("a" "z") () ("q"))]
                 [point (list (hash "x" 1.5 "y" "p") N (hash 'x -2.0))]
                 [pair (list '(1 2) (vector 3 N) N) #:dtype '(array i64 2)]
                 [(list (list (hash "s" '(1 2))) '() N) #:name "nested"
                                                        #:dtype '(list (struct [s (list u8)]))]))
    (check-equal? (column-names frame) '("tags" "point" "pair" "nested"))
    (check-equal? (column-of frame "tags") '((list string) (("a" "z") () ("q"))))
    (check-equal? (column-of frame "point")
                  `((struct ("x" float64) ("y" string))
                    (,(hash "x" 1.5 "y" "p") ,N ,(hash "x" -2.0 "y" N))))
    (check-equal? (column-of frame "pair") `((array int64 2) (#(1 2) #(3 ,N) ,N)))
    (check-equal? (column-of frame "nested")
                  `((list (struct ("s" (list uint8)))) ((,(hash "s" '(1 2))) () ,N))))

  (test-case "a sequence clause of hashes is a struct column"
    (check-equal? (column-of (dataframe [h (in-list (list (hash "a" 1) (hash "a" 2)))]) "h")
                  `((struct ("a" int64)) (,(hash "a" 1) ,(hash "a" 2)))))

  (test-case "a clause of series cells is a list column, not a splice"
    (define s1 (series '(1 2)))
    (define s2 (series '(3)))
    (define frame (dataframe [x (list s1 s2)] [y (list s2 N)]))
    (check-equal? (column-names frame) '("x" "y"))
    (check-equal? (column-of frame "x") '((list int64) ((1 2) (3))))
    (check-equal? (column-of frame "y") `((list int64) ((3) ,N))))

  (test-case "a clause's nested refusal names dataframe in one line"
    (for ([row (in-list
                `(("dataframe: cannot infer a dtype from 1 beside \"x\""
                   ,(lambda () (dataframe [x '(1 "x")])))
                  ("dataframe: cannot infer a dtype from '(1) beside 2"
                   ,(lambda () (dataframe [x '((1) 2)])))
                  ("dataframe: expected a list, vector or series for '(list int64), given 1"
                   ,(lambda () (dataframe [x '(1) #:dtype '(list i64)])))
                  ("dataframe: expected a hash for '(struct (\"a\" int64)), given 1"
                   ,(lambda () (dataframe [x '(1) #:dtype '(struct [a i64])])))
                  ("dataframe: expected 2 elements for '(array int64 2), given '(1)"
                   ,(lambda () (dataframe [x '((1)) #:dtype '(array i64 2)])))))])
      (match-define (list message thunk) row)
      (check-exn (lambda (e)
                   (and (exn:fail:contract? e)
                        (not (exn:fail:contract:blame? e))
                        (equal? (exn-message e) message)))
                 thunk
                 message))))
