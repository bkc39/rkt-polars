#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in polars/private/bulk series->list)
           (only-in polars/private/foreign
                    polars-null series-drop series-drop-count series-dtype series-name
                    series-new-i64 series-new-str)
           (only-in (submod polars/private/foreign internal)
                    named series-new-array series-new-list series-new-struct)
           (only-in polars/tests/test-helpers drops-during settle!))

  (define N polars-null)

  (define (i64s . xs) (series-new-i64 "" xs))

  (define (field name xs) ((named 'test name) (series-new-i64 "" xs)))

  (define (described s)
    (list (series-name s) (series-dtype s) (series->list s)))

  (test-case "the nested constructors assemble rows from their inner and field series"
    (for ([row (in-list
                `((,(lambda () (series-new-list 'test '(list int64) (i64s 1 2 3) '(0 2 2 3)
                                                #"\1\0\1"))
                   ("" (list int64) ((1 2) ,N (3))))
                  (,(lambda () (series-new-list 'test '(list int64) (i64s) '(0 0) #f))
                   ("" (list int64) (())))
                  (,(lambda () (series-new-array 'test '(array int64 2) (i64s 1 2 0 0) 2 2
                                                 #"\1\0"))
                   ("" (array int64 2) (#(1 2) ,N)))
                  (,(lambda () (series-new-array 'test '(array int64 0) (i64s) 0 3 #f))
                   ("" (array int64 0) (#() #() #())))
                  (,(lambda () (series-new-struct 'test '(struct ("a" int64) ("b" string))
                                                  (list (field "a" '(1 2))
                                                        ((named 'test "b") (series-new-str "" '("x" "y"))))
                                                  2 #"\0\1"))
                   ("" (struct ("a" int64) ("b" string)) (,N ,(hash "a" 2 "b" "y"))))
                  (,(lambda () (series-new-struct 'test '(struct) '() 3 #f))
                   ("" (struct) (,(hash) ,(hash) ,(hash))))))])
      (match-define (list build expected) row)
      (check-equal? (described (build)) expected)))

  (test-case "a list series has one row fewer than its offsets, whatever their number"
    (for ([row (in-list '(((0 3) ((1 2 3)))
                          ((0 1 2 3) ((1) (2) (3)))
                          ((0 0 0 1 3) (() () (1) (2 3)))))])
      (match-define (list offsets rows) row)
      (check-equal? (series->list (series-new-list 'test '(list int64) (i64s 1 2 3) offsets #f))
                    rows)))

  (test-case "a refused assembly names the verb, the dtype and polars' reason"
    (for ([row (in-list
                `(("offsets start at 1, not 0"
                   ,(lambda () (series-new-list 'test '(list int64) (i64s 1 2 3) '(1 2 3) #f)))
                  ("offsets fall from 2 to 1 after row 1"
                   ,(lambda () (series-new-list 'test '(list int64) (i64s 1 2 3) '(0 2 1 3) #f)))
                  ("offsets end at 2, but the inner series has 3 values"
                   ,(lambda () (series-new-list 'test '(list int64) (i64s 1 2 3) '(0 1 2) #f)))
                  ("validity buffer holds 1 of 2 rows"
                   ,(lambda () (series-new-list 'test '(list int64) (i64s 1 2) '(0 1 2) #"\1")))
                  ("2 rows of width 2 need 4 values, but the inner series has 3"
                   ,(lambda () (series-new-array 'test '(list int64) (i64s 1 2 3) 2 2 #f)))
                  ("field \"a\" has 2 rows, not 3"
                   ,(lambda () (series-new-struct 'test '(list int64) (list (field "a" '(1 2))) 3
                                                  #f)))
                  ("field \"a\" has 1 rows, not 3"
                   ,(lambda () (series-new-struct 'test '(list int64) (list (field "a" '(1))) 3
                                                  #f)))))])
      (match-define (list reason build) row)
      (check-exn (lambda (e)
                   (equal? (exn-message e)
                           (string-append "test: could not build a series of dtype '(list int64): "
                                          reason)))
                 build
                 reason)))

  (test-case "each assembled series is released once, by its drop"
    (for ([build (list (lambda () (series-new-list 'test '(list int64) (i64s 1) '(0 1) #f))
                       (lambda () (series-new-array 'test '(array int64 1) (i64s 1) 1 1 #f))
                       (lambda () (series-new-struct 'test '(struct ("a" int64))
                                                     (list (field "a" '(1))) 1 #f)))])
      (define s (build))
      (define (drop-and-collect)
        (series-drop s)
        (settle!))
      (check-equal? (drops-during series-drop-count drop-and-collect) 1))))
