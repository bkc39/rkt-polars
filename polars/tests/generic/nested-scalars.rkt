#lang racket/base

(module+ test
  (require rackunit
           racket/match
           racket/runtime-path
           (only-in racket/file file->value)
           (only-in racket/list last)
           (only-in racket/string string-contains?)
           (prefix-in p: (only-in polars first last max mean min n-unique std sum var))
           (only-in polars dtype polars-null series series->list)
           (only-in polars/tests/generic/nested-fixtures record-value)
           (only-in polars/tests/test-helpers contract-violation-of who-prefix))

  (define-runtime-path expected-file "../../scribblings/data/nested-scalars-expected.rktd")

  (define N polars-null)

  (define readers
    (hasheq 'first p:first 'last p:last 'min p:min 'max p:max 'sum p:sum 'mean p:mean
            'std p:std 'var p:var 'n-unique p:n-unique))

  (define partial-rows
    (hasheq 'list (list '(1 2) N '(3))
            'array (list (vector 1 2) N (vector 3 4))
            'struct (list (hash "a" 1) N (hash "a" 3))))

  (define (fixture kind case dt)
    (define rows
      (match case
        ['empty '()]
        ['all-null (list N N)]
        ['partial (hash-ref partial-rows kind)]))
    (series rows #:name "v" #:dtype dt))

  (define (value-dtype op dt)
    (match op
      [(or 'first 'last) dt]
      ['n-unique 'uint32]
      [_ 'float64]))

  (for ([row (in-list (file->value expected-file))])
    (match-define (list op kind case dt outcome) row)
    (define s (fixture kind case dt))
    (define (run) ((hash-ref readers op) s))
    (test-case (format "~a of a ~a series, ~a, reads as Python's" op kind case)
      (check-equal? (dtype s) dt)
      (match outcome
        [(list 'value v) (check-equal? (run) (record-value v (value-dtype op dt)))]
        [(list 'raises _ reason)
         (check-exn (lambda (e)
                      (and (regexp-match? (who-prefix op) (exn-message e))
                           (string-contains? (exn-message e) reason)
                           (not (string-contains? (exn-message e) "unsupported dtype"))))
                    run)])))

  (test-case "first and last read a series as series->list does, for every dtype"
    (for ([s (in-list (list (series (list '(1 2) N '()) #:dtype '(list i64))
                            (series (list (vector 1 2) (vector 3 4)) #:dtype '(array i64 2))
                            (series (list (hash "a" '(1) "b" "x") N))
                            (series (list N 2 3))
                            (series (list "a" N))))])
      (check-equal? (p:first s) (car (series->list s)))
      (check-equal? (p:last s) (last (series->list s)))))

  (test-case "first and last of an empty series are polars-null"
    (for ([dt (in-list '(i64 (list i64) (array i64 2) (struct [a i64])))])
      (define s (series '() #:dtype dt))
      (check-equal? (list (p:first s) (p:last s)) (list N N))))

  (test-case "first and last keep reading Racket lists"
    (check-equal? (list (p:first '(1 2 3)) (p:last '(1 2 3))) '(1 3)))

  (test-case "first and last take a series, an expression, a column name or a pair"
    (for ([reader (list p:first p:last)])
      (check-exn (contract-violation-of (object-name reader)) (lambda () (reader 3)))
      (check-exn (contract-violation-of (object-name reader)) (lambda () (reader '()))))))
