#lang racket/base

(module+ test
  (require rackunit
           (only-in racket/contract/base contract-name the-unsupplied-arg)
           (only-in polars/private/io-contracts
                    column-index/c column-name/c columns->arguments columns/c distinct-names?
                    distinct? given positive-size/c row-index/c size-max size/c))

  (check-true (row-index/c 0))
  (check-true (row-index/c (sub1 (expt 2 32))))
  (check-false (row-index/c (expt 2 32)))
  (check-false (row-index/c -1))
  (check-true (column-index/c (- (expt 2 63))))
  (check-true (column-index/c (sub1 (expt 2 63))))
  (check-false (column-index/c (expt 2 63)))
  (check-false (column-index/c (sub1 (- (expt 2 63)))))
  (check-true (column-name/c ""))
  (check-true (column-name/c "a b"))
  (check-true (column-name/c "a\u0000b"))
  (check-false (column-name/c 'a))
  (check-false (column-name/c #"a"))
  (for ([columns (list #f '() '("a") '(0 -1) (list (- (expt 2 63))))])
    (check-true (columns/c columns) (format "~s" columns)))
  (for ([columns (list '("a" "a") '(0 0) '("a" 0) "a" 0 '(1.0) (list (expt 2 63)) '(a))])
    (check-false (columns/c columns) (format "~s" columns)))
  (check-equal? (contract-name columns/c) 'columns/c)
  (for ([columns '(#f () ("a") (0 -1))]
        [arguments '((0 () ()) (1 () ()) (1 ("a") ()) (2 () (0 -1)))])
    (check-equal? (call-with-values (lambda () (columns->arguments columns)) list) arguments))
  (check-true (distinct? '(1 2 3)))
  (check-false (distinct? '("a" "b" "a")))
  (check-true (distinct-names? '(("a" . 1) ("b" . 1))))
  (check-false (distinct-names? '(("a" . 1) ("a" . 2))))
  (check-equal? (given 3 0) 3)
  (check-equal? (given #f 0) #f)
  (check-equal? (given the-unsupplied-arg 0) 0)
  (check-equal? (given the-unsupplied-arg) #f)
  (check-equal? (map contract-name
                     (list size/c positive-size/c row-index/c column-index/c column-name/c))
                `((integer-in 0 ,size-max) (integer-in 1 ,size-max) (integer-in 0 ,(sub1 (expt 2 32)))
                  (integer-in ,(- (expt 2 63)) ,(sub1 (expt 2 63))) column-name/c)))
