#lang racket/base

(require (only-in racket/file file->value)
         (only-in racket/match match)
         (only-in polars column-names dataframe? dtype ref series->list series-name)
         (only-in polars/tests/generic/nested-fixtures record-value))

(provide columns-of make-runner read-record recorded-columns)

(define (columns-of x)
  (define (column name s)
    (list name (dtype s) (series->list s)))
  (if (dataframe? x)
      (for/list ([name (in-list (column-names x))]) (column name (ref x name)))
      (list (column (series-name x) x))))

(define (read-record path)
  (make-immutable-hasheq (file->value path)))

(define (recorded-columns recorded name)
  (match (hash-ref recorded name)
    [(list (list names dtypes cells) ...)
     (for/list ([name (in-list names)] [d (in-list dtypes)] [vs (in-list cells)])
       (list name d (for/list ([v (in-list vs)]) (record-value v d))))]
    [_ #f]))

(define-namespace-anchor anchor)

(define (make-runner fixtures #:require [specs '()])
  (define namespace
    (parameterize ([current-namespace (namespace-anchor->empty-namespace anchor)])
      (namespace-require 'racket/base)
      (namespace-require 'polars)
      (for-each namespace-require specs)
      (for ([fixture (in-list fixtures)])
        (eval `(define ,@fixture)))
      (current-namespace)))
  (lambda (form) (eval form namespace)))
