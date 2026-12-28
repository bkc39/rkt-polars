#lang racket/base

(require racket/match
         (only-in racket/contract/base
                  and/c flat-named-contract listof or/c unsupplied-arg?)
         (only-in racket/list check-duplicates)
         (only-in polars/private/c-integer
                  int64/c positive-size/c size-max size/c uint32/c))

(provide column-index/c column-name/c columns->arguments columns/c distinct-names? distinct? given
         positive-size/c row-index/c size-max size/c)

(define row-index/c uint32/c)

(define column-index/c int64/c)

(define column-name/c (flat-named-contract 'column-name/c (procedure-rename string? 'column-name?)))

(define (distinct? vs)
  (not (check-duplicates vs)))

(define (distinct-names? pairs)
  (distinct? (map car pairs)))

(define columns/c
  (flat-named-contract
   'columns/c
   (or/c (and/c (listof column-name/c) distinct?)
         (and/c (listof column-index/c) distinct?)
         #f)))

;; The kinds are ColumnsArg's, in rust/src/lazyframe/selection.rs.
(define (columns->arguments columns)
  (match columns
    [#f (values 0 '() '())]
    [(list (? string?) ...) (values 1 columns '())]
    [_ (values 2 '() columns)]))

(define (given v [default #f])
  (if (unsupplied-arg? v) default v))
