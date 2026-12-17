#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in racket/sequence sequence->list)
           (only-in polars dtype in-series len polars-null? read-parquet ref series series->list)
           (only-in polars/private/dtype-spelling normalize-dtype)
           (only-in polars/tests/generic/nested-fixtures
                    buildable-columns labelled-column labelled-column-label nested-data-dir)
           (only-in polars/tests/generic/nested-gen generated-cases))

  (define cases (generated-cases 300))

  (define (check-built s expected-dtype expected-values label)
    (check-equal? (dtype s) expected-dtype label)
    (check-equal? (series->list s) expected-values label))

  (define (reshaped mode dtype v)
    (define (cell element xs)
      (match mode
        ['series (series xs #:dtype element)]
        [_ xs]))
    (match* (dtype v)
      [(_ (? polars-null?)) v]
      [(`(list ,element) _)
       (define xs (for/list ([x (in-list v)]) (reshaped mode element x)))
       (if (eq? mode 'shapes) (list->vector xs) (cell element xs))]
      [(`(array ,element ,_) _)
       (define xs (for/list ([x (in-vector v)]) (reshaped mode element x)))
       (match mode
         ['shapes xs]
         ['series (cell element xs)]
         [_ (list->vector xs)])]
      [(`(struct (,names ,elements) ...) _)
       (for/hash ([name (in-list names)] [element (in-list elements)])
         (values (if (eq? mode 'symbols) (string->symbol name) name)
                 (reshaped mode element (hash-ref v name))))]
      [(_ _) v]))

  (test-case "a generated column reads back as built, with the normalized dtype"
    (for ([c (in-list cases)])
      (match-define (list spelled d v) c)
      (define label (format "~s" spelled))
      (check-equal? (normalize-dtype spelled) d label)
      (check-built (series v #:dtype spelled) d v label)))

  (test-case "vector, list and series cells and symbol keys build the same column"
    (for* ([c (in-list cases)]
           [mode (in-list '(shapes series symbols))])
      (match-define (list spelled d v) c)
      (define label (format "~a ~s" mode spelled))
      (define cells (for/list ([x (in-list v)]) (reshaped mode d x)))
      (check-built (series cells #:dtype spelled) d v label)
      (check-built (series (list->vector cells) #:dtype spelled) d v label)))

  (define (check-cells-round-trip s label)
    (define d (dtype s))
    (define expected (series->list s))
    (for ([cells (list (for/list ([c (in-series s)]) c)
                       (sequence->list s)
                       (for/list ([i (in-range (len s))]) (ref s i)))])
      (check-built (series cells #:dtype d) d expected label))
    (match d
      [`(list ,_)
       #:when (for/or ([x (in-list expected)]) (not (polars-null? x)))
       (check-built (series (for/list ([c (in-series s)]) c)) d expected label)]
      [_ (void)]))

  (test-case "the cells ref and in-series give back build the column again"
    (for ([c (in-list cases)])
      (match-define (list spelled _ v) c)
      (check-cells-round-trip (series v #:dtype spelled) (format "~s" spelled)))
    (for ([column (in-list (buildable-columns))])
      (match-define (labelled-column label s _ _) column)
      (check-cells-round-trip s label)))

  (test-case "Python's values build Python's column"
    (define parquet (read-parquet (build-path nested-data-dir "nested-values.parquet")))
    (for ([column (in-list (buildable-columns))])
      (match-define (labelled-column label s d cells) column)
      (define built (series cells #:dtype d))
      (check-built built d cells label)
      (check-equal? (series->list built) (series->list s) label)
      (match (regexp-match #rx"^nested-values[.]parquet (.*)$" label)
        [(list _ name) (check-built built (dtype (ref parquet name)) (series->list (ref parquet name))
                                    label)]
        [#f (void)])))

  (test-case "the parquet fixtures are among the columns built"
    (check-not-false
     (for/or ([column (in-list (buildable-columns))])
       (regexp-match? #rx"^nested-values[.]parquet " (labelled-column-label column))))))
