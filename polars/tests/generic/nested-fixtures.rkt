#lang racket/base

(require racket/runtime-path
         (only-in racket/file file->value)
         (only-in racket/list first make-list range remove-duplicates)
         (only-in racket/match == match match* match-define)
         (only-in racket/promise delay force)
         (only-in gregor moment)
         (only-in polars
                  agg cast col dataframe group-by polars-null polars-null? read-json read-ndjson
                  read-parquet ref select series sort with-columns)
         (only-in polars/tests/generic/nested-gen unbuildable-leaf?)
         (only-in polars/tests/generic/test-fixtures rktd-value)
         (only-in threading ~>))

(provide agg-frame buildable-columns corpus corpus-entry corpus-frame deep-null labelled-columns nested-data-dir
         nested-section print-cases record-value
         (struct-out corpus-column)
         (struct-out corpus-source)
         (struct-out labelled-column))

(struct corpus-source (name frame columns))
(struct corpus-column (name dtype cells))
(struct labelled-column (label series dtype cells))

(define-runtime-path nested-data-dir "../../scribblings/data")

(define nested-record
  (file->value (build-path nested-data-dir "nested-values-expected.rktd")))

(define (nested-section name)
  (hash-ref nested-record name))

(define (record-value v dtype)
  (match* (v dtype)
    [('null _) polars-null]
    [(_ `(list ,inner)) (for/list ([x (in-list v)]) (record-value x inner))]
    [(_ `(array ,inner ,_)) (for/vector #:length (length v) ([x (in-list v)])
                              (record-value x inner))]
    [(_ `(struct . ,fields))
     (for/hash ([field (in-list fields)] [pair (in-list v)])
       (match-define (list name field-dtype) field)
       (match-define (list (== name) x) pair)
       (values (string->immutable-string name) (record-value x field-dtype)))]
    [((list 'moment y mo d h mi s ns zone) _) (moment y mo d h mi s ns #:tz zone)]
    [(_ (or 'categorical `(enum . ,_))) (string->symbol v)]
    [(_ _) (rktd-value v)]))

(define (deep-null v u)
  (cond
    [(polars-null? v) u]
    [(list? v) (for/list ([x (in-list v)]) (deep-null x u))]
    [(vector? v) (for/vector #:length (vector-length v) ([x (in-vector v)]) (deep-null x u))]
    [(hash? v) (for/hash ([(k x) (in-hash v)]) (values k (deep-null x u)))]
    [else v]))

(define agg-table
  '(("boolean" #f (#t null #f))
    ("string" #f ("q\"uote" "a\nb" null))
    ("float64" #f (+nan.0 1e20 null))
    ("date" date (19724 null 0))
    ("zoned" (datetime microseconds "Europe/London") (1704164400000000 1719889200000000 null))
    ("duration" (duration microseconds) (90000005 null 0))
    ("categorical" categorical ("b" null "a"))
    ("binary" binary ("ab\u0000" null "x"))))

(define (grouped g v)
  (~> (dataframe ["g" g] ["v" v]) (group-by "g") (agg (col "v")) (sort "g") (select "v")))

(define (agg-frame name)
  (match name
    ["long" (grouped (make-list 12 1) (range 12))]
    ["rows" (grouped (range 12) (range 12))]
    [_
     (match-define (list _ target cells) (assoc name agg-table))
     (define s (series (for/list ([v (in-list cells)]) (if (eq? v 'null) polars-null v))))
     (grouped '(1 1 2) (if target (cast s target) s))]))

(define (source-frame source)
  (match source
    [(regexp #rx"^agg:(.*)$" (list _ name)) (agg-frame name)]
    [(regexp #rx"[.]ndjson$") (read-ndjson (build-path nested-data-dir source))]
    [(regexp #rx"[.]json$") (read-json (build-path nested-data-dir source))]
    [_ (read-parquet (build-path nested-data-dir source))]))

(define (cast-frame frame rows)
  (for/fold ([frame frame]) ([row (in-list rows)])
    (match row
      [(list _ _ #f _ _) frame]
      [(list _ name target _ _) (with-columns frame (cast name target))])))

(define (load-corpus)
  (define rows (nested-section 'columns))
  (for/list ([source (in-list (remove-duplicates (map first rows)))])
    (define mine (filter (lambda (row) (equal? (first row) source)) rows))
    (corpus-source source
                   (cast-frame (source-frame source) mine)
                   (for/list ([row (in-list mine)])
                     (match-define (list _ name _ dtype cells) row)
                     (corpus-column name dtype
                                    (for/list ([cell (in-list cells)])
                                      (record-value cell dtype)))))))

(define loaded-corpus (delay (load-corpus)))

(define (corpus)
  (force loaded-corpus))

(define (labelled-columns)
  (for*/list ([entry (in-list (corpus))]
              [column (in-list (corpus-source-columns entry))])
    (match-define (corpus-source source frame _) entry)
    (match-define (corpus-column name dtype cells) column)
    (labelled-column (format "~a ~a" source name) (ref frame name) dtype cells)))

(define (buildable-columns)
  (filter (lambda (column) (not (unbuildable-leaf? (labelled-column-dtype column))))
          (labelled-columns)))

(define (corpus-entry name)
  (for/first ([entry (in-list (corpus))] #:when (equal? (corpus-source-name entry) name))
    entry))

(define (corpus-frame name)
  (corpus-source-frame (corpus-entry name)))

(define (print-cases)
  (define frames (make-hash))
  (for/list ([row (in-list (nested-section 'prints))])
    (match-define (list case-name source name target repr) row)
    (define c (ref (hash-ref! frames source (lambda () (source-frame source))) name))
    (list case-name (if target (cast c target) c) repr)))
