#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in racket/file delete-directory/files make-temporary-directory)
           (only-in polars
                    dataframe dtype polars-null read-ndjson read-parquet ref series series->list
                    write-ndjson write-parquet)
           (only-in racket/sequence in-slice)
           (only-in polars/private/resource with-release)
           (only-in polars/tests/generic/nested-gen generated-cases json-leaves witness-dtype))

  (define N polars-null)

  (define (named-columns cases)
    (for/list ([c (in-list cases)] [i (in-naturals)])
      (match-define (list spelled _ v) c)
      (series v #:dtype spelled #:name (format "c~a" i))))

  (define (frames cases width)
    (for/list ([batch (in-slice width cases)]) batch))

  (define (as-read-dtype d)
    (match d
      [`(array ,inner ,_) `(list ,(as-read-dtype inner))]
      [`(list ,inner) `(list ,(as-read-dtype inner))]
      [`(struct (,names ,dtypes) ...) `(struct ,@(map list names (map as-read-dtype dtypes)))]
      [_ d]))

  (define (as-read-cells v)
    (match v
      [(? vector?) (map as-read-cells (vector->list v))]
      [(? list?) (map as-read-cells v)]
      [(? hash?) (for/hash ([(name x) (in-hash v)]) (values name (as-read-cells x)))]
      [_ v]))

  (define (round-trip write read frame)
    (with-release ([dir (make-temporary-directory "rkt-polars-nested-io-~a") delete-directory/files])
      (define path (build-path dir "frame"))
      (write frame path)
      (read path)))

  (test-case "a parquet file gives back every generated nested column"
    (for ([batch (in-list (frames (generated-cases 300 #:seed 411 #:rows 6 #:min-fields 1) 20))])
      (define back (round-trip write-parquet read-parquet (dataframe (named-columns batch))))
      (for ([c (in-list batch)] [i (in-naturals)])
        (match-define (list spelled d v) c)
        (define column (ref back (format "c~a" i)))
        (check-equal? (dtype column) d (format "~s" spelled))
        (check-equal? (series->list column) v (format "~s" spelled)))))

  (test-case "parquet refuses a struct with no fields"
    (check-exn #rx"no child field"
               (lambda ()
                 (round-trip write-parquet read-parquet
                             (dataframe [s (list (hash) N) #:dtype '(struct)])))))

  (test-case "an NDJSON file gives back lists, arrays as lists and structs, all-null positions as null"
    (for ([batch (in-list (frames (generated-cases 100 #:seed 412 #:rows 6 #:min-fields 1
                                                   #:leaves json-leaves
                                                   #:kinds '(list array struct)
                                                   #:finite? #t)
                                  10))])
      (define back (round-trip write-ndjson read-ndjson (dataframe (named-columns batch))))
      (for ([c (in-list batch)] [i (in-naturals)])
        (match-define (list spelled d v) c)
        (define column (ref back (format "c~a" i)))
        (define read-cells (as-read-cells v))
        (check-equal? (dtype column) (witness-dtype (as-read-dtype d) read-cells)
                      (format "~s" spelled))
        (check-equal? (series->list column) read-cells (format "~s" spelled)))))

  (test-case "an NDJSON file reads an Array back as a List, a null row as null"
    (for ([row (in-list `(((array i64 2) (#(1 2) #(3 ,N)) (list int64) ((1 2) (3 ,N)))
                          ((array i64 2) (#(1 2) ,N #(3 4)) (list int64) ((1 2) ,N (3 4)))
                          ((list (array i64 2)) ((#(1 2) ,N) ,N) (list (list int64))
                                                (((1 2) ,N) ,N))
                          ((struct [p (array i64 2)]) (,(hash "p" N) ,(hash "p" #(3 4)))
                                                      (struct ("p" (list int64)))
                                                      (,(hash "p" N) ,(hash "p" '(3 4))))
                          ((array str 1) (#("a") #(,N)) (list string) (("a") (,N)))
                          ((list (array f64 2)) ((#(1.5 2.0)) ()) (list (list float64))
                                                (((1.5 2.0)) ()))
                          ((struct [p (array i64 2)]) (,(hash "p" #(1 2)))
                                                      (struct ("p" (list int64)))
                                                      (,(hash "p" '(1 2))))))])
      (match-define (list d v back-dtype back-values) row)
      (define back (round-trip write-ndjson read-ndjson (dataframe [x v #:dtype d])))
      (check-equal? (dtype (ref back "x")) back-dtype (format "~s" d))
      (check-equal? (series->list (ref back "x")) back-values (format "~s" d)))))
