#lang racket/base

(module+ test
  (require rackunit
           (only-in ffi/unsafe _int64)
           (only-in gregor ->datetime/local ->tzid ->utc-offset date datetime)
           (only-in racket/match match match-define)
           (only-in racket/sequence sequence->list)
           (only-in polars cast head len read-parquet ref series)
           (only-in polars/private/bulk
                    dataframe->columns dataframe->f64vector in-dataframe-rows in-series series->list
                    series->vector)
           (only-in (submod polars/private/bulk internal)
                    series-copy-list series-copy-list/raw series-copy-struct series-copy-struct/raw
                    series-nested-value)
           (only-in polars/private/foreign
                    dataframe-drop dataframe-drop-count dataframe-new polars-null polars-null?
                    series-cast series-drop series-drop-count series-new-i32 series-new-i64
                    series-new-str series-new-str/vec series-ref)
           (only-in polars/private/resource with-raw-buffer)
           (only-in polars/tests/gc-pressure call-with-collections)
           (only-in polars/tests/generic/nested-fixtures
                    corpus corpus-column corpus-frame corpus-source corpus-source-columns
                    nested-data-dir)
           (only-in polars/tests/test-helpers drops-during drops-once settle!))

  (define (gappy-ints n)
    (for/list ([i (in-range n)])
      (if (memv (modulo i 7) '(0 3)) polars-null (- (* i 1000) 7))))
  (define (gappy-strs n)
    (for/list ([i (in-range n)])
      (if (memv (modulo i 5) '(1 4)) polars-null (make-string (modulo i 4) #\y))))

  (for* ([chunk-rows '(1 2 3 7)]
         [n (list 0 (sub1 chunk-rows) chunk-rows (add1 chunk-rows) (* 2 chunk-rows)
                  (add1 (* 2 chunk-rows)))]
         [s (let ([strs (series-new-str "x" (gappy-strs n))])
              (list (series-new-i64 "x" (gappy-ints n))
                    strs
                    (series-cast strs 'categorical)
                    (series-cast strs '(enum yyy || yy y))))])
    (define refs (for/list ([i (in-range n)]) (series-ref s i)))
    (check-equal? (sequence->list (in-series s #:chunk-rows chunk-rows)) refs)
    (check-equal? (series->list s) refs))

  (define many-strings
    (for/list ([i (in-range 300000)])
      (case (modulo i 5)
        [(0) polars-null]
        [(1) ""]
        [(2) (format "ünïcödé ~a 東京 😀" i)]
        [(3) (string #\a #\nul #\b)]
        [else (number->string i)])))
  (for ([build (list series-new-str
                     (lambda (name strings) (series-new-str/vec name (list->vector strings))))])
    (define-values (many-series collections)
      (call-with-collections (lambda () (build "many" many-strings))))
    (check > collections 1)
    (check-equal? (series->list many-series) many-strings))

  (for* ([chunk-rows '(1 3 7)]
         [unit '(milliseconds microseconds nanoseconds)]
         [zone '("Europe/Brussels" "America/New_York" "UTC")])
    (define n 11)
    (define zoned
      (series-cast (series-new-i64 "t" (for/list ([i (in-range n)])
                                         (if (= i 4) polars-null (* (- i 5) 1800000 i))))
                   (list 'datetime unit zone)))
    (define refs (for/list ([i (in-range n)]) (series-ref zoned i)))
    (check-equal? (sequence->list (in-series zoned #:chunk-rows chunk-rows)) refs)
    (check-equal? (series->list zoned) refs)
    (check-equal? (vector->list (series->vector zoned)) refs)
    (check-equal? (for/list ([row (in-dataframe-rows (dataframe-new (list zoned))
                                                     #:buffer-size chunk-rows)])
                    (vector-ref row 0))
                  refs))

  (define (wall-clock v)
    (if (polars-null? v) v (list (->datetime/local v) (->utc-offset v) (->tzid v))))
  (for ([value (list 9223369200000000001 (+ (- (sub1 (expt 2 63))) 3600000000000))]
        [zone '("Asia/Tokyo" "America/New_York")]
        [expected (list (list (datetime 2262 4 12 8 0 0 1) 32400 "Asia/Tokyo")
                        (list (datetime 1677 9 20 20 16 41 145224193) -17762
                              "America/New_York"))])
    (define edge (series-cast (series-new-i64 "t" (list polars-null value))
                              (list 'datetime 'nanoseconds zone)))
    (check-equal? (map wall-clock (series->list edge)) (list polars-null expected))
    (check-equal? (for/list ([row (in-dataframe-rows (dataframe-new (list edge))
                                                     #:buffer-size 1)])
                    (wall-clock (vector-ref row 0)))
                  (list polars-null expected)))

  (define carriers (series-cast (series-new-str "c" '("UA" "AA" "UA")) 'categorical))
  (define (released-by thunk)
    (for ([_ (in-range 4)]) (collect-garbage))
    (define before (series-drop-count))
    (for ([_ (in-range 20)]) (thunk))
    (for ([_ (in-range 4)]) (collect-garbage) (sleep 0.1))
    (- (series-drop-count) before))
  (check >= (released-by (lambda () (series->list carriers))) 20)

  (define two-columns
    (dataframe-new (list (series-new-i32 "x" '(1 2)) (series-new-str "s" '("a" "b")))))
  (check-equal? (drops-during series-drop-count (lambda () (dataframe->columns two-columns))) 2)
  (check-exn #rx"^dataframe->f64vector: not a numeric column"
             (lambda () (dataframe->f64vector two-columns)))
  (check-equal? (drops-during series-drop-count
                              (lambda ()
                                (with-handlers ([exn:fail:contract? void])
                                  (dataframe->f64vector two-columns))))
                2)

  (define past-chrono-date (series-cast (series-new-i32 "d" '(2000000000)) 'date))
  (check-equal? (series-ref past-chrono-date 0) (date 5477784 1 6))
  (check-equal? (series->list past-chrono-date) (list (date 5477784 1 6)))
  (define past-chrono-zoned
    (series-cast (series-new-i64 "k" '(9000000000000000000)) '(datetime microseconds "Europe/Brussels")))
  (check-exn #rx"^series->list: cannot read a datetime in \"Europe/Brussels\": polars panicked: "
             (lambda () (series->list past-chrono-zoned)))
  (check-exn #rx"^series-ref: cannot read a datetime in \"Europe/Brussels\": polars panicked: "
             (lambda () (series-ref past-chrono-zoned 0)))

  (define nested-frame (corpus-frame "nested.ndjson"))
  (define tags (ref nested-frame "tags"))
  (define point (ref nested-frame "point"))

  (define (nested-columns)
    (for*/list ([entry (in-list (corpus))]
                [column (in-list (corpus-source-columns entry))])
      (match-define (corpus-source source frame _) entry)
      (match-define (corpus-column name column-dtype _) column)
      (list (format "~a ~a" source name) (ref frame name) column-dtype)))

  (define prices (ref (read-parquet (build-path nested-data-dir "produce.parquet")) "price"))
  (define flat-costs (make-hash))
  (define (flat-cost leaf)
    (hash-ref! flat-costs leaf
               (lambda ()
                 (define s (match leaf
                             [`(decimal 10 2) prices]
                             [_ (cast (series (list polars-null polars-null)) leaf)]))
                 (drops-during series-drop-count (lambda () (series->list s))))))

  (define (copies column-dtype)
    (match column-dtype
      [(or `(list ,inner) `(array ,inner ,_))
       (match-define (list s f) (copies inner))
       (list (add1 s) f)]
      [`(struct . ,fields)
       (for/fold ([s 0] [f 1] #:result (list s f)) ([field (in-list fields)])
         (match-define (list _ field-dtype) field)
         (match-define (list s* f*) (copies field-dtype))
         (values (+ s 1 s*) (+ f f*)))]
      [_ (list (flat-cost column-dtype) 0)]))

  (define (drop-counts)
    (list (series-drop-count) (dataframe-drop-count)))

  (test-case "L9: a nested read releases each inner series and frame before it returns"
    (define columns
      (for/list ([row (in-list (nested-columns))])
        (match-define (list label c column-dtype) row)
        (list label c (copies column-dtype) (and (>= (len c) 5) (head c 5)))))
    (settle!)
    (define before (drop-counts))
    (for ([row (in-list columns)])
      (match-define (list label c cost five) row)
      (define start (drop-counts))
      (series->list c)
      (check-equal? (map - (drop-counts) start) cost label)
      (when five
        (define chunked (drop-counts))
        (sequence->list (in-series five #:chunk-rows 2))
        (check-equal? (map - (drop-counts) chunked) (map (lambda (n) (* 3 n)) cost)
                      (format "~a in blocks of 2" label))))
    (define after (drop-counts))
    (settle!)
    (check-equal? (drop-counts) after (format "left to the collector, from ~a" before)))

  (test-case "a refused nested dtype allocates nothing"
    (for ([refused (list (cast tags '(list binary))
                         (cast (series (list polars-null)) '(array (list binary) 2)))])
      (settle!)
      (define before (drop-counts))
      (check-exn #rx"unsupported dtype" (lambda () (series->list refused)))
      (check-equal? (drop-counts) before)))

  (test-case "series-nested-value reads one row, as ref returns it"
    (check-equal? (series-nested-value 'ref tags 0) '("a" "z"))
    (check-equal? (series-nested-value 'ref tags 1) '())
    (check-equal? (series-nested-value 'ref point 2) (hash "x" -2.0 "y" "q"))
    (check-exn (lambda (e)
                 (and (not (exn:fail:contract? e))
                      (equal? (exn-message e) "ref: unsupported dtype '(list binary)")))
               (lambda () (series-nested-value 'ref (cast tags '(list binary)) 0))))

  (test-case "the nested copies refuse a bad window under the verb, naming the reason"
    (with-raw-buffer ([offsets 2 _int64])
      (check-exn (lambda (e)
                   (equal? (exn-message e)
                           (string-append "series->list: could not copy a series of dtype"
                                          " '(list string): rows 5..6 out of range for a series"
                                          " of length 3")))
                 (lambda () (series-copy-list 'series->list tags '(list string) 5 1 offsets #f))))
    (check-exn (lambda (e)
                 (equal? (exn-message e)
                         (string-append "series->list: could not copy a series of dtype"
                                        " '(struct (\"x\" float64) (\"y\" string)): rows 2..7 out"
                                        " of range for a series of length 3")))
               (lambda ()
                 (series-copy-struct 'series->list point '(struct ("x" float64) ("y" string))
                                     2 5 #f))))

  (test-case "the series and frame the nested copies return are released once"
    (with-raw-buffer ([offsets 4 _int64])
      (check-equal? (drops-once series-drop-count series-drop
                                (lambda () (series-copy-list/raw tags 0 3 offsets 4 #f 0)))
                    1)
      (check-equal? (drops-once series-drop-count void
                                (lambda () (series-copy-list/raw tags 0 3 offsets 4 #f 0)))
                    1))
    (check-equal? (drops-once dataframe-drop-count dataframe-drop
                              (lambda () (series-copy-struct/raw point 0 3 #f 0)))
                  1)
    (check-equal? (drops-once dataframe-drop-count void
                              (lambda () (series-copy-struct/raw point 0 3 #f 0)))
                  1)))
