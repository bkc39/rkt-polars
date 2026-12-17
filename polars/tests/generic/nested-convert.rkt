#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in racket/list drop make-list take)
           (only-in racket/string string-prefix?)
           (only-in polars
                  agg cast col dataframe dataframe->columns dataframe->hash dataframe->rows dtype
                  group-by head in-dataframe-rows in-series len polars-null polars-null?
                  read-ndjson read-parquet ref series series->list series->vector series-name
                  series? slice sort tail vstack with-columns)
           (prefix-in bulk: (only-in polars/private/bulk in-series))
           (only-in polars/private/foreign series-drop-count)
           (only-in polars/private/generic/core wrap-series)
           (only-in polars/tests/generic/nested-fixtures
                    corpus corpus-column corpus-column-cells corpus-column-name corpus-source
                    deep-null labelled-column labelled-column-dtype labelled-columns nested-data-dir)
           (only-in polars/tests/test-helpers drops-during settle!)
           (only-in threading ~>))

  (define (data name) (build-path nested-data-dir name))
  (define nested (read-ndjson (data "nested.ndjson")))
  (define nulls
    (~> (read-ndjson (data "nested-nulls.ndjson"))
        (with-columns (cast "pair" '(array f64 2)))))
  (define N polars-null)

  (define (cell-dtype? column-dtype)
    (match column-dtype
      [(or `(list ,_) `(array ,_ ,_)) #t]
      [_ #f]))

  (define (plain cell column-dtype)
    (match* (cell column-dtype)
      [((? series?) `(array ,_ ,_)) (list->vector (series->list cell))]
      [((? series?) _) (series->list cell)]
      [(_ _) cell]))

  (define (plains cells column-dtype)
    (for/list ([cell cells]) (plain cell column-dtype)))

  (test-case "every column reads back as Python's to_list"
    (for ([row (in-list (labelled-columns))])
      (match-define (labelled-column label c column-dtype expected) row)
      (check-equal? (dtype c) column-dtype label)
      (check-equal? (series->list c) expected label)))

  (test-case "the readers agree"
    (for ([row (in-list (labelled-columns))])
      (match-define (labelled-column label c column-dtype expected) row)
      (check-equal? (vector->list (series->vector c)) expected label)
      (check-equal? (plains (in-series c) column-dtype) expected label)
      (check-equal? (plains c column-dtype) expected label)
      (check-equal? (plains (for/list ([i (in-range (len c))]) (ref c i)) column-dtype) expected
                    label))
    (for ([entry (in-list (corpus))])
      (match-define (corpus-source source frame columns) entry)
      (define names (map corpus-column-name columns))
      (define expected (map corpus-column-cells columns))
      (define (nth j) (for/list ([cells (in-list expected)]) (list-ref cells j)))
      (define height (len frame))
      (check-equal? (dataframe->rows frame)
                    (for/list ([j (in-range height)]) (list->vector (nth j)))
                    source)
      (check-equal? (dataframe->rows frame #:named? #t)
                    (for/list ([j (in-range height)])
                      (for/hash ([name (in-list names)] [cell (in-list (nth j))])
                        (values name cell)))
                    source)
      (check-equal? (dataframe->columns frame)
                    (map (lambda (name cells) (cons name (list->vector cells))) names expected)
                    source)
      (check-equal? (dataframe->hash frame)
                    (for/hash ([name (in-list names)] [cells (in-list expected)])
                      (values name (list->vector cells)))
                    source)
      (for ([b (in-list '(1 2 3 512))])
        (check-equal? (for/list ([r (in-dataframe-rows frame #:buffer-size b)]) r)
                      (dataframe->rows frame)
                      (format "~a buffer ~a" source b)))))

  (define (check-windows label c expected)
    (define n (length expected))
    (for* ([a (in-range (add1 n))]
           [k (in-range (add1 (- n a)))])
      (check-equal? (series->list (slice c a k)) (take (drop expected a) k)
                    (format "~a slice ~a ~a" label a k)))
    (for ([k (in-range (add1 n))])
      (check-equal? (series->list (head c k)) (take expected k) (format "~a head ~a" label k))
      (check-equal? (series->list (tail c k)) (drop expected (- n k))
                    (format "~a tail ~a" label k)))
    (for ([r (in-list '(1 2 3))])
      (check-equal? (plains (bulk:in-series c #:chunk-rows r #:wrap wrap-series) (dtype c)) expected
                    (format "~a chunk-rows ~a" label r))))

  (test-case "windows and slices read the rows they name"
    (for ([row (in-list (labelled-columns))])
      (match-define (labelled-column label c _ expected) row)
      (check-windows label c expected)))

  (test-case "a column of several chunks reads as one"
    (for ([entry (in-list (corpus))])
      (match-define (corpus-source source frame columns) entry)
      (define twice (vstack frame frame))
      (for ([column (in-list columns)])
        (match-define (corpus-column name _ expected) column)
        (check-windows (format "~a ~a twice" source name) (ref twice name)
                       (append expected expected)))))

  (define (check-shape label cell column-dtype)
    (match* (cell column-dtype)
      [((? polars-null?) _) (void)]
      [(_ `(list ,inner))
       (check-true (list? cell) label)
       (for ([x (in-list cell)]) (check-shape label x inner))]
      [(_ `(array ,inner ,width))
       (check-true (and (vector? cell) (= (vector-length cell) width)) label)
       (check-false (immutable? cell) label)
       (for ([x (in-vector cell)]) (check-shape label x inner))]
      [(_ `(struct . ,fields))
       (check-true (and (hash? cell) (immutable? cell) (hash-equal? cell)) label)
       (check-equal? (hash-count cell) (length fields) label)
       (for ([key (in-list (hash-keys cell))]) (check-true (immutable? key) label))
       (for ([field (in-list fields)])
         (match-define (list name field-dtype) field)
         (check-shape label (hash-ref cell name) field-dtype))]
      [(_ _) (void)]))

  (define (arrays cell)
    (cond
      [(and (vector? cell) (zero? (vector-length cell))) '()]
      [(vector? cell) (cons cell (apply append (map arrays (vector->list cell))))]
      [(list? cell) (apply append (map arrays cell))]
      [(hash? cell) (apply append (map arrays (hash-values cell)))]
      [else '()]))

  (define (inner-dtype column-dtype)
    (match column-dtype
      [`(list ,inner) inner]
      [`(array ,inner ,_) inner]))

  (define (elements-of cell)
    (if (vector? cell) (vector->list cell) cell))

  (define (check-cell label cell elements column-dtype)
    (check-true (series? cell) label)
    (check-equal? (series->list cell) elements label)
    (check-equal? (dtype cell) (inner-dtype column-dtype) label)
    (check-equal? (series-name cell) "" label))

  (test-case "ref and in-series give a series per List or Array cell, as Python's s[i]"
    (for ([row (in-list (labelled-columns))]
          #:when (cell-dtype? (labelled-column-dtype row)))
      (match-define (labelled-column label c column-dtype expected) row)
      (for ([i (in-naturals)] [cell (in-list expected)] [x c] [y (in-series c #:null 'none)])
        (define r (ref c i))
        (cond
          [(polars-null? cell)
           (check-true (polars-null? r) label)
           (check-true (polars-null? x) label)
           (check-eq? y 'none label)]
          [else
           (for ([s (list r x y)]) (check-cell label s (elements-of cell) column-dtype))]))))

  (test-case "a cell of a nested List or Array is a series of series, or of hashes"
    (for ([row (in-list (labelled-columns))]
          #:when (and (cell-dtype? (labelled-column-dtype row))
                      (cell-dtype? (inner-dtype (labelled-column-dtype row)))))
      (match-define (labelled-column label c column-dtype expected) row)
      (for ([cell (in-list expected)] [x c] #:unless (polars-null? cell))
        (for ([inner (in-list (elements-of cell))] [i (in-naturals)])
          (define y (ref x i))
          (if (polars-null? inner)
              (check-true (polars-null? y) label)
              (check-cell label y (elements-of inner) (inner-dtype column-dtype))))))
    (define deep (ref (ref nested "deep") 0))
    (check-equal? (dtype deep) '(struct ("k" (list int64))))
    (check-equal? (series->list deep) (list (hash "k" '(1 2))))
    (check-equal? (ref deep 0) (hash "k" '(1 2))))

  (test-case "cells are fresh lists, mutable vectors and immutable hashes"
    (for ([row (in-list (labelled-columns))])
      (match-define (labelled-column label c column-dtype _) row)
      (for ([cell (in-list (series->list c))]) (check-shape label cell column-dtype))
      (define first-arrays (arrays (series->list c)))
      (define second-arrays (arrays (series->list c)))
      (for* ([x (in-list first-arrays)] [y (in-list second-arrays)])
        (check-false (eq? x y) label))))

  (define agg-rng (vector->pseudo-random-generator (vector 409 409 409 409 409 409)))
  (define (draw n) (random n agg-rng))
  (define (draw-big n) (modulo (+ (* (draw 1000000000) 1000000000) (draw 1000000000)) n))
  (define (gappy make) (for/list ([_ (in-range 40)]) (if (< (draw 5) 1) N (make))))
  (define (from-ints dtype lo hi)
    (series (gappy (lambda () (+ lo (draw-big (- hi lo))))) #:dtype dtype))
  (define (cast-ints target lo hi)
    (cast (from-ints 'int64 lo hi) target))
  (define (cast-strings target)
    (cast (series (gappy (lambda () (vector-ref #("a" "b" "q\"uote" "") (draw 4))))) target))
  (define flat-columns
    (append
     (for/list ([t (in-list '(int8 int16 int32 int64 uint8 uint16 uint32 uint64))])
       (from-ints t 0 100))
     (list (series (gappy (lambda () (/ (- (draw 81) 40) 4.0))) #:dtype 'float64)
           (series (gappy (lambda () (/ (- (draw 81) 40) 4.0))) #:dtype 'float32)
           (series (gappy (lambda () (zero? (draw 2)))))
           (cast-strings 'string)
           (cast-ints 'date -20000 30000)
           (cast-ints 'time 0 86400000000000)
           (cast-ints '(duration milliseconds) -100000000 100000000)
           (cast-ints '(duration microseconds) -100000000 100000000)
           (cast-ints '(duration nanoseconds) -100000000 100000000)
           (cast-ints '(datetime microseconds "Europe/London") 0 2000000000000000)
           (cast-strings 'categorical)
           (cast-strings (list 'enum 'a 'b (string->symbol "q\"uote") '||))
           (series (make-list 40 N)))
     (for/list ([unit (in-list '(milliseconds microseconds nanoseconds))])
       (cast-ints `(datetime ,unit #f) -2000000000000 2000000000000))
     (list (ref (read-parquet (data "produce.parquet")) "price"))))

  (test-case "agg then read is the group of reads"
    (for ([v (in-list flat-columns)])
      (define n (len v))
      (define keys (for/list ([_ (in-range n)]) (draw 5)))
      (define out
        (~> (dataframe ["g" keys] ["v" v]) (group-by "g") (agg (col "v")) (sort "g")))
      (define flat (series->list v))
      (define label (format "~s" (dtype v)))
      (check-equal? (dtype (ref out "v")) (list 'list (dtype v)) label)
      (check-equal? (series->list (ref out "v"))
                    (for/list ([g (in-list (series->list (ref out "g")))])
                      (for/list ([k (in-list keys)] [x (in-list flat)] #:when (= k g)) x))
                    label)))

  (test-case "#:null replaces a null at every depth"
    (define u (string->uninterned-symbol "u"))
    (for ([row (in-list (labelled-columns))])
      (match-define (labelled-column label c column-dtype expected) row)
      (define deep (deep-null expected u))
      (check-equal? (series->list c #:null u) deep label)
      (check-equal? (vector->list (series->vector c #:null u)) deep label)
      (check-equal? (plains (in-series c #:null u) column-dtype)
                    (if (cell-dtype? column-dtype)
                        (for/list ([cell (in-list expected)]) (if (polars-null? cell) u cell))
                        deep)
                    label))
    (for ([entry (in-list (corpus))])
      (match-define (corpus-source source frame _) entry)
      (check-equal? (dataframe->rows frame #:null u) (deep-null (dataframe->rows frame) u) source)
      (check-equal? (dataframe->rows frame #:null u #:named? #t)
                    (deep-null (dataframe->rows frame #:named? #t) u)
                    source)
      (check-equal? (for/list ([r (in-dataframe-rows frame #:null u #:buffer-size 2)]) r)
                    (deep-null (dataframe->rows frame) u)
                    source)
      (check-equal? (dataframe->columns frame #:null u)
                    (for/list ([column (in-list (dataframe->columns frame))])
                      (match-define (cons name cells) column)
                      (cons name (deep-null cells u)))
                    source)
      (check-equal? (dataframe->hash frame #:null u) (deep-null (dataframe->hash frame) u) source)))

  (define tags (ref nested "tags"))
  (define binary (cast (series '("a")) 'binary))
  (define refused
    `(("tags" (list binary) ,(cast tags '(list binary)))
      ("point" (struct ("y" binary)) ,(cast (ref nested "point") '(struct ("y" binary))))
      ("" (array (list binary) 2) ,(cast (series (list N)) '(array (list binary) 2)))))

  (define readers
    `((series->list "series" ,series->list)
      (series->vector "series" ,series->vector)
      (in-series "series" ,in-series)
      (dataframe->rows "column" ,dataframe->rows)
      (in-dataframe-rows "column" ,in-dataframe-rows)
      (dataframe->columns "column" ,dataframe->columns)
      (dataframe->hash "column" ,dataframe->hash)))

  (define refusals
    (for*/list ([refusal (in-list refused)] [reader (in-list readers)])
      (match-define (list name refused-dtype s) refusal)
      (match-define (list who field read) reader)
      (define-values (input flat)
        (if (equal? field "series")
            (values s binary)
            (values (dataframe [s #:name name]) (dataframe [binary #:name name]))))
      (list (format "~a: unsupported dtype\n  ~a: ~s\n  dtype: '~s" who field name refused-dtype)
            read input flat)))

  (define (refusal-drops read x)
    (drops-during series-drop-count
                  (lambda ()
                    (with-handlers ([exn:fail:contract? void]) (read x))
                    (settle!))))

  (test-case "a nested dtype with an unconvertible leaf is refused before any copy"
    (for ([row (in-list refusals)])
      (match-define (list message read input flat) row)
      (check-exn (lambda (e)
                   (and (exn:fail:contract? e) (string-prefix? (exn-message e) message)))
                 (lambda () (read input))
                 message)
      (check-equal? (refusal-drops read input) (refusal-drops read flat)
                    (format "~a allocates" message)))
    (match-define (list (list _ _ binary-tags) (list _ _ binary-point) (list _ _ binary-arrays))
      refused)
    (check-exn #rx"^ref: unsupported dtype '\\(list binary\\)$" (lambda () (ref binary-tags 0)))
    (check-exn #rx"^ref: unsupported dtype '\\(struct \\(\"y\" binary\\)\\)$"
               (lambda () (ref binary-point 0)))
    (check-true (polars-null? (ref binary-tags 2)))
    (check-true (polars-null? (ref binary-point 1)))
    (check-true (polars-null? (ref binary-arrays 0)))
    (check-exn #rx"^ref: index 9 out of bounds for series of length 3$" (lambda () (ref tags 9))))

  (test-case "the reference's conversion examples"
    (check-equal? (series->list (ref nested "tags")) (list '("a" "z") '() N))
    (check-equal? (series->list (ref nested "point"))
                  (list (hash "x" 1.5 "y" "p") N (hash "x" -2.0 "y" "q")))
    (check-equal? (series->list (ref nested "empty")) (list (hash) (hash) (hash)))
    (check-equal? (series->list (ref nested "deep"))
                  (list (list (hash "k" '(1 2))) (list (hash "k" '()) (hash "k" '(3))) '()))
    (check-equal? (series->list (ref nulls "pair"))
                  (list (vector 1.5 N) (vector N N) N (vector 3.0 4.0)))
    (define refusal
      "series->list: unsupported dtype\n  series: \"tags\"\n  dtype: '(list binary)")
    (check-exn (lambda (e) (and (exn:fail:contract? e) (equal? (exn-message e) refusal)))
               (lambda () (series->list (cast (ref nested "tags") '(list binary)))))
    (check-equal? (series->list (ref nulls "xs")) (list (list 1 N) (list N) '() N))
    (check-equal? (series->list (ref nulls "xs") #:null 0) '((1 0) (0) () 0))
    (check-equal? (series->vector (ref nulls "rec"))
                  (vector (hash "a" N "b" "x" "c" (list "p" N))
                          (hash "a" 1 "b" N "c" N)
                          N
                          (hash "a" 2 "b" "y" "c" '())))
    (check-equal? (series->list (ref nulls "deep"))
                  (list (list (hash "k" (list 1 N)) N (hash "k" N)) N '() (list (hash "k" '()))))
    (check-equal? (for/list ([tags (ref nested "tags")])
                    (if (polars-null? tags) 0 (len tags)))
                  '(2 0 0))
    (define first-tags (ref (ref nested "tags") 0))
    (check-equal? (series->list first-tags) '("a" "z"))
    (check-equal? (dtype first-tags) 'string)
    (check-equal? (series-name first-tags) "")
    (check-true (polars-null? (ref (ref nested "tags") 2)))
    (check-equal? (series->list (ref (ref nulls "pair") 0)) (list 1.5 N))
    (check-equal? (ref (ref nested "point") 0) (hash "x" 1.5 "y" "p"))
    (check-true (polars-null? (ref (ref nested "point") 1)))
    (check-equal? (hash-ref (dataframe->hash nested #:columns '("scores")) "scores")
                  (vector '(1 2) '(3) '(4 5)))
    (check-equal? (dataframe->rows nested #:columns '("id" "point") #:named? #t)
                  (list (hash "id" 1 "point" (hash "x" 1.5 "y" "p"))
                        (hash "id" 2 "point" N)
                        (hash "id" 3 "point" (hash "x" -2.0 "y" "q"))))))
