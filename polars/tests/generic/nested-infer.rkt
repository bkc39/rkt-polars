#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in racket/contract exn:fail:contract:blame?)
           (only-in racket/file file->value)
           (only-in polars dtype polars-null series series->list)
           (only-in polars/tests/generic/nested-fixtures nested-data-dir record-value)
           (only-in polars/tests/generic/nested-gen
                    complete-keys generated-cases inferable-leaves witness-dtype))

  (define N polars-null)

  (define record
    (for/hash ([row (in-list (file->value (build-path nested-data-dir
                                                      "nested-build-expected.rktd")))])
      (values (car row) (cdr row))))

  (define (outcome thunk)
    (with-handlers ([exn:fail? (lambda (e)
                                 (list 'refused (exn-message e) (exn:fail:contract? e)
                                       (exn:fail:contract:blame? e)))])
      (define s (thunk))
      (list 'built (dtype s) (series->list s))))

  (define (build input spelling)
    (if spelling
        (lambda () (series input #:dtype spelling))
        (lambda () (series input))))

  (define (recorded-built python)
    (match python
      [`(ok ,d ,vals) (list 'built d (for/list ([v (in-list vals)]) (record-value v d)))]
      [_ #f]))

  (define (h . kvs) (apply hash kvs))

  (define (take-refusal ours)
    (match ours
      [(list 'refused message _ #f) message]
      [_ ours]))

  (define table
    `((ll ((1 2) (3)) #f same)
      (mix ((1 2.5) (3)) #f (ours (list float64) ((1.0 2.5) (3.0))) (raise "TypeError"))
      (mix-later ((1) (2.5)) #f (ours (list float64) ((1.0) (2.5)))
                 (ok (list int64) ((1) (2))))
      (mix-first ((2.5) (1)) #f same)
      (empties (() ()) #f same)
      (null-elt ((,N) ,N) #f same)
      (null-row (,N (1)) #f same)
      (depth ((1) 2) #f "series: cannot infer a dtype from '(1) beside 2")
      (depth-in (((1)) (2)) #f
                (ours-refused "series: cannot infer a dtype from '(1) beside 2 at '(list _)")
                (ok (list (list int64)) (((1)) ((2)))))
      (depth-ok (((1)) (()) ()) #f same)
      (str-int ((1) ("a")) #f "series: cannot infer a dtype from 1 beside \"a\" at '(list _)")
      (bool-int ((#t) (1)) #f
                (ours-refused "series: cannot infer a dtype from #t beside 1 at '(list _)")
                (ok (list boolean) ((#t) (#t))))
      (keys (,(h "a" 1) ,(h "b" 2)) #f
            (ours (struct ("a" int64) ("b" int64)) (,(h "a" 1 "b" N) ,(h "a" N "b" 2)))
            (ok (struct ("a" int64)) ((("a" 1)) (("a" null)))))
      (keys-order (,(h "b" 1 "a" 2) ,(h "a" 3 "c" "x")) #f
                  (ours (struct ("a" int64) ("b" int64) ("c" string))
                        (,(h "a" 2 "b" 1 "c" N) ,(h "a" 3 "b" N "c" "x")))
                  (ok (struct ("b" int64) ("a" int64))
                      ((("b" 1) ("a" 2)) (("b" null) ("a" 3)))))
      (struct-null (,(h "a" 1) ,N) #f same)
      (struct-empty (,(h) ,(h)) #f same)
      (struct-empty-first (,(h) ,(h "a" 1)) #f
                          (ours (struct ("a" int64)) (,(h "a" N) ,(h "a" 1)))
                          (ok (struct) (() ())))
      (int-key (,(h 1 2)) #f "series: expected a string or symbol as a hash key, given 1")
      (field-mix (,(h "a" 1) ,(h "a" "x")) #f
                 "series: cannot infer a dtype from 1 beside \"x\" at '(struct (\"a\" _))")
      (field-num (,(h "a" 1) ,(h "a" 2.5)) #f
                 (ours (struct ("a" float64)) (,(h "a" 1.0) ,(h "a" 2.5)))
                 (raise "TypeError"))
      (field-list (,(h "a" '(1 2)) ,(h "a" N) ,(h "a" '())) #f same)
      (deep-union ((,(h "a" 1)) (,(h "b" "x"))) #f
                  (ours (list (struct ("a" int64) ("b" string)))
                        ((,(h "a" 1 "b" N)) (,(h "a" N "b" "x"))))
                  (ok (list (struct ("a" int64))) (((("a" 1))) ((("a" null))))))
      (null-field (,(h "a" N)) #f same)
      (nulls ((,N ,N)) #f same)
      (u64 ((,(expt 2 63)) (1)) #f same)
      (u64-neg ((,(expt 2 63)) (-1)) #f
               "series: expected int64/c beside a negative integer, given 9223372036854775808 at '(list _)")
      (i128 ((,(expt 2 64))) #f
            (ours-refused ,(string-append "series: expected (integer-in -9223372036854775808"
                                          " 18446744073709551615), given 18446744073709551616"
                                          " at '(list _)"))
            (ok (list int128) ((18446744073709551616))))
      (tuples (#(1 2) #(3)) #f same)
      (cells (,(series '(1 2)) ,(series '(3))) #f same)
      (cells-null (,(series '(1 2)) ,N) #f same)
      (cell-then-list (,(series '(1 2)) (3)) #f (ours (list int64) ((1 2) (3)))
                      (raise "AttributeError"))
      (list-then-cell ((3) ,(series '(1 2))) #f same)
      (cell-i8 (,(series '() #:dtype 'i8)) #f same)
      (cell-null (,(series '())) #f same)
      (cells-differ (,(series '(1) #:dtype 'i8) ,(series '(2) #:dtype 'i16)) #f
                    ,(string-append "series: cannot infer a dtype from a series of dtype 'int8"
                                    " beside a series of dtype 'int16"))
      (arr ((1 2) (3 4)) (array i64 2) same)
      (arr-width ((1 2) (3)) (array i64 2)
                 "series: expected 2 elements for '(array int64 2), given '(3)")
      (arr-nulls ((1 ,N) ,N) (array i64 2) same)
      (arr-0 (() ()) (array i64 0) same)
      (arr-tuple (#(1 2)) (array i64 2) same)
      (cell-f64 (,(series '(1 2))) (list f64) same)
      (cell-arr (,(series '(1 2))) (array i64 2) same)
      (i8-over ((300)) (list i8) "series: expected int8/c, given 300 at '(list _)")
      (int-to-f64 ((1 2)) (list f64) same)
      (int-to-str ((1 2)) (list str) "series: expected string?, given 1 at '(list _)")
      (flat-rows (1 2) (list i64)
                 "series: expected a list, vector or series for '(list int64), given 1")
      (extra-key (,(h "a" 1 "b" 2)) (struct [a i64])
                 (ours-refused "series: no field \"b\" in '(struct (\"a\" int64))")
                 (ok (struct ("a" int64)) ((("a" 1)))))
      (missing-key (,(h "b" 2)) (struct [a i64] [b i64]) same)
      (positional ((1)) (struct [a i64])
                  (ours-refused "series: expected a hash for '(struct (\"a\" int64)), given '(1)")
                  (ok (struct ("a" int64)) ((("a" 1)))))
      (field-type (,(h "a" "x")) (struct [a i64])
                  "series: expected int64/c, given \"x\" at '(struct (\"a\" _))")
      (list-struct ((,(h "a" 1)) ,N ()) (list (struct [a i64])) same)
      (cat (("a")) (list categorical) same)
      (enum (("a")) (list (enum a b)) same)
      (enum-miss (("c")) (list (enum a b)) "series: 1 of 1 value is not in '(enum a b): c")
      (null-struct (,N) (struct [a i64]) same)
      (null-lists (,N ,N) (list i64) same)
      (none () (list i64) same)
      (struct-0 (,(h)) (struct) same)))

  (test-case "the inference table covers the Python record"
    (check-equal? (sort (map (lambda (row) (symbol->string (car row))) table) string<?)
                  (sort (map symbol->string (hash-keys record)) string<?)))

  (for ([row (in-list table)])
    (match-define (list* name input spelling expectation python) row)
    (define label (symbol->string name))
    (test-case (format "the ~a row builds or refuses as Python does or as recorded" name)
      (match-define (list recorded-spelling recorded) (hash-ref record name))
      (check-equal? recorded-spelling spelling label)
      (define ours (outcome (build input spelling)))
      (match expectation
        ['same
         (match recorded
           [`(ok . ,_) (check-equal? ours (recorded-built recorded) label)]
           [`(raise ,_) (fail (format "~a: Python refuses a row tagged same" name))])]
        [(? string? message)
         (check-equal? (car recorded) 'raise label)
         (check-equal? (take-refusal ours) message label)]
        [`(ours ,d ,vals)
         (check-equal? (list recorded) python label)
         (check-equal? ours (list 'built d vals) label)]
        [`(ours-refused ,message)
         (check-equal? (list recorded) python label)
         (check-equal? (take-refusal ours) message label)])))

  (test-case "inference refusals are one-line contract errors, not blame"
    (for ([row (in-list table)]
          #:when (string? (list-ref row 3))
          #:unless (eq? (car row) 'enum-miss))
      (match-define (list* name input spelling _) row)
      (define label (symbol->string name))
      (match-define (list* kind _ flags) (outcome (build input spelling)))
      (check-equal? (cons kind flags) '(refused #t #f) label)))

  (test-case "inference over generated values matches the witness dtype"
    (for ([c (in-list (generated-cases 300 #:leaves inferable-leaves #:kinds '(list struct)
                                       #:drop-keys? #t))])
      (match-define (list _ d v) c)
      (define witness (witness-dtype d v))
      (define s (series v))
      (check-equal? (dtype s) witness (format "~s" d))
      (check-equal? (series->list s) (for/list ([x (in-list v)]) (complete-keys witness x))
                    (format "~s" d)))))
