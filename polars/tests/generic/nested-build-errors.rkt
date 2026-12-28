#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in racket/contract exn:fail:contract:blame?)
           (only-in gregor date)
           (only-in polars
                    cast dataframe dtype polars-null read-parquet ref series series->list series-name)
           (only-in polars/private/foreign series-drop series-drop-count)
           (only-in polars/tests/generic/nested-fixtures nested-data-dir)
           (only-in polars/tests/test-helpers drops-during settle!))

  (define N polars-null)

  (define (refusal thunk)
    (with-handlers ([exn:fail? (lambda (e)
                                 (list (exn-message e) (exn:fail:contract? e)
                                       (exn:fail:contract:blame? e)))])
      (thunk)
      'built))

  ;; How many series `thunk` drops, and how many it leaves to the collector.
  (define (drops thunk)
    (settle!)
    (define before (series-drop-count))
    (thunk)
    (define after (series-drop-count))
    (settle!)
    (list (- after before) (- (series-drop-count) after)))

  (define ints (series '(1)))
  (define bytes8 (series '(1) #:dtype 'i8))
  (define words16 (series '(2) #:dtype 'i16))
  (define binary (cast (series '("a")) 'binary))
  (define int128 (ref (read-parquet (build-path nested-data-dir "int128.parquet")) "x"))
  (define decimals
    (ref (read-parquet (build-path nested-data-dir "nested-values.parquet")) "c52"))

  (define refusals
    `(("series: cannot infer a dtype from '(1) beside 2" ,(lambda () (series '((1) 2))))
      ("series: cannot infer a dtype from '(1) beside 2 at '(list _)"
       ,(lambda () (series '(((1)) (2)))))
      ("series: cannot infer a dtype from 1 beside \"x\" at '(list _)"
       ,(lambda () (series '((1 "x")))))
      ("series: cannot infer a dtype from 'a beside \"b\"" ,(lambda () (series '(a "b"))))
      ("series: cannot infer a dtype from a series of dtype 'int8 beside a series of dtype 'int16"
       ,(lambda () (series (list bytes8 words16))))
      ("series: cannot infer a dtype from #\\a at '(list _)" ,(lambda () (series '((#\a)))))
      ("series: cannot infer a dtype from #\"ab\"" ,(lambda () (series '(#"ab"))))
      ("series: expected int64/c beside a negative integer, given 9223372036854775808 at '(list _)"
       ,(lambda () (series (list (list (expt 2 63) -1)))))
      ("series: expected a string or symbol as a hash key, given 1"
       ,(lambda () (series (list (hash 1 2)))))
      ("series: expected a string or symbol as a hash key, given 1 at '(list _)"
       ,(lambda () (series (list (list (hash 1 2))) #:dtype '(list (struct)))))
      ("series: a hash names field \"a\" twice"
       ,(lambda () (series (list (hash 'a 1 "a" 2)))))
      ("series: a hash names field \"a\" twice"
       ,(lambda () (series (list (hasheq (string-copy "a") 1 (string-copy "a") 2))
                           #:dtype '(struct [a i64]))))
      ("series: expected 2 elements for '(array int64 2), given '(1 2 3)"
       ,(lambda () (series '((1 2 3)) #:dtype '(array i64 2))))
      ("series: expected 2 elements for '(array int64 2), given a series of dtype 'int64"
       ,(lambda () (series (list ints) #:dtype '(array i64 2))))
      ("series: expected int8/c, given 300 at '(list _)"
       ,(lambda () (series '((300)) #:dtype '(list i8))))
      ("series: expected int64/c, given a series of dtype 'int64 at '(list _)"
       ,(lambda () (series (list (list ints)) #:dtype '(list i64))))
      ("series: expected real?, given \"x\" at '(array _ 1)"
       ,(lambda () (series '(#("x")) #:dtype '(array f64 1))))
      ("series: expected polars-null?, given 1 at '(list _)"
       ,(lambda () (series '((1)) #:dtype '(list null))))
      ("series: expected (or/c string? symbol?), given 1 at '(struct (\"c\" (list _)))"
       ,(lambda () (series (list (hash "c" '(1))) #:dtype '(struct [c (list categorical)]))))
      ("series: no field \"z\" in '(struct (\"a\" int64))"
       ,(lambda () (series (list (hash "a" 1 "z" 2)) #:dtype '(struct [a i64]))))
      ("series: no field \"b\" in '(struct (\"a\" int64)) at '(list _)"
       ,(lambda () (series (list (list (hash 'b 1))) #:dtype '(list (struct [a i64])))))
      ("series: expected a hash for '(struct (\"a\" int64)), given '(1)"
       ,(lambda () (series '((1)) #:dtype '(struct [a i64]))))
      ("series: expected a hash for '(struct (\"a\" int64)), given a series of dtype 'int64"
       ,(lambda () (series (list ints) #:dtype '(struct [a i64]))))
      ("series: expected a list, vector or series for '(list int64), given 1"
       ,(lambda () (series '(1 2) #:dtype '(list i64))))
      ("series: unsupported dtype '(list binary)"
       ,(lambda () (series '(()) #:dtype '(list binary))))
      ("series: unsupported dtype 'binary" ,(lambda () (series (list binary))))
      ("series: unsupported dtype 'binary at '(list _)"
       ,(lambda () (series (list (list binary)) #:dtype '(list (list str)))))
      ("series: unsupported dtype 'unknown" ,(lambda () (series (list int128))))
      ("series: unsupported dtype 'unknown at '(list _)"
       ,(lambda () (series (list (list int128)) #:dtype '(list (list i64)))))
      ("series: unsupported dtype '(list (decimal 10 2))" ,(lambda () (series (list decimals))))
      ("series: expected int64/c, given \"x\" at '(struct (\"a\" _))"
       ,(lambda () (series (list (hash "a" "x" "b" 1)) #:dtype '(struct [a i64]))))
      ("series: a hash names field \"a\" twice"
       ,(lambda () (series (list (hash 'b 1 "b" 2 'a 3 "a" 4)))))))

  (test-case "each refusal is its one-line contract error, never blame"
    (for ([row (in-list refusals)])
      (match-define (list message thunk) row)
      (check-equal? (refusal thunk) (list message #t #f) message)))

  (test-case "a refusal before the build allocates nothing"
    (check-equal? (drops (lambda () (for ([row (in-list refusals)]) (refusal (cadr row))))) '(0 0)))

  (test-case "a refusal mid-build leaves nothing to the collector"
    (for ([thunk (list (lambda () (series '(("c")) #:dtype '(list (enum a b))))
                       (lambda () (series (list (hash "a" 1 "b" (date 1500 5 23)))
                                          #:dtype '(struct [a i64] [b (datetime nanoseconds)]))))])
      (check-match (refusal thunk) (list _ _ #f))
      (check-match (drops (lambda () (refusal thunk))) (list _ 0))))

  (define (flat-cost leaf value)
    (define kept #f)
    (begin0 (drops-during series-drop-count (lambda () (set! kept (series (list value) #:dtype leaf))))
            (series-drop kept)))

  (define resource-cases
    `(((list i64) ((1 2) ,N ()) ,(lambda () (+ 1 (flat-cost 'i64 1))))
      ((array i64 2) ((1 2) ,N) ,(lambda () (+ 1 (flat-cost 'i64 1))))
      ((list categorical) (("a") ()) ,(lambda () (+ 1 (flat-cost 'categorical "a"))))
      ((struct [a i64] [b str]) (,(hash "a" 1 "b" "x") ,N)
                                ,(lambda () (+ 1 (flat-cost 'i64 1) 1 (flat-cost 'str "x"))))
      ((struct [a (list (enum a b))] [b date])
       (,(hash "a" '(a) "b" (date 2024 1 2)))
       ,(lambda () (+ 1 1 (flat-cost '(enum a b) "a") 1 (flat-cost 'date (date 2024 1 2)))))
      ((list (struct)) ((,(hash)) ()) ,(lambda () 1))))

  (test-case "a build releases every inner and field series and nothing else"
    (for ([row (in-list resource-cases)])
      (match-define (list d v cost) row)
      (define label (format "~s" d))
      (define kept #f)
      (check-equal? (drops (lambda () (set! kept (series v #:dtype d)))) (list (cost) 0) label)
      (check-equal? (drops (lambda () (series-drop kept))) '(1 0) label)))

  (test-case "a series cell, a hash and a vector passed in are left as they were"
    (define cell (series '(1 2) #:name "cell"))
    (define h (make-hash '(("a" . 1))))
    (define v (vector 1 polars-null))
    (series (list cell N '(3)))
    (series (list h (hash "a" 2)))
    (series (list v '(4 5)) #:dtype '(array i64 2))
    (dataframe [x (list cell)] [y (list h)] [z (list v)])
    (check-equal? (series-name cell) "cell")
    (check-equal? (dtype cell) 'int64)
    (check-equal? (series->list cell) '(1 2))
    (check-equal? h (make-hash '(("a" . 1))))
    (check-equal? v (vector 1 polars-null))
    (check-equal? (series->list (ref (dataframe [x (list cell)]) "x")) '((1 2)))))
