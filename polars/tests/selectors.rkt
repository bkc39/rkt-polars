#lang racket/base

(module+ test
  (require rackunit
           (only-in gregor date datetime moment)
           (only-in gregor/period days)
           (only-in gregor/time time)
           (only-in threading ~>)
           (prefix-in cs: polars/selectors)
           (only-in polars
                    - * [and pl:and] [not pl:not] [or pl:or] alias cast col collect column-names
                    dataframe drop exclude expr->string group-by agg lazy multi-column-expr?
                    pivot select series shape sum unpivot with-columns xor)
           (only-in polars/private/expr-core expr-drop expr-drop-count)
           (only-in polars/tests/test-helpers message-of settle!))

  (define noon (datetime 2024 1 1 12))
  (define everything
    (dataframe [id '(1)]
               [w '(0.5)]
               [small '(1) #:dtype 'u8]
               [name '("a")]
               [ok '(#t)]
               [day (list (date 2024 1 1))]
               [at (list (time 1))]
               [naive (list noon) #:dtype '(datetime microseconds)]
               [paris (list noon) #:dtype '(datetime microseconds "Europe/Paris")]
               [utc_ms (list noon) #:dtype '(datetime milliseconds "UTC")]
               [took (list (days 1)) #:dtype '(duration microseconds)]
               [level '("x") #:dtype '(enum x)]
               [cat '("x") #:dtype 'categorical]
               [pair '((1 2)) #:dtype '(array i64 2)]
               [ints '((1))]
               [words '(("a"))]
               [point (list (hash "x" 1))]
               ["\u00e9t\u00e9 1" '(1)]
               ["42" '(1)]))
  (define names (column-names everything))
  (define summer "\u00e9t\u00e9 1")

  (define (picked selector [df everything])
    (column-names (select df selector)))

  (define-check (check-picked selector expected)
    (with-check-info (['selector selector])
      (check-pred cs:selector? selector)
      (check-equal? (picked selector) expected)
      (check-equal? (cs:expand-selector everything selector) expected)))

  (test-case "all and empty"
    (check-picked (cs:all) names)
    (check-picked (cs:empty) '()))

  (test-case "by-dtype and the single dtypes"
    (check-picked (cs:by-dtype 'i64 'string) (list "id" "name" summer "42"))
    (check-picked (cs:by-dtype '(list i64) 'u8) '("small" "ints"))
    (check-picked (cs:by-dtype) '())
    (check-picked (cs:binary) '())
    (check-picked (cs:boolean) '("ok"))
    (check-picked (cs:date) '("day"))
    (check-picked (cs:time) '("at"))
    (check-picked (cs:string) '("name"))
    (check-picked (cs:string #:include-categorical #t) '("name" "cat"))
    (check-equal? (expr->string (cs:string #:include-categorical #t))
                  (expr->string (pl:or (cs:string) (cs:categorical)))))

  (test-case "the dtype families"
    (check-picked (cs:integer) (list "id" "small" summer "42"))
    (check-picked (cs:signed-integer) (list "id" summer "42"))
    (check-picked (cs:unsigned-integer) '("small"))
    (check-picked (cs:float) '("w"))
    (check-picked (cs:numeric) (list "id" "w" "small" summer "42"))
    (check-picked (cs:decimal) '())
    (check-picked (cs:temporal) '("day" "at" "naive" "paris" "utc_ms" "took"))
    (check-picked (cs:categorical) '("cat"))
    (check-picked (cs:enum) '("level"))
    (check-picked (cs:struct) '("point"))
    (check-picked (cs:nested) '("pair" "ints" "words" "point")))

  (test-case "lists and arrays, by their elements"
    (check-picked (cs:list) '("ints" "words"))
    (check-picked (cs:list (cs:string)) '("words"))
    (check-picked (cs:list (pl:and (cs:numeric) (cs:integer))) '("ints"))
    (check-picked (cs:array) '("pair"))
    (check-picked (cs:array (cs:integer) #:width 2) '("pair"))
    (check-picked (cs:array (cs:float)) '())
    (check-picked (cs:array #:width 3) '())
    (check-picked (cs:list (cs:empty)) '())
    (check-picked (cs:array (cs:empty)) '())
    (check-exn #rx"^list: .*does not select by dtype" (lambda () (cs:list (cs:by-name "id"))))
    (check-exn #rx"^array: .*does not select by dtype"
               (lambda () (cs:array (cs:starts-with "i")))))

  (test-case "datetimes by unit and zone"
    (check-picked (cs:datetime) '("naive" "paris" "utc_ms"))
    (check-picked (cs:datetime #:time-unit 'milliseconds) '("utc_ms"))
    (check-picked (cs:datetime #:time-unit '(milliseconds microseconds) #:time-zone "*")
                  '("paris" "utc_ms"))
    (check-picked (cs:datetime #:time-zone #f) '("naive"))
    (check-picked (cs:datetime #:time-zone "Europe/Paris") '("paris"))
    (check-picked (cs:datetime #:time-zone '("Europe/Paris" #f)) '("naive" "paris"))
    (check-picked (cs:duration) '("took"))
    (check-picked (cs:duration #:time-unit 'nanoseconds) '())
    (check-exn #rx"^datetime: contract violation" (lambda () (cs:datetime #:time-unit 'hours)))
    (check-exn #rx"^datetime: .*[Zz]one" (lambda () (cs:datetime #:time-zone "Mars/Base"))))

  (test-case "names, in the order given"
    (check-picked (cs:by-name "w" "id") '("w" "id"))
    (check-picked (cs:by-name '("w" "id")) '("w" "id"))
    (check-picked (cs:by-name "w" "zz" #:require-all #f) '("w"))
    (check-picked (cs:by-name "^.*$" #:require-all #f) '())
    (check-exn #rx"^select: .*\"zz\" not found"
               (lambda () (select everything (cs:by-name "w" "zz")))))

  (test-case "positions"
    (check-picked (cs:by-index -1 0) '("42" "id"))
    (check-picked (cs:by-index '(1 2)) '("w" "small"))
    (check-picked (cs:by-index 0 99 #:require-all #f) '("id"))
    (check-picked (cs:first) '("id"))
    (check-picked (cs:last) '("42"))
    (check-exn #rx"^select: .*99" (lambda () (select everything (cs:by-index 99))))
    (define bare (dataframe '()))
    (check-exn #rx"^select: " (lambda () (select bare (cs:first))))
    (check-equal? (picked (cs:first #:strict #f) bare) '())
    (check-equal? (picked (cs:last #:strict #f) bare) '()))

  (test-case "name patterns"
    (check-picked (cs:contains "a" "i")
                  '("id" "small" "name" "day" "at" "naive" "paris" "cat" "pair" "ints" "point"))
    (check-picked (cs:contains ".") '())
    (check-picked (cs:starts-with "w" "n") '("w" "name" "naive" "words"))
    (check-picked (cs:ends-with "s" "t")
                  '("at" "paris" "utc_ms" "cat" "ints" "words" "point"))
    (check-picked (cs:matches "^n|y$") '("name" "day" "naive"))
    (check-picked (cs:matches #rx"^n|y$") '("name" "day" "naive"))
    (check-exn #rx"^matches: contract violation;\n Polars' regex engine has no lookahead"
               (lambda () (cs:matches #px"(?=a)"))))

  (test-case "letters and digits"
    (define alphabetic (remove* (list "utc_ms" summer "42") names))
    (check-picked (cs:alpha) alphabetic)
    (check-picked (cs:alpha #:ascii-only #t) alphabetic)
    (check-picked (cs:alphanumeric) (append alphabetic '("42")))
    (check-picked (cs:alphanumeric #:ignore-spaces #t) (append alphabetic (list summer "42")))
    (check-picked (cs:alphanumeric #:ascii-only #t #:ignore-spaces #t)
                  (append alphabetic '("42")))
    (check-picked (cs:digit) '("42"))
    (check-picked (cs:digit #:ascii-only #t) '("42"))
    (define scripts (dataframe ["\u00e9t\u00e9" '(1)] ["\u0663" '(1)] ["a b" '(1)]))
    (check-equal? (picked (cs:alpha) scripts) '("\u00e9t\u00e9"))
    (check-equal? (picked (cs:alpha #:ascii-only #t) scripts) '())
    (check-equal? (picked (cs:alpha #:ignore-spaces #t) scripts) '("\u00e9t\u00e9" "a b"))
    (check-equal? (picked (cs:digit) scripts) '("\u0663"))
    (check-equal? (picked (cs:digit #:ascii-only #t) scripts) '()))

  (test-case "exclude mixes names, dtypes, regexps and selectors"
    (check-picked (cs:exclude "id" (cs:temporal) 'string "^.*s$")
                  (list "w" "small" "ok" "level" "cat" "pair" "point" summer "42"))
    (check-picked (cs:exclude #rx".") '())
    (check-picked (cs:exclude "zz") names)
    (check-picked (exclude (cs:numeric) "id") (list "w" "small" summer "42"))
    (check-picked (exclude (cs:numeric) 'f64 'u8) (list "id" summer "42")))

  (test-case "the selectors a constructor combines are released before it returns"
    (define rest (list "id" (cs:float) (cs:string)))
    (define (dropped make)
      (settle!)
      (define before (expr-drop-count))
      (define made (make))
      (define during (- (expr-drop-count) before))
      (expr-drop made)
      during)
    (check-equal? (dropped (lambda () (apply cs:exclude rest))) 3)
    (check-equal? (dropped (lambda () (cs:string #:include-categorical #t))) 2)
    (check-equal? (dropped cs:string) 0))

  (test-case "the operators are set operations between two selectors"
    (check-picked (pl:or (cs:integer) (cs:string)) (list "id" "small" "name" summer "42"))
    (check-picked (pl:or (cs:by-name "w") (cs:date) (cs:by-name "id")) '("id" "w" "day"))
    (check-picked (pl:and (cs:numeric) (cs:contains "a")) '("small"))
    (check-picked (- (cs:numeric) (cs:by-name "id")) (list "w" "small" summer "42"))
    (check-picked (- (cs:numeric) (cs:integer) (cs:float)) '())
    (check-picked (xor (cs:numeric) (cs:first)) (list "w" "small" summer "42"))
    (check-picked (pl:not (cs:numeric)) (remove* (list "id" "w" "small" summer "42") names))
    (check-picked (pl:not (pl:not (cs:float))) '("w")))

  (test-case "beside anything else a selector is an expression over its columns"
    (define df (dataframe [a '(1.0 2.0)] [b '(#t #f)] [c '(3.0 4.0)]))
    (define (computed e) (check-false (cs:selector? e)) (select df e))
    (define (values-of df) (format "~a" df))
    (check-equal? (values-of (computed (- (cs:float) 1)))
                  (values-of (dataframe [a '(0.0 1.0)] [c '(2.0 3.0)])))
    (check-equal? (values-of (computed (- (cs:float))))
                  (values-of (dataframe [a '(-1.0 -2.0)] [c '(-3.0 -4.0)])))
    (check-equal? (values-of (computed (- (col 'f64) (col 'f64))))
                  (values-of (dataframe [a '(0.0 0.0)] [c '(0.0 0.0)])))
    (check-equal? (values-of (computed (pl:not (col 'bool))))
                  (values-of (dataframe [b '(#f #t)])))
    (check-equal? (values-of (computed (pl:and (cs:boolean) #t)))
                  (values-of (dataframe [b '(#t #f)])))
    (for ([e (list (alias (cs:first) "x") (sum (cs:float)) (cast (cs:float) 'i64)
                   (col "a") (col 'f64) "a" 5)])
      (check-false (cs:selector? e)))
    (check-true (multi-column-expr? (cs:float))))

  (test-case "a selector serves wherever columns are named"
    (define df
      (dataframe [store '("a" "a" "b")] [quarter '("q1" "q2" "q1")] [n '(10 20 30)] [m '(1 2 3)]))
    (check-equal? (column-names (drop df (cs:numeric))) '("store" "quarter"))
    (check-equal? (column-names (drop df (list "store" (cs:by-name "m" "n")))) '("quarter"))
    (check-equal? (column-names (drop df (cs:empty))) '("store" "quarter" "n" "m"))
    (check-exn #rx"^drop: .*\"zz\" not found" (lambda () (drop df (cs:by-name "zz"))))
    (check-equal? (column-names (~> df (group-by (cs:starts-with "s")) (agg (sum (cs:numeric)))))
                  '("store" "n" "m"))
    (check-equal? (column-names (~> df lazy (with-columns (* (cs:integer) 2))
                                    (select (cs:integer)) collect))
                  '("n" "m"))
    (define long (unpivot df #:on (cs:numeric) #:index (cs:string)))
    (check-equal? (column-names long) '("store" "quarter" "variable" "value"))
    (check-equal? (shape long) '(6 4))
    (define flat (unpivot df #:on (cs:float) #:index "store"))
    (check-equal? (column-names flat) '("store" "variable" "value"))
    (check-equal? (shape flat) '(0 3))
    (check-equal? (shape (unpivot df #:on (list (cs:float) (cs:empty)) #:index '())) '(0 2))
    (check-equal? (shape (unpivot df #:on '() #:index '("store" "quarter"))) '(6 4))
    (for ([columns (list '("n" "n") (list "n" "n" (cs:empty)) (list (cs:numeric) "n" "n"))])
      (check-exn #rx"^drop: \"n\" named more than once"
                 (lambda () (drop df columns))))
    (check-equal? (column-names (drop df (list "n" (cs:numeric) (cs:integer) "m")))
                  '("store" "quarter"))
    (define wide
      (pivot df #:on (cs:by-name "quarter") #:index (cs:first) #:values (cs:by-name "n")))
    (check-equal? (column-names wide) '("store" "q1" "q2"))
    (check-exn #rx"^unpivot: .*\"zz\" not found"
               (lambda () (unpivot df #:on (cs:by-name "zz") #:index '("store")))))

  (test-case "the manual's trips"
    (define trips
      (dataframe [id '(1 2)]
                 [rider '("Ada" "Bo")]
                 [km '(3.5 41.0)]
                 [start (list (datetime 2024 1 1 8) (datetime 2024 1 1 9))]
                 [stops '((1) (2 3))]
                 [tags '(("new") ())]))
    (define-check (check-trips selector expected)
      (check-equal? (cs:expand-selector trips selector) expected))
    (check-trips (pl:or (cs:string) (cs:contains "m")) '("rider" "km"))
    (check-trips (- (cs:numeric) (cs:by-name "id")) '("km"))
    (check-equal? (format "~a" (select trips (* (cs:float) 2)))
                  (format "~a" (dataframe [km '(7.0 82.0)])))
    (check-trips (pl:not (cs:numeric)) '("rider" "start" "stops" "tags"))
    (check-false (cs:selector? (* (cs:numeric) 2)))
    (check-trips (cs:by-index -1 0) '("tags" "id"))
    (check-trips (- (cs:all) (cs:first)) '("rider" "km" "start" "stops" "tags"))
    (check-trips (cs:by-index '(0 99) #:require-all #f) '("id"))
    (check-exn #rx"^expand-selector: .*99" (lambda () (cs:expand-selector trips (cs:by-index 99))))
    (check-trips (cs:by-name "km" "id") '("km" "id"))
    (check-trips (cs:by-name "km" "fare" #:require-all #f) '("km"))
    (check-trips (cs:starts-with "s" "t") '("start" "stops" "tags"))
    (check-trips (cs:matches "^.{2}$") '("id" "km"))
    (check-exn #rx"^expand-selector: .*\"fare\" not found"
               (lambda () (cs:expand-selector trips (cs:by-name "fare"))))
    (check-trips (cs:by-dtype 'string '(list i64)) '("rider" "stops"))
    (check-trips (cs:temporal) '("start"))
    (check-trips (pl:or (cs:string) (cs:nested)) '("rider" "stops" "tags"))
    (check-exn #rx"^by-dtype: contract violation" (lambda () (cs:by-dtype 'text)))
    (check-trips (cs:datetime #:time-unit '(microseconds nanoseconds)) '("start"))
    (check-trips (cs:datetime #:time-zone "*") '())
    (check-trips (cs:duration) '())
    (check-trips (cs:list) '("stops" "tags"))
    (check-trips (cs:list (cs:numeric)) '("stops"))
    (check-trips (cs:array #:width 2) '())
    (check-trips (cs:exclude "id" 'f64 (cs:nested)) '("rider" "start"))
    (check-trips (exclude (cs:numeric) "id") '("km"))
    (check-picked (exclude (cs:first) "zz") '("id"))
    (check-picked (exclude (cs:last) "42") '())
    (define sheet (dataframe ["ann\u00e9e" '(1)] ["2024" '(2)] ["q 1" '(3)]))
    (check-equal? (cs:expand-selector sheet (cs:alpha)) '("ann\u00e9e"))
    (check-equal? (cs:expand-selector sheet (cs:alpha #:ascii-only #t)) '())
    (check-equal? (cs:expand-selector sheet (cs:alphanumeric #:ignore-spaces #t))
                  '("ann\u00e9e" "2024" "q 1"))
    (check-equal? (cs:expand-selector sheet (cs:digit)) '("2024"))
    (check-exn #rx"^digit: contract violation" (lambda () (cs:digit #:ascii-only 1))))

  (test-case "a selector prints as its plan"
    (check-equal? (expr->string (cs:float)) "cs.float()")
    (check-equal? (format "~a" (- (cs:numeric) (cs:first)))
                  "[cs.numeric() - cs.first(require=true)]"))

  (test-case "arguments are checked at the caller"
    (for ([bad (list (lambda () (cs:by-dtype "i64"))
                     (lambda () (cs:by-name 'a))
                     (lambda () (cs:by-index "a"))
                     (lambda () (cs:contains 'a))
                     (lambda () (cs:list "a"))
                     (lambda () (cs:array #:width -1))
                     (lambda () (cs:array #:width (expt 2 63)))
                     (lambda () (cs:exclude 5))
                     (lambda () (cs:expand-selector everything (col "id")))
                     (lambda () (cs:expand-selector (lazy everything) (cs:all))))]
          [who '("by-dtype" "by-name" "by-index" "contains" "list" "array" "array" "exclude"
                 "expand-selector" "expand-selector")])
      (check-regexp-match (string-append "^" who ": contract violation") (message-of bad)))
    (for ([none (list (lambda () (cs:contains)) (lambda () (cs:exclude)))])
      (check-exn #rx"expected: at least 1 non-keyword argument" none))))
