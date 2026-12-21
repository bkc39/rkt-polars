#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in racket/contract exn:fail:contract:blame?)
           (only-in racket/list make-list range)
           (only-in racket/set list->seteq)
           (only-in threading ~>)
           (only-in polars
                    agg alias all as-struct col collect column-names concat-list dataframe
                    dataframe->rows explain explode group-by height implode lazy len polars-null
                    polars-null? ref rename select series sort unnest)
           (only-in polars/tests/generic/nested-gen build-leaves generated-cases leaf-pool)
           (only-in polars/tests/generic/frame-table columns-of recorded-columns refusal-checker)
           (only-in polars/tests/generic/nested-verbs-table cases fixtures recorded run)
           (only-in (submod polars/tests/generic/test-fixtures test) call-each-in-child)
           (only-in polars/tests/test-helpers contains-all? contract-violation-of message-of
                    who-prefix))

  (define N polars-null)

  (define nullness '(#t #f))

  (define check-refused (refusal-checker run))

  (test-case "the table and Python's record name the same cases"
    (check-equal? (list->seteq (map car cases)) (list->seteq (hash-keys recorded))))

  (for ([row (in-list cases)])
    (match-define (list name (and form (list verb _ ...)) difference ...) row)
    (define python (recorded-columns recorded name))
    (test-case (format "~a gives Python's columns, or the difference the table names" name)
      (match difference
        ['() (check-equal? (columns-of (run form)) python)]
        [(list (? symbol? other))
         (check-equal? (columns-of (run form)) (recorded-columns recorded other))
         (check-not-equal? python (recorded-columns recorded other))]
        [(list (? string? carried))
         (check-false python)
         (check-refused form verb carried)])))

  (define (lazily form)
    (match form
      [(list (and verb (or 'explode 'unnest)) (and frame (not (list 'ref _ ...))) columns ...)
       #:when (not (ormap exact-integer? columns))
       `(collect (,verb (lazy ,frame) ,@columns))]
      [_ #f]))

  (for ([row (in-list cases)])
    (match-define (list name form difference ...) row)
    (define lazy-form (lazily form))
    (when lazy-form
      (test-case (format "~a on a lazyframe is the dataframe's result, or raises in collect" name)
        (match difference
          ['() (check-equal? (columns-of (run lazy-form)) (columns-of (run form)))]
          [(list carried)
           (check-refused lazy-form (if (eq? name 'explode-not-selector) 'explode 'collect)
                          carried)]))))

  ;; Python 1.42.1 gives wrong rows for these (#428).
  (for ([flags (in-list '((#:empty-as-null #f) (#:keep-nulls #f)))])
    (define form `(explode paired "a" "b" ,@flags))
    (test-case (format "~s refuses a null beside an empty list, lazily too" form)
      (check-refused form 'explode "element count")
      (check-refused (lazily form) 'collect "element count")))

  (for ([row (in-list `([widthless #t #t (1 2 3)]
                        [widthless #t #f (1 3)]
                        [widthless #f #t (2)]
                        [widthless #f #f ()]
                        [widthless-nulls #t #t (1 2 3)]
                        [widthless-nulls #t #f (2)]
                        [widthless-nulls #f #t (1 3)]
                        [widthless-nulls #f #f ()]))])
    (match-define (list frame empty-as-null keep-nulls g) row)
    (define form `(explode ,frame "v" #:empty-as-null ,empty-as-null #:keep-nulls ,keep-nulls))
    (define expected `(("g" int64 ,g) ("v" int64 ,(map (lambda (_) N) g))))
    (test-case (format "~s keeps each width-0 row's own row, lazily too" form)
      (check-equal? (columns-of (run form)) expected)
      (check-equal? (columns-of (run (lazily form))) expected)))

  (test-case "the keyword pairs agree across dataframe, lazyframe, expression and series"
    (for* ([empty-as-null (in-list nullness)]
           [keep-nulls (in-list nullness)])
      (define (exploded x . columns)
        (apply explode x columns #:empty-as-null empty-as-null #:keep-nulls keep-nulls))
      (define df (run '(select rows "v")))
      (define expected (columns-of (exploded df "v")))
      (for ([x (in-list (list (collect (exploded (lazy df) "v"))
                              (select df (exploded "v"))
                              (select df (exploded (col "v")))
                              (exploded (ref df "v"))))])
        (check-equal? (columns-of x) expected))))

  (define generated
    (for/list ([c (in-list (generated-cases 150 #:seed 411))])
      (match-define (list _ dtype cells) c)
      (series cells #:dtype dtype #:name "s")))

  (define leaf-series
    (for/list ([leaf (in-list build-leaves)])
      (series (append (vector->list (leaf-pool leaf)) (list N)) #:dtype leaf #:name "s")))

  (test-case "explode undoes implode, on an empty series too without #:empty-as-null"
    (for ([s (in-list (append leaf-series generated))])
      (define expected (columns-of s))
      (unless (zero? (len s))
        (check-equal? (columns-of (explode (implode s))) expected))
      (check-equal? (columns-of (explode (implode s) #:empty-as-null #f)) expected))
    (for ([leaf (in-list build-leaves)])
      (define empty (series '() #:dtype leaf #:name "s"))
      (check-equal? (columns-of (explode (implode empty) #:empty-as-null #f))
                    (columns-of empty))))

  (define (generated-columns seed rows)
    (for/list ([c (in-list (generated-cases 4 #:seed seed #:rows rows))]
               [name (in-list '("a" "b" "c" "d"))])
      (match-define (list _ dtype cells) c)
      (series cells #:dtype dtype #:name name)))

  (test-case "unnest undoes as-struct"
    (for* ([seed (in-range 20)]
           [rows (in-list '(0 1 5))])
      (define df (apply dataframe (generated-columns seed rows)))
      (check-equal? (columns-of (unnest (select df (alias (as-struct (all)) "s")) "s"))
                    (columns-of df))))

  (define (rows-by-key df)
    (for/fold ([groups (hash)]) ([row (in-list (dataframe->rows df))])
      (match-define (vector key cells ...) row)
      (hash-update groups key (lambda (rows) (cons cells rows)) '())))

  (define (dtypes-of df)
    (match-define (list (list _ dtypes _) ...) (columns-of df))
    dtypes)

  (test-case "explode undoes group-by and agg, up to the order of the groups"
    (for ([seed (in-range 20)])
      (define keys (series (for/list ([i (in-range 8)]) (modulo (* i i seed) 5)) #:name "g"))
      (define df (apply dataframe keys (generated-columns seed 8)))
      (define exploded
        (~> df
            (group-by "g")
            (agg (col "a") (col "b") (col "c") (col "d"))
            (explode "a" "b" "c" "d")))
      (check-equal? (dtypes-of exploded) (dtypes-of df))
      (check-equal? (rows-by-key exploded) (rows-by-key df))))

  (define (cell-length cell)
    (if (vector? cell) (vector-length cell) (length cell)))

  (test-case "the exploded height counts each row's elements, its empty rows and its nulls"
    (for* ([c (in-list (generated-cases 60 #:seed 412 #:kinds '(list array)))]
           [empty-as-null (in-list nullness)]
           [keep-nulls (in-list nullness)])
      (match-define (list _ dtype cells) c)
      (define expected
        (for/sum ([cell (in-list cells)])
          (cond
            [(polars-null? cell) (if keep-nulls 1 0)]
            [(zero? (cell-length cell)) (if empty-as-null 1 0)]
            [else (cell-length cell)])))
      (define df (dataframe [v cells #:dtype dtype]))
      (check-equal? (height (explode df "v" #:empty-as-null empty-as-null #:keep-nulls keep-nulls))
                    expected
                    (format "~s ~s" dtype cells))))

  (test-case "every way to name a selection gives the same frame"
    (for ([same (in-list
                 '(((explode (select pair "a" "k") "a")
                    (explode (select pair "a" "k") 0)
                    (explode (select pair "a" "k") '("a"))
                    (explode (select pair "a" "k") '(0 "a"))
                    (explode (select pair "a" "k") "^a$")
                    (explode (select pair "a" "k") (col "a"))
                    (explode (select pair "a" "k") (col #rx"^a$"))
                    (explode (select pair "a" "k") (exclude (all) "k"))
                    (explode (select pair "a" "k") (col '(list i64))))
                   ((unnest people "home")
                    (unnest people)
                    (unnest people 1)
                    (unnest people '("home"))
                    (unnest people "^h.*$")
                    (unnest people (col "home"))
                    (unnest people (col #rx"^h"))
                    (unnest people (exclude (all) "name" "age"))
                    (unnest people (col '(struct [city str] [zip i64]))))))])
      (match-define (cons first-form others) same)
      (define expected (columns-of (run first-form)))
      (for ([form (in-list others)])
        (check-equal? (columns-of (run form)) expected (format "~s" form)))))

  (test-case "a column index past the last one names the verb, the index and the width"
    (for* ([verb (in-list '(explode unnest select with-columns))]
           [columns (in-list '((4) ("g" 4) (("g" 4))))])
      (check-exn (regexp (string-append (who-prefix verb)
                                        "column index out of range\n  index: 4\n  width: 2$"))
                 (lambda () (run `(,verb rows ,@(map (lambda (c) `',c) columns))))
                 (format "~s ~s" verb columns))))

  (test-case "20,000 columns resolve without deep recursion"
    (define names
      (for/list ([i (in-range 20000)]) (format "s~a" i)))
    (define struct-column (run '(ref structs "u")))
    (define wide
      (apply dataframe (for/list ([name (in-list names)]) (rename struct-column name))))
    (check-equal? (column-names (unnest wide names #:separator "."))
                  (for/list ([name (in-list names)]) (string-append name ".c")))
    (define exploded
      (collect (explode (lazy (run 'uneven)) (make-list 20000 "a"))))
    (check-equal? (columns-of (select exploded "a")) '(("a" int64 (1 2)))))

  (test-case "a frame with no columns left keeps its height"
    (check-equal? (run '(height (unnest (select fieldless "s") "s"))) 2))

  (test-case "in agg, implode is the plain column"
    (for ([seed (in-range 10)])
      (define keyed
        (apply dataframe (series '(1 2 1 3 2 1) #:name "g") (generated-columns seed 6)))
      (define (aggregated e)
        (columns-of (sort (agg (group-by keyed "g") e) "g")))
      (check-equal? (aggregated (implode "a")) (aggregated (col "a")))))

  (test-case "implode carries #:maintain-order into its expression"
    (for ([row (in-list '([(implode "v") "col(\"v\").implode()"]
                          [(implode "v" #:maintain-order #t) "col(\"v\").implode()"]
                          [(implode "v" #:maintain-order #f)
                           "col(\"v\").implode(maintain_order=False)"]))])
      (match-define (list form printed) row)
      (check-equal? (format "~a" (run form)) printed)))

  (test-case "a concat-list cell is as long as its lists and scalars together"
    (for* ([lengths (in-list '((0 1 2 3) (3 0 0 2)))]
           [others (in-list '((2 2 0 1) (0 0 0 0)))])
      (define df
        (dataframe [a (map range lengths) #:dtype '(list i64)]
                   [b (map range others) #:dtype '(list i64)]
                   [c (list 7 N 8 N)]))
      (match-define (list (list "a" '(list int64) cells))
        (columns-of (select df (concat-list "a" "c" "b" 9 "a"))))
      (check-equal? (map length cells)
                    (for/list ([m (in-list lengths)] [n (in-list others)]) (+ m 1 n 1 m)))))

  (test-case "as-struct lists its fields in argument order"
    (for ([row (in-list '((("z" "x" "y") (("z" string) ("x" int64) ("y" int64)))
                          (("y" "z") (("y" int64) ("z" string)))
                          (("x") (("x" int64)))))])
      (match-define (list names fields) row)
      (match-define (list (list _ dtype _))
        (columns-of (select (run 'points) (apply as-struct names))))
      (check-equal? dtype (cons 'struct fields))))

  (test-case "no verb changes its frame, series or plan"
    (define names (map car fixtures))
    (define (snapshot)
      (for/list ([name (in-list names)]) (columns-of (run name))))
    (define before (snapshot))
    (for ([row (in-list cases)])
      (match-define (list _ form _ ...) row)
      (message-of (lambda () (run form))))
    (check-equal? (snapshot) before)
    (define plan (lazy (run 'people)))
    (define text (explain plan #:optimized #f))
    (define s (run '(ref rows "v")))
    (define cells (columns-of s))
    (explode plan "home")
    (unnest plan "home")
    (explode s)
    (implode s)
    (check-equal? (explain plan #:optimized #f) text)
    (check-equal? (columns-of s) cells))

  (test-case "a misuse is the caller's contract violation"
    (for ([row (in-list
                '([(explode rows) "a frame needs the columns to explode"]
                  [(explode (lazy rows)) "a frame needs the columns to explode"]
                  [(explode (ref rows "v") "a") "a series or an expression takes no columns"]
                  [(explode (col "a") "b") "a series or an expression takes no columns"]
                  [(explode "a" "b") "a series or an expression takes no columns"]
                  [(explode (lazy rows) 0) "lazyframe-column/c"]
                  [(explode rows 'v) "dataframe-column/c"]
                  [(explode rows -1) "dataframe-column/c"]
                  [(explode rows '(("v"))) "dataframe-column/c"]
                  [(explode 5) "dataframe?"]
                  [(explode rows "v" #:empty-as-null 'no) "boolean?"]
                  [(explode "v" #:keep-nulls 1) "boolean?"]
                  [(unnest (ref rows "v")) "dataframe?"]
                  [(unnest "v") "dataframe?"]
                  [(unnest (lazy structs) 0) "lazyframe-column/c"]
                  [(unnest structs #:separator 'x) "string?"]
                  [(implode 1) "col-expr/c"]
                  [(implode rows) "col-expr/c"]
                  [(implode "v" #:maintain-order 'no) "boolean?"]
                  [(implode (ref rows "g") #:maintain-order #t)
                   "a series takes no #:maintain-order"]
                  [(implode (ref rows "g") #:maintain-order #f)
                   "a series takes no #:maintain-order"]
                  [(as-struct) "at-least-one-expr-input"]
                  [(as-struct '()) "at-least-one-expr-input"]
                  [(as-struct 'x) "expr-input/c"]
                  [(as-struct "x" '(("y"))) "expr-input/c"]
                  [(as-struct "x" rows) "expr-input/c"]
                  [(concat-list) "at-least-one-expr-input"]
                  [(concat-list '()) "at-least-one-expr-input"]
                  [(concat-list "x" 'y) "expr-input/c"]))])
      (match-define (list (and form (list verb _ ...)) expected) row)
      (check-exn (lambda (e)
                   (and ((contract-violation-of verb) e)
                        (contains-all? (exn-message e) (list expected "blaming: top-level"))))
                 (lambda () (run form))
                 (format "~s" form))))

  (test-case "the verbs print nothing on native stderr"
    (define-values (status runs _completed _errors)
      (call-each-in-child
       '()
       '((series->list (ref (select (dataframe [a '((1 2) (3))] [x '(4 5)]) (concat-list "a" "x" 9))
                            "a"))
         (series->list (explode (series '((1 2) ()))))
         (height (explode (dataframe [a '((1 2) (3))]) "a")))))
    (check-equal? (list status runs)
                  '(0 ((((1 2 4 9) (3 5 9)) "") ((1 2 polars-null) "") (3 ""))))))
