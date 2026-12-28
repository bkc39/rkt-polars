#lang racket/base

(module+ test
  (require rackunit
           racket/match
           syntax/parse/define
           (for-syntax racket/base)
           (only-in gregor date datetime)
           (only-in gregor/time time)
           (prefix-in rkt: (only-in racket/base max min))
           (only-in racket/contract exn:fail:contract:blame?)
           (only-in racket/contract/base contract-name has-contract? or/c)
           (only-in racket/future processor-count)
           (only-in racket/list remove-duplicates take)
           (only-in racket/string string-contains? string-join string-prefix?)
           (only-in polars/private/bulk series->list)
           (only-in polars/private/c-integer int64/c size/c uint32/c)
           (only-in polars/private/expr-core expr->string expr-drop-count lit lit-integer/c)
           (only-in polars/private/foreign
                    dataframe->string last-error-message polars-null series-add/who series-cast
                    series-drop-count
                    series-cast-datetime-tz/raw series-dt-convert-time-zone/raw
                    series-dt-replace-time-zone/raw series-name time-unit-symbol->code
                    time-zone-name/c)
           (only-in (submod polars/private/foreign internal)
                    series-n-unique/who series-std/who series-var/who typed-reductions)
           (only-in polars/private/expr
                    col dataframe-filter-expr dataframe-group-by-agg dataframe-select-exprs
                    dataframe-sort-exprs dataframe-with-columns expr-cast expr-clip
                    expr-dtype-col expr-fill-nan expr-fill-null expr-filter expr-gather
                    expr-is-between expr-pow expr-shift expr-when Expr-ptr? null-behavior/c)
           (only-in polars/private/expr-dt expr-dt-truncate)
           (only-in polars/private/expr-str
                    expr-str-contains expr-str-count-matches expr-str-ends-with expr-str-extract
                    expr-str-find expr-str-find-literal expr-str-head expr-str-replace
                    expr-str-replace-all expr-str-slice expr-str-starts-with expr-str-strip-chars
                    expr-str-strip-chars-end expr-str-strip-chars-start expr-str-strip-prefix
                    expr-str-strip-suffix expr-str-tail)
           (only-in (submod polars/private/expr internal) expr-cast-datetime-tz/raw)
           (only-in (submod polars/private/expr-core internal)
                    expr-dtype-col-datetime-tz/raw expr-lit-datetime-tz/raw)
           (only-in (submod polars/private/expr-dt internal)
                    expr-dt-convert-time-zone/raw expr-dt-replace-time-zone/raw)
           (only-in (submod polars/private/expr-str internal) expr-str->datetime-tz/raw)
           (only-in polars/private/generic/combine join vstack)
           (only-in polars/private/generic/clauses dataframe)
           (only-in polars/private/generic/core
                    column-names dataframe? dtype height lazyframe? len ref series series?
                    shape)
           (only-in polars/private/generic/cumulative diff shift)
           (only-in polars/private/generic/datetime
                    dt-convert-time-zone dt-replace-time-zone dt-strftime dt-timestamp
                    dt-truncate)
           (only-in polars/private/generic/logical p-not p-xor)
           (only-in polars/private/generic/math
                    clip [log p-log] p-abs p-exp p-floor p-sqrt pow round)
           (only-in polars/private/generic/nullable
                    backward-fill fill-nan fill-null forward-fill is-null)
           (only-in polars/private/generic/operators
                    < <= > [= p=] else-when otherwise p* p+ p- p/ p-when then)
           (only-in polars/private/generic/ordering gather sort)
           (only-in polars/private/generic/predicates is-between)
           (only-in polars/private/generic/reductions alias count first last max min sum)
           (only-in polars/private/generic/window over)
           (only-in polars/private/generic/reshape
                    agg cast collect drop explain filter group-by head lazy pivot rename select
                    slice tail unpivot with-column with-columns)
           (only-in polars/private/generic/strings
                    str->date str->datetime str->time str-contains str-count-matches
                    str-ends-with str-extract str-find str-find-literal str-head str-replace
                    str-replace-all str-starts-with str-strip-chars str-strip-prefix
                    str-strip-suffix str-tail)
           (only-in polars/tests/generic/test-fixtures nul-expected)
           (only-in (submod polars/tests/generic/test-fixtures test) call-in-child)
           (only-in polars/tests/test-helpers
                    drops-during make-moment not-utf-8-expected not-utf-8-names refusal
                    refusal-misses refused
                    who-prefix with-default-polars-format with-environment-variable))

  (define (raised thunk)
    (with-handlers ([exn:fail? (lambda (e) (list (if (exn:fail:contract? e) 'contract 'polars)
                                                  (exn-message e)))])
      (thunk)
      #f))

  (define (raised-message kind rx thunk)
    (match (raised thunk)
      [(list got message)
       (check-equal? got kind message)
       (check-regexp-match rx message)
       message]
      [#f (fail (format "expected ~a ~s, nothing raised" kind rx))]))
  (define (check-raises kind rx thunk)
    (void (raised-message kind rx thunk)))

  (define-syntax-parser calls
    [(_ (~and call:expr (head:id _ ...)) ...)
     #:with (who ...) (for/list ([head (in-list (syntax->list #'(head ...)))])
                        (string->symbol (regexp-replace #rx"^p-" (symbol->string (syntax-e head))
                                                        "")))
     (syntax/loc this-syntax (list (cons 'who (lambda () call)) ...))])

  (define frame (dataframe [v '(1 2 3)] [s '("a" "b" "c")]))

  (check-raises 'polars #rx"^filter: [^\n]*filter's length: 2 differs from that of the series: 3$"
                (lambda () (filter frame (series '(#t #f)))))
  (check-raises 'polars #rx"^filter: filter predicate must be of type `Boolean`, got `Int64`$"
                (lambda () (filter frame (series '(1 2 3)))))
  (check-equal? (height (filter frame (series (list #t polars-null #t)))) 2)
  (check-equal? (height (filter frame (series '(#t)))) 3)

  (for ([names (list "nope" '("v" "nope"))])
    (check-raises 'contract #rx"^drop: \"nope\" not found$" (lambda () (drop frame names))))
  (check-raises 'contract #rx"^drop: \"v\" named more than once$"
                (lambda () (drop frame '("v" "v"))))
  (check-equal? (column-names (drop frame "v")) '("s"))
  (check-equal? (drop '(1 2 3) 1) '(2 3))

  (check-equal?
   (refusal-misses
    (append
     (for*/list ([x (list frame (series '(1 2)) (lazy frame) (col "v"))]
                 [row (list (refusal 'head size/c -1 (head x -1))
                            (refusal 'tail size/c -1 (tail x -1))
                            (refusal 'slice size/c -1 (slice x 0 -1))
                            (refusal 'head size/c (expt 2 64) (head x (expt 2 64)))
                            (refusal 'tail size/c (expt 2 64) (tail x (expt 2 64)))
                            (refusal 'slice size/c (expt 2 64) (slice x 0 (expt 2 64)))
                            (refusal 'slice int64/c (expt 2 63) (slice x (expt 2 63) 1))
                            (refusal 'slice int64/c (sub1 (- (expt 2 63)))
                                     (slice x (sub1 (- (expt 2 63))) 1)))])
       row)
     (list (refusal 'shift int64/c (expt 2 63) (shift "v" #:n (expt 2 63)))
           (refusal 'diff int64/c (sub1 (- (expt 2 63))) (diff "v" #:n (sub1 (- (expt 2 63)))))
           (refusal 'diff null-behavior/c 'keep (diff "v" #:null-behavior 'keep))
           (refusal 'forward-fill (or/c #f uint32/c) (expt 2 32)
                    (forward-fill "v" #:limit (expt 2 32)))
           (refusal 'backward-fill (or/c #f uint32/c) -1 (backward-fill "v" #:limit -1))
           (refusal 'str-extract size/c (expt 2 64)
                    (str-extract "s" "(a)" #:group-index (expt 2 64)))
           (refusal 'round uint32/c -1 (round "v" #:decimals -1) #:unblamed)
           (refusal 'round uint32/c 1.5 (round "v" #:decimals 1.5) #:unblamed)
           (refusal 'round uint32/c (expt 2 32) (round (col "v") #:decimals (expt 2 32))
                    #:unblamed)
           (refusal 'round number? 'x (round 2.5 #:decimals 'x) #:unblamed)
           (refusal 'round (or/c Expr-ptr? string? number?) #\a (round #\a #:decimals -1)
                    #:unblamed)
           (refusal 'round (or/c Expr-ptr? string? number?) #\a (round #\a) #:unblamed))))
   '())
  (check-raises 'contract
                (regexp (string-append "^round: contract violation\n"
                                       "  expected: \\(or/c Expr-ptr\\? string\\? number\\?\\)\n"
                                       "  given: \n   shape: \\(1,\\)"))
                (lambda () (round (series '(1.0)))))
  (check-false (has-contract? round))
  (check-equal? (list (round 1234 #:decimals -2) (round 2.5) (round 2.345 #:decimals 1))
                (list 1200 2.0 2.3))
  (check-equal? (series->list (ref (select (dataframe [v '(1.25 2.5)])
                                           (round "v" #:decimals 1))
                                   "v"))
                '(1.2 2.5))

  (define edge-counts
    (list 0 2 3 4 (sub1 (expt 2 32)) (expt 2 32) (sub1 (expt 2 63)) (expt 2 63)
          (sub1 (expt 2 64))))
  (define edge-offsets
    (list (- (expt 2 63)) (- 1 (expt 2 63)) (- (expt 2 32)) (- 1 (expt 2 32)) -4 -3 -1 0 2 3
          (sub1 (expt 2 32)) (sub1 (expt 2 63))))
  (define (rows-of v)
    (match v
      [(? series?) (series->list v)]
      [(? dataframe?) (series->list (ref v "v"))]
      [(? lazyframe?) (rows-of (collect v))]
      [_ (rows-of (select frame v))]))
  (define (same-rows-everywhere label pick)
    (define expected (rows-of (pick frame)))
    (for ([x (list (ref frame "v") (lazy frame) (col "v"))])
      (check-equal? (rows-of (pick x)) expected (format "~a on ~a" label x))))
  (for ([n (in-list edge-counts)])
    (same-rows-everywhere (list 'head n) (lambda (x) (head x n)))
    (same-rows-everywhere (list 'tail n) (lambda (x) (tail x n))))
  (for* ([offset (in-list edge-offsets)] [n (in-list edge-counts)])
    (same-rows-everywhere (list 'slice offset n) (lambda (x) (slice x offset n))))
  (check-equal? (series->list (slice (series '(1 2 3)) -2 2)) '(2 3))

  (define grouped
    (dataframe [v '(5 1 7 3 4 6 2)] [g '("a" "b" "a" "a" "b" "a" "b")]))
  (define group-values '(("a" 5 7 3 6) ("b" 1 4 2)))
  (define (slice-list xs offset n)
    (define l (length xs))
    (define (clamp k) (rkt:max 0 (rkt:min k l)))
    (define from (if (negative? offset) (+ l offset) offset))
    (define start (clamp from))
    (define stop (clamp (+ from n)))
    (for/list ([x (in-list xs)] [i (in-naturals)] #:when (and (<= start i) (< i stop))) x))
  (define (same-rows-per-group label pick pick-list)
    (define result
      (sort (agg (group-by grouped "g")
                 (alias (min (pick (col "v"))) "lo")
                 (alias (max (pick (col "v"))) "hi")
                 (alias (count (pick (col "v"))) "n"))
            "g"))
    (define expected
      (for/list ([group (in-list group-values)])
        (match-define (cons g xs) group)
        (define picked (pick-list xs))
        (if (null? picked)
            (list g polars-null polars-null 0)
            (list g (apply rkt:min picked) (apply rkt:max picked) (length picked)))))
    (check-equal? (apply map list (for/list ([name (in-list '("g" "lo" "hi" "n"))])
                                    (series->list (ref result name))))
                  expected
                  (format "~a per group" label)))
  (for ([n (in-list edge-counts)])
    (same-rows-per-group (list 'head n) (lambda (x) (head x n)) (lambda (xs) (slice-list xs 0 n)))
    (same-rows-per-group (list 'tail n)
                         (lambda (x) (tail x n))
                         (lambda (xs) (slice-list xs (- (length xs) (rkt:min n (length xs))) n))))
  (for* ([offset (in-list edge-offsets)] [n (in-list edge-counts)])
    (same-rows-per-group (list 'slice offset n)
                         (lambda (x) (slice x offset n))
                         (lambda (xs) (slice-list xs offset n))))

  (check-raises 'contract
                #rx"^with-column: unable to add a column of length 2 to a DataFrame of height 3$"
                (lambda () (with-column frame (series '(1 2) #:name "w"))))
  (check-raises 'contract
                #rx"^with-column: unable to add a column of length 2 to a DataFrame of height 0$"
                (lambda () (with-column (head frame 0) (series '(1 2) #:name "w"))))
  (check-equal? (shape (with-column (dataframe '()) (series '(1 2) #:name "w"))) '(2 1))
  (check-equal? (series->list (ref (with-column frame (series '(9) #:name "w")) "w")) '(9 9 9))

  (check-raises 'contract #rx"^rename: \"nope\" not found$" (lambda () (rename frame "nope" "x")))
  (check-raises 'contract #rx"^rename: column 's' is duplicate$" (lambda () (rename frame "v" "s")))
  (check-raises 'contract #rx"^rename: contract violation;\n renaming a dataframe column needs"
                (lambda () (rename frame "v")))
  (check-equal? (column-names (rename frame "v" "v")) '("v" "s"))

  (check-raises 'contract #rx"^ref: \"nope\" not found$" (lambda () (ref frame "nope")))
  (check-raises 'contract #rx"^ref: column index out of range\n  index: 9\n  width: 2$"
                (lambda () (ref frame 9)))
  (check-raises 'contract #rx"^ref: \"nope\" not found$" (lambda () (ref frame '("v" "nope"))))
  (check-raises 'contract #rx"^ref: \"v\" named more than once$" (lambda () (ref frame '("v" 0))))
  (check-equal? (column-names (ref frame '("s" 0))) '("s" "v"))
  (check-equal? (shape (ref frame '())) '(3 0))
  (define patterned
    (dataframe [^a$ '(1)] [ab '(2)] ["*" '(3)]))
  (check-equal? (column-names (ref patterned '("^a$"))) '("^a$"))
  (check-equal? (column-names (ref patterned '("*" "ab"))) '("*" "ab"))
  (check-raises 'contract #rx"^ref: \"[\\^]a[.][*][$]\" not found$"
                (lambda () (ref patterned '("^a.*$"))))
  (check-raises 'polars #rx"^select: [^\n]*duplicate[^\n]*with `[(]alias expr \"new-name\"[)]` to"
                (lambda () (select frame "v" "v")))

  (check-raises 'contract
                (string-append "^dataframe: could not create a new DataFrame: height of column 'b' "
                               "[(]2[)] does not match height of column 'a' [(]3[)]$")
                (lambda () (dataframe [a '(1 2 3)] [b '(1 2)])))
  (check-raises 'contract
                (string-append "^dataframe: could not create a new DataFrame: column with name 'a' "
                               "has more than one occurrence$")
                (lambda () (dataframe (list (series '(1) #:name "a") (series '(2) #:name "a")))))

  (define (columns-of d) (for/list ([name (column-names d)]) (cons name (series->list (ref d name)))))
  (define top (dataframe [v '(1 2)]))
  (check-equal? (columns-of (with-column top (series '(10 20) #:name "w"))) '(("v" 1 2) ("w" 10 20)))
  (check-equal? (columns-of (with-column top (series '(0) #:name "v"))) '(("v" 0 0)))
  (check-raises 'contract
                #rx"^with-column: unable to add a column of length 3 to a DataFrame of height 2$"
                (lambda () (with-column top (series '(1 2 3) #:name "w"))))
  (define nums (dataframe [v '(1 2 3 4 5)]))
  (check-equal? (columns-of (slice nums -2 (expt 2 40))) '(("v" 4 5)))
  (check-raises 'contract #rx"^head: contract violation\n" (lambda () (head nums -1)))
  (define pair (dataframe [a '(1)] [b '(2)]))
  (check-equal? (column-names (drop pair "a")) '("b"))
  (check-raises 'contract #rx"^drop: \"nope\" not found$" (lambda () (drop pair '("a" "nope"))))
  (define sales
    (dataframe [store '("a" "a" "b")] [quarter '("q1" "q2" "q1")] ["sales" '(10 20 30)]))
  (define by-quarter
    (sort (pivot sales #:on '("quarter") #:index '("store") #:values '("sales") #:agg 'sum)
          "store"))
  (check-equal? (columns-of by-quarter) '(("store" "a" "b") ("q1" 10 30) ("q2" 20 0)))
  (check-raises 'polars #rx"^pivot: cannot pivot the dataframe: [^\n]*\"nope\" not found$"
                (lambda () (pivot sales #:on '("nope") #:index '("store") #:values '("sales"))))
  (check-equal? (columns-of (unpivot by-quarter #:on '("q1" "q2") #:index '("store")))
                '(("store" "a" "b" "a" "b") ("variable" "q1" "q1" "q2" "q2")
                  ("value" 10 30 20 0)))
  (check-raises 'polars #rx"^unpivot: cannot unpivot the dataframe: [^\n]*\"nope\" not found$"
                (lambda () (unpivot by-quarter #:on '("nope") #:index '("store"))))
  (for ([name (list string->bytes/utf-8 string->path)])
    (check-equal? (column-names (drop pair (name "a"))) '("b"))
    (check-equal? (column-names (drop pair (list (name "a")))) '("b"))
    (check-raises 'contract #rx"^drop: \"nope\" not found$" (lambda () (drop pair (name "nope"))))
    (check-raises 'contract #rx"^drop: \"a\" named more than once$"
                  (lambda () (drop pair (list "a" (name "a")))))
    (check-equal? (columns-of (sort (pivot sales #:on (list (name "quarter"))
                                           #:index (list (name "store"))
                                           #:values (list (name "sales"))
                                           #:agg 'sum)
                                    "store"))
                  (columns-of by-quarter))
    (check-equal? (columns-of (unpivot by-quarter #:on (list (name "q1") (name "q2"))
                                       #:index (list (name "store"))))
                  (columns-of (unpivot by-quarter #:on '("q1" "q2") #:index '("store")))))
  (define named (dataframe [a '(1)] [b '(2)]))
  (for ([name (list string->bytes/utf-8 string->path)])
    (check-equal? (series-name (rename (series '(1) #:name "a") (name "b"))) "b")
    (check-equal? (column-names (rename named (name "a") (name "z"))) '("z" "b"))
    (check-raises 'contract #rx"^rename: \"nope\" not found$"
                  (lambda () (rename named (name "nope") "z")))
    (check-raises 'contract #rx"^rename: column 'b' is duplicate$"
                  (lambda () (rename named "a" (name "b")))))
  (for* ([bad (in-list not-utf-8-names)]
         [entry (in-list
                (list (list 'drop bad (lambda () (drop pair bad)))
                      (list 'drop bad (lambda () (drop pair (list "a" bad))))
                      (list 'pivot bad (lambda () (pivot sales #:on (list bad) #:index '("store")
                                                         #:values '("sales"))))
                      (list 'unpivot bad
                            (lambda () (unpivot by-quarter #:on '("q1") #:index (list bad))))
                      (list 'rename bad (lambda () (rename named bad "z")))
                      (list 'rename bad (lambda () (rename (series '(1) #:name "a") bad)))))])
    (match-define (list who given thunk) entry)
    (check-raises 'contract (refused who given #:expected not-utf-8-expected) thunk))
  (check-raises 'contract #rx"^drop: contract violation\n" (lambda () (drop pair '(a))))
  (check-raises 'contract #rx"^pivot: contract violation\n"
                (lambda () (pivot sales #:on '(quarter) #:index '("store") #:values '("sales"))))
  (check-raises 'contract #rx"^unpivot: contract violation\n"
                (lambda () (unpivot by-quarter #:on '("q1") #:index '(store))))
  (check-equal? (series-name (rename (series '(1) #:name "a") "b")) "b")
  (check-equal? (column-names (rename named "a" "z")) '("z" "b"))
  (check-raises 'contract #rx"^rename: column 'b' is duplicate$" (lambda () (rename named "a" "b")))
  (check-raises 'contract #rx"^dataframe: [^\n]*column with name 'k' has more than one occurrence$"
                (lambda () (dataframe (list (series '(1) #:name "k") (series '(2) #:name "k")))))
  (define starred (dataframe ["*" '(1)] [b '(2)]))
  (check-equal? (column-names (ref starred '("*"))) '("*"))
  (check-raises 'contract #rx"^ref: \"b\" named more than once$" (lambda () (ref starred '("b" 1))))

  (check-raises 'contract #rx"^group-by: contract violation\n" (lambda () (group-by frame 5)))
  (check-raises 'contract #rx"^agg: contract violation\n" (lambda () (agg (group-by frame "s") "v")))
  (check-raises 'contract #rx"^pivot: contract violation\n"
                (lambda () (pivot frame #:on 's #:index '("v") #:values '("v"))))
  (check-raises 'contract #rx"^unpivot: contract violation\n"
                (lambda () (unpivot frame #:on 'v #:index '("s"))))
  (check-equal? (columns-of (unpivot frame #:on "v" #:index "s"))
                (columns-of (unpivot frame #:on '("v") #:index '("s"))))

  (define not-a-literal
    (string-append "contract violation\n  expected: "
                   (regexp-quote (format "(or/c boolean? ~s " (contract-name lit-integer/c)))))
  (for ([call (calls (fill-null (col "v") #\a)
                     (fill-nan (col "v") #\a)
                     (is-between (col "v") #\a 3)
                     (is-between (col "v") 1 #\a)
                     (pow (col "v") #\a)
                     (clip (col "v") #:lower #\a)
                     (clip (col "v") #:upper #\a)
                     (shift (col "v") #:fill-value #\a)
                     (dt-truncate (col "v") #\a)
                     (str-contains "s" #\a)
                     (str-starts-with "s" #\a)
                     (str-ends-with "s" #\a)
                     (str-strip-chars "s" #\a)
                     (str-strip-prefix "s" #\a)
                     (str-strip-suffix "s" #\a)
                     (str-replace "s" #\a "b")
                     (str-replace "s" "a" #\b)
                     (str-replace-all "s" #\a "b")
                     (str-extract "s" #\a)
                     (str-head "s" #\a)
                     (str-tail "s" #\a)
                     (str-find "s" #\a)
                     (str-find-literal "s" #\a)
                     (str-count-matches "s" #\a)
                     (then (p-when (> (col "v") 1)) #\a)
                     (otherwise (then (p-when (> (col "v") 1)) 1) #\a)
                     (else-when (then (p-when (> (col "v") 1)) 1) #\a)
                     (p-when #\a))])
    (match-define (cons who thunk) call)
    (check-raises 'contract (regexp (string-append (who-prefix who) not-a-literal)) thunk))
  (check-raises 'contract #rx"^is-between: contract violation\n  expected: [(]or/c [(]quote both[)]"
                (lambda () (is-between (col "v") 1 2 #:closed 'bogus)))
  (check-raises 'contract #rx"^alias: contract violation\n  expected: col-expr/c\n  given: #\\\\a\n"
                (lambda () (alias #\a "z")))
  (check-equal? (column-names (select frame (alias "v" "z"))) '("z"))
  (check-equal? (series->list (ref (select frame (str-strip-chars "s")) "s")) '("a" "b" "c"))

  (for ([call (calls (dataframe-select-exprs frame (list (col "nope")))
                     (dataframe-with-columns frame (list (col "nope")))
                     (dataframe-filter-expr frame (col "nope"))
                     (dataframe-group-by-agg frame (list "nope") (list (sum "v")))
                     (dataframe-sort-exprs frame (list "nope")))])
    (match-define (cons who thunk) call)
    (check-raises 'polars
                  (regexp (string-append (who-prefix who) "[^\n]*unable to find column \"nope\""))
                  thunk))

  (define nul-zone "UTC\u0000x")
  (define nul-zoned `(datetime microseconds ,nul-zone))
  (define wall (series (list (datetime 2020 1 2 3)) #:name "t"))
  (define optional-zone/c (or/c #f time-zone-name/c))
  (check-equal?
   (refusal-misses
    (list (refusal 'dt-convert-time-zone time-zone-name/c nul-zone
                   (dt-convert-time-zone wall nul-zone))
          (refusal 'dt-convert-time-zone time-zone-name/c nul-zone
                   (dt-convert-time-zone "t" nul-zone))
          (refusal 'dt-replace-time-zone optional-zone/c nul-zone
                   (dt-replace-time-zone wall nul-zone))
          (refusal 'dt-replace-time-zone optional-zone/c nul-zone
                   (dt-replace-time-zone "t" nul-zone))
          (refusal 'str->datetime optional-zone/c nul-zone
                   (str->datetime "t" #:time-zone nul-zone))
          (refusal 'cast time-zone-name/c nul-zone (cast wall nul-zoned))
          (refusal 'cast time-zone-name/c nul-zone (cast (col "t") nul-zoned))
          (refusal 'cast time-zone-name/c nul-zone (cast "t" nul-zoned))
          (refusal 'series time-zone-name/c nul-zone
                   (series (list (datetime 2020 1 2 3)) #:dtype nul-zoned))
          (refusal 'col time-zone-name/c nul-zone (col nul-zoned))
          (refusal 'series-cast time-zone-name/c nul-zone (series-cast wall nul-zoned))
          (refusal 'expr-cast time-zone-name/c nul-zone (expr-cast (col "t") nul-zoned))
          (refusal 'expr-dtype-col time-zone-name/c nul-zone (expr-dtype-col nul-zoned))))
   '())
  (for ([row (in-list (nul-expected 'zones))])
    (match-define (list _ _ outcome) row)
    (check-equal? outcome '(raises ComputeError) (format "~s" row)))

  (define micro (time-unit-symbol->code 'microseconds))
  (define clock (col "t"))
  (define (failed-zone-reason)
    (series-dt-convert-time-zone/raw wall "Mars/Base")
    (last-error-message))
  (for ([raw (list (lambda () (series-cast-datetime-tz/raw wall micro nul-zone))
                   (lambda () (series-dt-convert-time-zone/raw wall nul-zone))
                   (lambda () (series-dt-replace-time-zone/raw wall nul-zone "raise" "raise"))
                   (lambda () (series-dt-replace-time-zone/raw wall "UTC" "ra\u0000ise" "raise"))
                   (lambda () (series-dt-replace-time-zone/raw wall "UTC" "raise" "ra\u0000ise"))
                   (lambda () (expr-cast-datetime-tz/raw clock micro nul-zone))
                   (lambda () (expr-dt-convert-time-zone/raw clock nul-zone))
                   (lambda () (expr-dt-replace-time-zone/raw clock nul-zone "raise" "raise"))
                   (lambda () (expr-dt-replace-time-zone/raw clock "UTC" "ra\u0000ise" "raise"))
                   (lambda () (expr-dt-replace-time-zone/raw clock "UTC" "raise" "ra\u0000ise"))
                   (lambda () (expr-dtype-col-datetime-tz/raw micro nul-zone))
                   (lambda () (expr-lit-datetime-tz/raw 0 micro nul-zone))
                   (lambda () (expr-str->datetime-tz/raw clock #f micro nul-zone "raise" 1 1 1))
                   (lambda ()
                     (expr-str->datetime-tz/raw clock #f micro "UTC" "ra\u0000ise" 1 1 1)))])
    (define before (failed-zone-reason))
    (check-regexp-match #rx"Mars/Base" before)
    (check-raises 'contract
                  #rx"^_c-string: contract violation\n  expected: a string without a NUL\n"
                  raw)
    (check-equal? (last-error-message) before))


  (define (message-after prefix message)
    (and (string-prefix? message prefix) (substring message (string-length prefix))))
  (define (present-strings elements)
    (remove-duplicates (for/list ([v (in-list elements)] #:when (string? v)) v)))
  (define (source-dtypes elements)
    (list 'string 'categorical (cons 'enum (map string->symbol (present-strings elements)))))
  (define (enum-sources elements)
    (for/list ([dtype (in-list (source-dtypes elements))])
      (series elements #:name "c" #:dtype dtype)))
  (define (enum-verbs table target)
    (list (cons 'select (lambda () (select table (cast "c" target))))
          (cons 'with-columns (lambda () (with-columns table (cast "c" target))))
          (cons 'filter (lambda () (filter table (is-null (cast "c" target)))))
          (cons 'collect (lambda () (collect (with-columns (lazy table) (cast "c" target)))))))
  (define (grouped-verbs table target)
    (list (cons 'agg (lambda () (agg (group-by table "g") (cast "c" target))))
          (cons 'select (lambda () (select table (over (cast "c" target) "g"))))))
  (define (groups n) (for/list ([i (in-range n)]) (modulo i 2)))
  (define (with-groups source)
    (dataframe source [g (groups (len source))]))
  (define (miss-rows elements target)
    (define categories (map symbol->string (cdr target)))
    (for/list ([v (in-list elements)]
               #:when (and (string? v) (not (member v categories))))
      v))
  (define (spelled value)
    (if (for/or ([c (in-string value)]) (char-iso-control? c))
        (format "~s" value)
        (format "~s" (string->symbol value))))
  (define (polars-message who target rows)
    (define misses (miss-rows rows target))
    (define missing (length misses))
    (define shown (if (> missing 3) (take misses 2) misses))
    (define more (- missing (length shown)))
    (and (positive? missing)
         (format "~a: ~a of ~a ~a ~a not in the enum: ~a~a" who missing (length rows)
                 (if (= (length rows) 1) "value" "values") (if (= missing 1) "is" "are")
                 (string-join (map spelled shown))
                 (if (positive? more) (format ", and ~a more rows" more) ""))))
  (define (window-message? message who target elements)
    (match (regexp-match #px"^[^:]*: [0-9]+ of ([0-9]+) " message)
      [(list _ (app string->number total))
       (for/or ([start (in-range (add1 (- (length elements) total)))])
         (equal? message (polars-message who target (take (list-tail elements start) total))))]
      [_ #f]))
  (define carrier-enum '(enum UA AA))
  (define law-elements (list "UA" "B6" polars-null "XX" "UA" "B6" "ZZ"))
  (for ([message (in-list '("select: 2 of 4 values are not in the enum: B6 XX"
                            "select: 1 of 1 value is not in the enum: XX"
                            "select: 2 of 4 values are not in the enum: XX B6"
                            "select: 3 of 4 values are not in the enum: XX B6 ZZ"
                            "select: 2 of 2 values are not in the enum: B6 ZZ"
                            "select: 4 of 7 values are not in the enum: B6 XX, and 2 more rows"))])
    (check-true (window-message? message 'select carrier-enum law-elements) message))
  (for ([message (in-list '("select: 3 of 7 values are not in the enum: B6 XX"
                            "select: 1 of 4 values is not in the enum: XX"
                            "select: 2 of 4 values are not in the enum: XX"
                            "select: 4 of 7 values are not in the enum: B6 XX, and 2 more"
                            "select: 4 of 7 values are not in the enum: B6 XX"
                            "select: 3 of 7 values are not in the enum: B6, and 2 more rows"
                            "select: 1 of 4 value is not in the enum: XX, and 1 more rows"
                            "select: 1 of 4 values is not in the enum: B6 XX"
                            "select: 2 of 4 value are not in the enum: B6 XX"
                            "select: 2 of 4 values is not in the enum: B6 XX"
                            "select: 2 of 4 values are not in the enum: ZZ XX"
                            "select: 2 of 4 values are not in the enum: XX XX"
                            "select: 2 of 4 values are not in the enum: B6 XX "
                            "agg: 2 of 4 values are not in the enum: B6 XX"
                            "select: 2 of 4 values are not in '(enum UA AA): B6 XX"
                            "select: 2 values are not in the enum: B6 XX"
                            "select: 0 of 4 values are not in the enum: B6"
                            "select: 5 of 7 values are not in the enum: B6 XX, and 3 more rows"
                            "select: 4 of 9 values are not in the enum: B6 XX, and 2 more rows"
                            "select: 1 of 4 values is not in the enum: "
                            "select: 1 of 4 values is not in the enum: UA"
                            "select: 1 of 4 values is not in the enum: TEB"))])
    (check-false (window-message? message 'select carrier-enum law-elements) message))
  (define enum-cases
    (list (list carrier-enum (list "UA" polars-null "B6" "B6" "AA" polars-null))
          (list carrier-enum (list "UA" "B6"))
          (list carrier-enum (cons "UA" (for/list ([i (in-range 12)]) (format "m~a" i))))
          (list carrier-enum (list "UA" "c\nd" "e\tf"))
          (list carrier-enum (list "Very High" "UA" "Very High"))
          (list '(enum) (list "x" "y" polars-null))
          (list '(enum UA) (for/list ([i (in-range 100)]) "XX"))))
  (define lazy-enum-messages
    (with-default-polars-format
      (for*/list ([row (in-list enum-cases)]
                  [source (in-list (enum-sources (cadr row)))]
                  [table (in-value (with-groups source))]
                  [grouped? (in-list '(#f #t))]
                  [verb (in-list ((if grouped? grouped-verbs enum-verbs) table (car row)))])
        (match-define (list target elements) row)
        (match-define (cons who run) verb)
        (define message (raised-message 'polars (who-prefix who) run))
        (define context (format "~s on ~s" who elements))
        (if (eq? who 'filter)
            (check-true (window-message? message who target elements) context)
            (check-equal? message (polars-message who target elements) context))
        (message-after (format "~a: " who) message))))
  (define planted-misses (dataframe [c '("UA" "B6" "XX" "ZZ" "QQ")]))
  (define (planted-format)
    (list (raised-message 'polars (who-prefix 'select)
                          (lambda () (select planted-misses (cast "c" carrier-enum))))
          (string-contains? (dataframe->string (with-groups (series '("UA") #:name "c"))) "┆")))
  (with-environment-variable #"POLARS_FMT_TABLE_CELL_LIST_LEN" #"10"
    (with-environment-variable #"POLARS_FMT_TABLE_FORMATTING" #"ASCII_FULL"
      (check-equal? (planted-format)
                    (list (string-append "select: conversion from `str` to `enum` failed in column"
                                         " 'c' for 4 out of 5 values: [\"B6\", \"XX\", \"ZZ\","
                                         " \"QQ\"]\n\nEnsure that all values in the input column"
                                         " are present in the categories of the enum datatype.")
                          #f))
      (check-equal? (with-default-polars-format (planted-format))
                    (list "select: 4 of 5 values are not in the enum: B6 XX, and 2 more rows" #t))))
  (define repeated-miss (series (for/list ([i (in-range 100)]) "XX") #:name "c"))
  (check-equal? (raised-message 'polars (who-prefix 'cast) (lambda () (cast repeated-miss '(enum UA))))
                "cast: 100 of 100 values are not in '(enum UA): XX")
  (check-equal? (with-default-polars-format
                  (raised-message 'polars (who-prefix 'select)
                                  (lambda () (select (dataframe repeated-miss)
                                                     (cast "c" '(enum UA))))))
                "select: 100 of 100 values are not in the enum: XX XX, and 98 more rows")

  (define carriers
    (dataframe [c '("UA" "AA" "UA" "AA" "AA")] [g '(0 1 1 0 1)]))
  (define over-carriers (ref (select carriers (over (cast "c" carrier-enum) "g")) "c"))
  (check-equal? (dtype over-carriers) carrier-enum)
  (check-equal? (series->list over-carriers)
                (series->list (cast (ref carriers "c") carrier-enum)))
  (define agg-carriers
    (sort (agg (group-by carriers "g")
               (alias (first (cast "c" carrier-enum)) "first")
               (alias (last (cast "c" carrier-enum)) "last")
               (alias (count (cast "c" carrier-enum)) "count"))
          "g"))
  (check-equal? (dtype (ref agg-carriers "first")) carrier-enum)
  (check-equal? (for/list ([name '("first" "last" "count")]) (series->list (ref agg-carriers name)))
                '((UA AA) (AA AA) (2 3)))

  (define (enum-column frame)
    (list (dtype (ref frame "k")) (series->list (ref frame "k"))))
  (define first-carrier (cast (first "c") carrier-enum))
  (define scalar-enum-cases
    (list (list (lambda () (sort (agg (group-by carriers "g") (alias first-carrier "k")) "g"))
                '(UA AA))
          (list (lambda () (select carriers (col "g") (alias first-carrier "k")))
                '(UA UA UA UA UA))
          (list (lambda () (with-columns carriers (alias (cast (lit "UA") carrier-enum) "k")))
                '(UA UA UA UA UA))
          (list (lambda () (select carriers (alias (over first-carrier "g") "k")))
                '(UA AA AA UA AA))
          (list (lambda () (select carriers (alias (over (cast (lit "AA") carrier-enum) "g") "k")))
                '(AA AA AA AA AA))))
  (for ([row (in-list scalar-enum-cases)]
        [i (in-naturals)])
    (match-define (list run expected) row)
    (check-equal? (enum-column (run)) (list carrier-enum expected) (format "scalar case ~a" i)))
  (define ua-only '(enum UA))
  (for ([row (in-list (list (list "select: 1 of 1 value is not in the enum: B6"
                                  (lambda () (select carriers (col "g") (cast (lit "B6") ua-only))))
                            (list "with-columns: 1 of 1 value is not in the enum: B6"
                                  (lambda () (with-columns carriers
                                               (alias (cast (lit "B6") ua-only) "k"))))
                            (list "agg: 1 of 2 values is not in the enum: AA"
                                  (lambda () (agg (group-by carriers "g")
                                                  (cast (first "c") ua-only))))
                            (list "select: 1 of 2 values is not in the enum: AA"
                                  (lambda () (select carriers
                                                     (over (cast (first "c") ua-only) "g"))))))])
    (match-define (list message run) row)
    (check-equal? (with-default-polars-format (raised-message 'polars #rx"" run)) message))

  (define pushed (dataframe [c '("UA" "XX")] [v '(2 0)]))
  (define pushed-plan (with-columns (lazy pushed) (cast "c" ua-only)))
  (define pushed-past (collect (filter pushed-plan (> (col "v") 1))))
  (check-equal? (list (shape pushed-past) (dtype (ref pushed-past "c"))
                      (series->list (ref pushed-past "c")) (series->list (ref pushed-past "v")))
                (list '(1 2) ua-only '(UA) '(2)))
  (check-equal? (with-default-polars-format
                  (raised-message 'polars (who-prefix 'collect) (lambda () (collect pushed-plan))))
                "collect: 1 of 2 values is not in the enum: XX")
  (define filtered-first
    (collect (filter (filter (lazy pushed) (> (col "v") 1)) (p= (cast "c" ua-only) "UA"))))
  (check-equal? (list (shape filtered-first) (series->list (ref filtered-first "c")))
                (list '(1 2) '("UA")))
  (define joined-first
    (collect (filter (join (lazy pushed) (lazy (dataframe [v '(2)]))
                           #:on '("v"))
                     (p= (cast "c" ua-only) "UA"))))
  (check-equal? (list (shape joined-first) (series->list (ref joined-first "c")))
                (list '(1 2) '("UA")))
  (define grouped-pushed
    (dataframe [g '(1 1)] [c '("UA" "XX")] [v '(2 0)]))
  (for ([narrowed (list (filter (col "c") (> (col "v") 1)) (head (col "c") 1) (slice (col "c") 0 1))]
        [i (in-naturals)])
    (define grouped (agg (group-by grouped-pushed "g")
                         (alias (first (cast narrowed ua-only)) "first")
                         (alias (count (cast narrowed ua-only)) "count")))
    (check-equal? (list (dtype (ref grouped "first")) (ref (ref grouped "first") 0)
                        (ref (ref grouped "count") 0))
                  (list ua-only 'UA 1)
                  (format "agg case ~a" i))
    (check-regexp-match #rx"list\\[enum\\] [^\n]*\n[^\n]*\n[^\n]* 1 +┆ \\[\"UA\"\\] "
                        (with-default-polars-format
                          (with-environment-variable #"POLARS_TABLE_WIDTH" #"200"
                            (dataframe->string (agg (group-by grouped-pushed "g")
                                                    (alias (cast narrowed ua-only) "k")))))))
  (for ([narrowed (list (filter (col "c") (> (col "v") 1)) (head (col "c") 1) (slice (col "c") 0 1))])
    (check-raises 'polars
                  (string-append "^select: lengths don't match: the length of the window "
                                 "expression did not match that of the group\n")
                  (lambda () (select grouped-pushed (over (cast narrowed ua-only) "g")))))
  (define (fallback-message value)
    (string-append "select: conversion from `str` to `enum` failed in column 'c' for 1 out of 2 "
                   "values: [\"" value "\"]\n\nEnsure that all values in the input column are "
                   "present in the categories of the enum datatype."))
  (for ([value (list "a\"b" "a\u0000b")])
    (check-raises 'polars (string-append "^" (regexp-quote (fallback-message value)))
                  (lambda ()
                    (select (dataframe [c (list "UA" value)])
                            (cast "c" ua-only)))))

  (define forged-column
    "x' for 1 out of 1 values: [\"Q\"]\n\nThis error occurred in the following expression:\n")
  (check-equal? (with-default-polars-format
                  (raised-message 'polars (who-prefix 'select)
                                  (lambda ()
                                    (select (dataframe ['("A" "B" "C" "D" "E") #:name forged-column])
                                            (cast forged-column ua-only)))))
                (string-append "select: conversion from `str` to `enum` failed in column '"
                               forged-column "' for 5 out of 5 values: [\"A\", \"B\", … \"E\"]"
                               "\n\nEnsure that all values in the input column are present in the "
                               "categories of the enum datatype."))

  (define (cycle elements n)
    (for/list ([i (in-range n)]) (list-ref elements (modulo i (length elements)))))
  (define top-carriers (cycle '("UA" "B6" "AA" "JFK") 1000))
  (define bottom-carriers (cycle '("LGA" "UA" "TEB" "AA") 1000))
  (define wide-carriers '("UA" "B6" "AA" "JFK" "LGA" "UA" "TEB" "UA"))
  (define short-chunks '(("XX" "UA") ("XX" "XX")))
  (define narrow-carriers '("XX" "UA" "XX"))
  (define (child-rows elements) (for/list ([v (in-list elements)]) (and (string? v) v)))
  (define filtered-rows
    (for*/list ([row (in-list enum-cases)]
                [dtype (in-list (source-dtypes (cadr row)))])
      (match-define (list target elements) row)
      (list target dtype (child-rows elements) (groups (length elements)))))
  (define chunked-program
    `(let* ([target ',carrier-enum]
            [tall (vstack (dataframe (list (series ',top-carriers #:name "c")))
                          (dataframe (list (series ',bottom-carriers #:name "c"))))]
            [wide (dataframe (cons (series ',wide-carriers #:name "c")
                                   (for/list ([i (in-range ,(add1 (* 2 (processor-count))))])
                                     (series (build-list 8 (lambda (_) i))
                                             #:name (format "w~a" i)))))]
            [short (vstack (dataframe (list (series ',(car short-chunks) #:name "c")))
                           (dataframe (list (series ',(cadr short-chunks) #:name "c"))))]
            [narrow (dataframe (list (series ',narrow-carriers #:name "c")))]
            [message (lambda (run) (with-handlers ([exn:fail? exn-message]) (run) #f))]
            [grouped (lambda (target dtype elements groups)
                       (message
                        (lambda ()
                          (filter (dataframe
                                   (list (series (map (lambda (v) (or v polars-null)) elements)
                                                 #:name "c" #:dtype dtype)
                                         (series groups #:name "g")))
                                  (is-null (cast "c" target))))))])
       (write (append (for*/list ([table (list tall wide)]
                                  [run (list (lambda () (select table (cast "c" target)))
                                             (lambda () (with-columns table (cast "c" target)))
                                             (lambda () (filter table (is-null (cast "c" target)))))])
                        (message run))
                      (map message
                           (list (lambda () (select short (cast "c" target)))
                                 (lambda () (with-columns short (cast "c" target)))
                                 (lambda ()
                                   (with-columns short (cast "c" target) (alias (count "c") "n")))
                                 (lambda () (filter short (is-null (cast "c" target))))
                                 (lambda () (filter narrow (is-null (cast "c" target))))))
                      (for/list ([row (in-list ',filtered-rows)])
                        (apply grouped row))))))
  (define (chunked-cases pool)
    (define short-carriers (apply append short-chunks))
    (append (for*/list ([table (list (list (append top-carriers bottom-carriers) 'window)
                                     (list wide-carriers 'exact))]
                        [who (in-list '(select with-columns filter))])
              (match-define (list elements expected) table)
              (list who carrier-enum elements (if (eq? who 'filter) 'window expected)))
            (list (list 'select carrier-enum short-carriers
                        (cond
                          [(not pool) (cons 'exact short-chunks)]
                          [(> (length short-carriers) (* 2 pool)) short-chunks]
                          [else 'exact]))
                  (list 'with-columns carrier-enum short-carriers short-chunks)
                  (list 'with-columns carrier-enum short-carriers 'exact)
                  (list 'filter carrier-enum short-carriers short-chunks)
                  (list 'filter carrier-enum narrow-carriers 'exact))
            (for*/list ([row (in-list enum-cases)]
                        [dtype (in-list (source-dtypes (cadr row)))])
              (list 'filter (car row) (cadr row) 'window))))
  (define (chunk-message? message who target chunks)
    (for/or ([chunk (in-list chunks)])
      (equal? message (polars-message who target chunk))))
  (for ([threads (list #"1" #"2" #f)])
    (define cases (chunked-cases (and threads (string->number (bytes->string/utf-8 threads)))))
    (define-values (status output errors)
      (with-default-polars-format
        (with-environment-variable #"POLARS_MAX_THREADS" threads (call-in-child chunked-program))))
    (check-equal? (list status errors) (list 0 "") (format "~s" threads))
    (define messages (read (open-input-string output)))
    (check-equal? (length messages) (length cases) (format "~s" threads))
    (for ([message (in-list messages)]
          [row (in-list cases)])
      (match-define (list who target elements expected) row)
      (define context (format "~s on ~s under ~s" who elements threads))
      (match expected
        [_ #:when (not (string? message)) (fail (format "nothing raised: ~a" context))]
        ['window (check-true (window-message? message who target elements) context)]
        ['exact (check-equal? message (polars-message who target elements) context)]
        [(cons 'exact chunks)
         (check-true (or (equal? message (polars-message who target elements))
                         (chunk-message? message who target chunks))
                     context)]
        [chunks (check-true (chunk-message? message who target chunks) context)])))

  (define ranks '(enum c b a))
  (define ranked-sort (sort (cast "o" ranks)))
  (check-true (string-contains? (expr->string ranked-sort) "sort"))
  (check-false (string-contains? (expr->string ranked-sort) "sort_by"))
  (define ranked
    (dataframe [g '(1 1 1 2 2)] [o '("a" "c" "b" "b" "a")]))
  (define ranked-ends
    (sort (agg (group-by ranked "g")
               (alias (first (sort (cast "o" ranks))) "lo")
               (alias (last (sort (cast "o" ranks))) "hi"))
          "g"))
  (for ([group (in-list '(("a" "c" "b") ("b" "a")))]
        [i (in-naturals)])
    (define sorted (series->list (sort (cast (series group) ranks))))
    (check-equal? (ref (ref ranked-ends "lo") i) (car sorted))
    (check-equal? (ref (ref ranked-ends "hi") i) (car (reverse sorted))))

  (define floats (series '(1.5 2.5) #:name "f"))
  (define strings (series '("a" "b") #:name "s"))
  (define (typed-reduction op dtype) (hash-ref (hash-ref typed-reductions op) dtype))
  (for ([call (list (lambda () ((typed-reduction 'sum 'int32) 'v floats))
                    (lambda () ((typed-reduction 'mean 'float64) 'v strings))
                    (lambda () (series-add/who 'v floats (series '(1.0 2.0 3.0) #:name "g"))))])
    (check-raises 'polars (who-prefix 'v) call))
  (define spread (series '(1.0 2.0 4.0) #:name "x"))
  (check-equal? (map (lambda (n) (/ (round (* n 1e6)) 1e6))
                     (list (series-std/who 'v spread) (series-std/who 'v spread #:ddof 0)
                           (series-var/who 'v spread) (series-var/who 'v spread #:ddof 0)))
                (list 1.527525 1.247219 2.333333 1.555556))
  (check-equal? (series-n-unique/who 'v (series '(1 1 2))) 2)
  (for* ([source (list strings (series '(a b)) (cast strings '(enum a b)))]
         [reduce (list series-std/who series-var/who)])
    (check-false (reduce 'v source)))

  (for ([call (calls (expr-fill-null (col "v") #\a)
                     (expr-fill-nan (col "v") #\a)
                     (expr-pow (col "v") #\a)
                     (expr-clip (col "v") #:lower #\a)
                     (expr-clip (col "v") #:upper #\a)
                     (expr-is-between (col "v") #\a 3)
                     (expr-is-between (col "v") 1 #\a)
                     (expr-shift (col "v") #:fill-value #\a)
                     (expr-filter (col "v") #\a)
                     (expr-when (list (list #\a 1)) #:otherwise 2)
                     (expr-when (list (list #t #\a)) #:otherwise 2)
                     (expr-when (list (list #t 1)) #:otherwise #\a)
                     (expr-dt-truncate (col "v") #\a)
                     (expr-str-contains (col "s") #\a)
                     (expr-str-starts-with (col "s") #\a)
                     (expr-str-ends-with (col "s") #\a)
                     (expr-str-replace (col "s") #\a "b")
                     (expr-str-replace (col "s") "a" #\b)
                     (expr-str-replace-all (col "s") #\a "b")
                     (expr-str-replace-all (col "s") "a" #\b)
                     (expr-str-extract (col "s") #\a)
                     (expr-str-strip-chars (col "s") #\a)
                     (expr-str-strip-chars-start (col "s") #\a)
                     (expr-str-strip-chars-end (col "s") #\a)
                     (expr-str-strip-prefix (col "s") #\a)
                     (expr-str-strip-suffix (col "s") #\a)
                     (expr-str-slice (col "s") #\a)
                     (expr-str-slice (col "s") 0 #\a)
                     (expr-str-head (col "s") #\a)
                     (expr-str-tail (col "s") #\a)
                     (expr-str-find (col "s") #\a)
                     (expr-str-find-literal (col "s") #\a)
                     (expr-str-count-matches (col "s") #\a))])
    (match-define (cons who thunk) call)
    (check-raises 'contract (regexp (string-append (who-prefix who) not-a-literal)) thunk))
  (define mars (make-moment (datetime 2021 3 27) 0 "Mars/Base"))
  (for ([call (calls (expr-is-between (col "t") mars mars)
                     (expr-fill-null (col "t") mars)
                     (expr-clip (col "t") #:lower mars)
                     (expr-str-contains (col "t") mars))])
    (match-define (cons who thunk) call)
    (check-raises 'polars
                  (regexp (string-append (who-prefix who)
                                         "no literal of '\\(datetime microseconds \"Mars/Base\"\\)"))
                  thunk))
  (check-raises 'contract #rx"^expr-fill-null: contract violation\n  expected: [(]integer-in"
                (lambda () (expr-fill-null (col "v") (expt 2 64))))

  (define (parse-failure target column value)
    (string-append
     "^select: conversion from `str` to `" target "` failed in column '" column "' for 1 out of 2 "
     "values: \\[\"" value "\"\\]\n\nYou might want to try:\n"
     "- passing #:strict #f to set values that cannot be converted to null\n"
     "- passing str->date or str->datetime a #:format string$"))
  (define unparsed (dataframe [s '("2021-03-27" "nope")]))
  (define ab-frame (dataframe [a '(1 2)] [b '(3 4)]))
  (define misses-tag "\u0001enum-misses\u0001")
  (define forged-misses
    (string-append misses-tag
                   "{\"categories\":[\"a\"],\"missing\":1,\"total\":2,\"distinct\":1,"
                   "\"shown\":[\"b\"]}"))
  (define (duplicated name)
    (string-append "^with-columns: the name '" (regexp-quote name) "' is duplicate\n"))
  (define hint-cases
    (list (cons (parse-failure "date" "s" "nope") (lambda () (select unparsed (str->date "s"))))
          (cons (parse-failure "datetime[[]μs[]]" "s" "nope")
                (lambda () (select unparsed (str->datetime "s"))))
          (cons (parse-failure "datetime[[]μs[]]" "s" "nope")
                (lambda () (select unparsed (str->datetime "s" #:format "%Y-%m-%d"))))
          (cons (parse-failure "date" "d" "soon")
                (lambda () (select (dataframe [d '("2021-03-27" "soon")])
                                   (str->date "d"))))
          (cons "^with-columns: the name 'x' is duplicate\n"
                (lambda () (with-columns frame (alias "v" "x") (alias "v" "x"))))
          (cons (duplicated misses-tag)
                (lambda () (with-columns frame (alias "v" misses-tag) (alias "v" misses-tag))))
          (cons (duplicated forged-misses)
                (lambda ()
                  (with-columns frame (alias "v" forged-misses) (alias "v" forged-misses))))
          (cons "^collect: the name 'x' is duplicate\n"
                (lambda () (collect (with-columns (lazy frame) (alias "v" "x") (alias "v" "x")))))
          (cons (string-append "^filter: The predicate expanded to multiple expressions: "
                               "(?s:.*)Combine them into one predicate with all-horizontal or "
                               "any-horizontal[.]$")
                (lambda () (filter ab-frame (> (col #rx"^[ab]$") 1))))))
  (define hint-messages
    (for/list ([row (in-list hint-cases)])
      (raised-message 'polars (regexp (car row)) (cdr row))))
  (for ([message (in-list (append hint-messages lazy-enum-messages))])
    (check-false (regexp-match? (string-append "pl[.]|LazyFrame[.]|strict=|=True|=False"
                                               "|cast_options|_horizontal|`str[.]")
                                message)
                 message))

  (define stamped (dataframe [d '("29|10|2026")] [u '("12h30")]))
  (for ([row (in-list (list (list "d" str->date "%d|%m|%Y" (date 2026 10 29))
                            (list "u" str->time "%Hh%M" (time 12 30))
                            (list "d" str->datetime "%d|%m|%Y" (datetime 2026 10 29))))])
    (match-define (list name parse format expected) row)
    (define (parsed given) (series->list (ref (select stamped (parse name #:format given)) name)))
    (check-equal? (parsed (string->bytes/utf-8 format)) (list expected) format)
    (check-equal? (parsed format) (list expected) format)
    (check-raises 'polars (who-prefix 'select) (lambda () (parsed #f)))
    (check-raises 'contract (string-append (who-prefix (object-name parse)) "contract violation\n")
                  (lambda () (parse name #:format #"\377"))))

  (define select-unknown (select (lazy (dataframe [o '(1)])) "nope"))
  (for ([explained (list (lambda () (explain select-unknown))
                         (lambda () (explain select-unknown #:optimized #f))
                         (lambda () (explain select-unknown #:format 'tree)))])
    (check-equal? (raised-message 'polars (who-prefix 'explain) explained)
                  "explain: not found: unable to find column \"nope\"; valid columns: [\"o\"]"))

  (check-equal? (series->list (series (list (expt 2 63)))) (list (expt 2 63)))
  (check-equal? (dtype (series (list (expt 2 63)))) 'uint64)
  (check-equal? (dtype (series (list 1 polars-null (expt 2 63)))) 'uint64)
  (check-equal? (dtype (series (list -1 (sub1 (expt 2 63))))) 'int64)
  (for ([elements (list (list -1 (expt 2 63))
                        (list (expt 2 64))
                        (vector (- (expt 2 63)) (expt 2 63))
                        (list (- -1 (expt 2 63))))])
    (check-raises 'contract #rx"^series: contract violation\n" (lambda () (series elements))))
  (for* ([width (in-list '(8 16 32 64))]
         [signed? (in-list '(#t #f))]
         [given (in-list (if signed?
                             (list (expt 2 (sub1 width)) (- -1 (expt 2 (sub1 width))))
                             (list (expt 2 width) -1)))]
         [spelling (in-list (list (format "~aint~a" (if signed? "" "u") width)
                                  (format "~a~a" (if signed? "i" "u") width)))])
    (define expected (format "~aint~a/c" (if signed? "" "u") width))
    (check-raises 'contract (regexp (format "^series: contract violation\n  expected: ~a\n" expected))
                  (lambda () (series (list 0 given) #:dtype (string->symbol spelling)))))
  (check-raises 'contract #rx"^gather: contract violation\n"
                (lambda () (gather (col "v") (list (expt 2 64)))))
  (check-raises 'contract #rx"^gather: contract violation\n" (lambda () (gather (col "v") "x")))
  (check-raises 'contract #rx"^expr-gather: " (lambda () (expr-gather (col "v") "x")))

  (for ([call (calls (p-abs 1 2) (p-floor 1 2) (p-sqrt 1 2) (p-exp 1 2) (p-log 1 2 3) (p-not 1 2)
                     (p-xor 1))])
    (match-define (cons who thunk) call)
    (check-raises 'contract (regexp (string-append (who-prefix who) "arity mismatch;")) thunk))
  (check-equal? (map object-name (list p+ p- p* p/)) '(+ - * /))
  (for ([call (calls (p-log "v" #:base "e")
                     (p-log #\a)
                     (dt-strftime "t" 5)
                     (dt-timestamp "t" #:unit 'bogus)
                     (str->date "s" #:format 5)
                     (str->date "s" #:strict 'x)
                     (str->time "s" #:format 5)
                     (str->time "s" #:strict 'x))])
    (match-define (cons who thunk) call)
    (check-raises 'contract (regexp (string-append (who-prefix who) "contract violation\n")) thunk))
  (check-false (has-contract? p-log))
  (check-equal? (p-log 8 #:base 2) 3.0)

  (test-case "a malformed nested dtype is the caller's contract violation"
    (define malformed
      '((list i65) (array i64 -1) (array i64 1.5) (array i64) (struct [a i64] ["a" str])
        (struct (a)) (struct [5 i64]) (list) (list i64 i64) (list (datetime microseconds ""))
        (struct [a (list (datetime microseconds "a\u0000b"))]) (list (enum a a))))
    (define nothing (series (list polars-null polars-null)))
    (define ((blames-caller? who) e)
      (and (exn:fail:contract:blame? e)
           (regexp-match? (regexp (string-append (who-prefix who) "contract violation\n"))
                          (exn-message e))
           (regexp-match? #rx"\n  blaming: [^\n]*verb-errors\\.rkt" (exn-message e))))
    (define (refuse-all)
      (for* ([spec (in-list malformed)]
             [who+thunk (in-list (calls (cast nothing spec)
                                        (cast "n" spec)
                                        (series (list polars-null) #:dtype spec)
                                        (dataframe ["n" (list polars-null) #:dtype spec])
                                        (col spec)))])
        (match-define (cons who thunk) who+thunk)
        (check-exn (blames-caller? who) thunk (format "~a ~s" who spec))))
    (define expr-drops #f)
    (define (count-expr-drops) (set! expr-drops (drops-during expr-drop-count refuse-all)))
    (check-equal? (drops-during series-drop-count count-expr-drops) 0)
    (check-equal? expr-drops 0)))
