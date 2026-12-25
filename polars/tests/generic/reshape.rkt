#lang racket/base

(module+ test
  (require rackunit (only-in threading ~>)
           (only-in polars * Expr-ptr? dataframe->hash)
           racket/runtime-path
           (only-in racket/contract exn:fail:contract:blame?)
           (only-in racket/match match match* match-define)
           (only-in racket/string string-contains?)
           (only-in polars/private/bulk series->list)
           (only-in polars/private/csv lazyframe-scan-csv)
           (only-in polars/private/generic/clauses dataframe)
           (only-in polars/private/enum-misses enum-cast-reason)
           (only-in polars/private/generic/core
                    column-names dataframe? dtype height lazyframe? len null-count ref series
                    series? wrap-dataframe wrap-lazyframe)
           (only-in (submod polars/private/generic/json internal) read-ndjson)
           (only-in polars/private/generic/parquet read-parquet)
           (only-in polars/private/generic/ordering sort)
           (only-in polars/private/dtype-spelling dtype-spec?)
           (only-in polars/private/generic/operators
                    < <= = > >= else-when otherwise p+ p-and p-not p-or p-when p/ then)
           (only-in polars/private/expr-core expr-drop-count)
           (only-in polars/private/foreign dataframe-select dataframe-sort series-name)
           (only-in polars/private/generic/reductions alias count mean n-unique sum)
           (only-in polars/tests/generic/test-fixtures
                    check-cells col column explain-failure expr-add frame named-frame nul-frame
                    nul-names ops-df polars-null series-cells settle! v64)
           (only-in (submod polars/tests/generic/test-fixtures test) call-each-in-child)
           (only-in polars/tests/test-helpers nested-dtype-samples with-default-polars-format)
           (only-in polars/private/generic/reshape
                    collect drop-nulls filter grouped? lazy rename! reverse select unique
                    with-columns)
           (prefix-in contracted: polars/private/generic/reshape)
           (only-in (submod polars/private/generic/reshape internal)
                    agg cast column-height-problem drop group-by head pivot rename slice tail
                    unpivot with-column))

  (define (sorted-by d key) (wrap-dataframe (dataframe-sort d (list key))))

  ;; clone / rename / rename!
  (define original (series '(1 2 3) #:name "orig" #:dtype 'i32))
  (define renamed (rename original "copy"))
  (check-pred series? renamed)
  (check-equal? (series-name original) "orig")
  (check-equal? (series-name renamed) "copy")
  (check-pred void? (rename! original "mutated"))
  (check-equal? (series-name original) "mutated")
  (for ([bad (list #f 'x #"\377")])
    (check-exn #rx"^rename!: contract violation\n  expected: [^\n]*utf-8\\?[^\n]*"
               (lambda () (rename! original bad))))
  (check-exn #rx"^rename!: contract violation\n  expected: series\\?"
             (lambda () (rename! "orig" "new")))

  ;; filter: Expr predicate, mask series, racket/base fallback
  (define mask (> v64 15))
  (check-equal? (height (filter ops-df (> (col "value") 15))) 3)
  (check-equal? (height (filter ops-df mask)) 3)
  (settle!)
  (let ([before (expr-drop-count)])
    (filter ops-df mask)
    (check >= (- (expr-drop-count) before) 1))
  (check-equal? (filter even? '(1 2 3 4)) '(2 4))

  ;; group-by + agg
  (check-pred grouped? (group-by ops-df "group"))
  (define rolled
    (~> ops-df (group-by "group")
        (agg (alias (sum (col "value")) "sum_value")
             (alias (count (col "value")) "n"))))
  (check-pred dataframe? rolled)
  (check-equal? (height rolled) 3)
  (check-equal? (sort (column-names rolled) string<?) '("group" "n" "sum_value"))
  (define (group-sum g)
    (for/first ([i (in-range (height rolled))]
                #:when (string=? (ref (ref rolled #:columns "group") i) g))
      (ref (ref rolled #:columns "sum_value") i)))
  (check-equal? (group-sum "a") 35)
  (check-equal? (group-sum "b") 37)
  (check-equal? (group-sum "c") 18)

  ;; reshaping verbs (series + dataframe)
  (define (mask->list m) (for/list ([i (in-range (len m))]) (ref m i)))
  (check-equal? (mask->list (head v64 3)) '(10 25 7))
  (check-equal? (mask->list (tail v64 2)) '(30 18))
  (check-equal? (mask->list (slice v64 1 2)) '(25 7))
  (check-equal? (mask->list (reverse v64)) '(18 30 7 25 10))
  (define dups (series '(1 1 2 3 3 3) #:dtype 'i32))
  (check-equal? (len (unique dups)) 3)
  (check-equal? (n-unique dups) 3)
  (define wn (series (list 1 polars-null 3) #:dtype 'i32))
  (check-equal? (len (drop-nulls wn)) 2)
  (check-equal? (reverse '(1 2 3)) '(3 2 1))
  (check-equal? (height (head ops-df 2)) 2)
  (check-equal? (height (tail ops-df 2)) 2)
  (check-equal? (height (slice ops-df 1 3)) 3)
  (check-equal? (height (drop-nulls ops-df)) 5)
  (check-equal? (height (unique ops-df)) 5)

  ;; the unique / drop-nulls reference entry
  (define ref-dups
    (dataframe [v (list 1 1 2 polars-null)] [w '("a" "a" "b" "c")]))
  (define ref-unique (sorted-by (unique ref-dups) "v"))
  (check-equal? (column ref-unique "v") (list polars-null 1 2))
  (check-equal? (column ref-unique "w") '("c" "a" "b"))
  (check-equal? (series-cells (drop-nulls (ref ref-dups "v"))) '(1 1 2))
  (check-equal? (column (drop-nulls ref-dups) "v") '(1 1 2))
  (check-equal? (column (drop-nulls ref-dups) "w") '("a" "a" "b"))
  (check-exn #rx"^unique: contract violation.*given: '\\(1 1 2\\)"
             (lambda () (unique '(1 1 2))))

  ;; dataframe column ops: select / drop / rename / with-column
  (check-equal? (column-names (select frame '("user" "cost"))) '("user" "cost"))
  (check-equal? (column-names (select frame "score")) '("score"))
  (define sel-expr (select frame (col "user") (alias (expr-add (col "score") 1) "score1")))
  (check-equal? (column-names sel-expr) '("user" "score1"))
  (check-equal? (ref (ref sel-expr #:columns "score1") 0) 11)
  (check-equal? (column-names (drop frame '("score"))) '("user" "cost"))
  (check-equal? (column-names (drop frame "cost")) '("user" "score"))
  (check-equal? (drop '(1 2 3 4) 2) '(3 4))
  (check-equal? (column-names (rename frame "score" "points")) '("user" "points" "cost"))
  (check-equal? (height (rename frame "score" "points")) 3)
  (define withcol (with-column frame (series '(10 20 30) #:name "bonus" #:dtype 'i32)))
  (check-equal? (column-names withcol) '("user" "score" "cost" "bonus"))
  (check-equal? (ref (ref withcol #:columns "bonus") 1) 20)
  ;; with-columns: derive columns from Exprs in one pass
  (let ([d (with-columns frame (alias (p+ (col "score") 1) "score1"))])
    (check-equal? (column-names d) '("user" "score" "cost" "score1"))
    (check-equal? (ref (ref d #:columns "score1") 0) 11))
  ;; chained when / then / else-when / otherwise -> bucketed values
  (let ([d (with-columns
            (dataframe [x '(-3 0 4 12 7) #:dtype 'i32])
            (alias (~> (p-when (< (col "x") 0)) (then 0)
                       (else-when (= (col "x") 0)) (then 1)
                       (else-when (< (col "x") 10)) (then 2)
                       (otherwise 3))
                   "bucket"))])
    (check-equal? (for/list ([i (in-range 5)]) (ref (ref d #:columns "bucket") i))
                  '(0 1 2 3 2)))
  ;; cast: eager series, and Expr via with-columns
  (check-equal? (dtype (cast (series '(1 2 3) #:dtype 'i32) 'float64)) 'float64)
  (let ([d (with-columns frame (~> (col "score") (cast 'float64) (alias "scoref")))])
    (check-equal? (dtype (ref d #:columns "scoref")) 'float64))
  (check-equal? (dtype (contracted:cast (series '(1 2 3)) 'f64)) 'float64)
  (check-equal? (series-cells (cast (series '(1 2 3)) 'str)) '("1" "2" "3"))
  (check-equal? (series-cells (p/ (cast (series '(1 2 4)) 'f64))) '(1.0 0.5 0.25))
  (let ([d (with-columns frame (contracted:cast "score" 'f32))])
    (check-equal? (dtype (ref d #:columns "score")) 'float32))
  (check-exn #rx"^cast: contract violation\n  expected: \\(or/c dtype-spec\\? decimal-spec/c \\(quote binary\\)"
             (lambda () (contracted:cast (series '(1 2 3)) 'f65)))
  (check-exn #rx"^cast: contract violation\n  expected: \\(or/c Expr-ptr\\? series\\? string\\?\\)"
             (lambda () (contracted:cast 5 'f64)))
  (check-exn #rx"^cast: 1 of 2 "
             (lambda () (contracted:cast (series '("UA" "B6")) '(enum UA AA))))
  (check-exn #rx"^select: 1 of 2 values is not in the enum: B6$"
             (lambda () (with-default-polars-format
                          (select (dataframe [c '("UA" "B6")])
                                  (contracted:cast "c" '(enum UA AA))))))
  (define repeated (series (for/list ([i 5]) "B6") #:name "c"))
  (check-exn #rx"^cast: 5 of 5 values are not in '\\(enum UA AA\\): B6$"
             (lambda () (cast repeated '(enum UA AA))))
  (check-exn #rx"^select: 5 of 5 values are not in the enum: B6 B6, and 3 more rows$"
             (lambda () (with-default-polars-format
                          (select (dataframe repeated) (contracted:cast "c" '(enum UA AA))))))
  (check-exn #rx"^cast: 3 of 4 "
             (lambda () (cast (series (list 'TEB polars-null 'XYZ 'TEB 'EWR)) '(enum EWR JFK LGA))))
  (check-equal? (series-cells (cast (series (list 'EWR polars-null 'LGA)) '(enum EWR JFK LGA)))
                (list 'EWR polars-null 'LGA))
  (check-exn #rx"^cast: 2 of 2 "
             (lambda () (cast (series '(high high) #:dtype '(enum high)) '(enum low))))

  ;; categorical / enum casts: symbols out, lexical vs declared order, strict enum
  (define flights
    (dataframe [carrier '("UA" "AA" "UA" "B6")] [dest '("IAH" "MIA" "IAH" "JFK")] [n '(10 20 30 40)]))
  (define coded (with-columns flights (cast "carrier" 'categorical)
                  (cast "dest" '(enum JFK MIA IAH))))
  (check-equal? (dtype (ref coded "carrier")) 'categorical)
  (check-equal? (dtype (ref coded "dest")) '(enum JFK MIA IAH))
  (check-equal? (series-cells (ref coded "carrier")) '(UA AA UA B6))
  (check-equal? (column (sorted-by coded "carrier") "carrier") '(AA B6 UA UA))
  (check-equal? (column (sorted-by coded "dest") "dest") '(JFK MIA IAH IAH))
  (check-equal? (column (filter coded (= (col "carrier") 'UA)) "n") '(10 30))
  (check-equal? (column (filter coded (> (col "dest") "MIA")) "n") '(10 30))
  (check-equal? (~> coded (group-by "carrier") (agg (alias (sum "n") "n"))
                    (sorted-by "carrier") (column "n"))
                '(20 40 40))
  (check-equal? (column-names (select coded (col 'categorical))) '("carrier"))
  (check-equal? (column-names (select coded (col '(enum JFK MIA IAH)))) '("dest"))
  (check-equal? (column-names (select coded (col '(enum JFK MIA)))) '())
  (check-equal? (series-cells (= (ref coded "carrier") 'UA)) '(#t #f #t #f))
  (check-equal? (series-cells (cast (ref coded "dest") 'string)) '("IAH" "MIA" "IAH" "JFK"))
  (check-exn #rx"^cast: 3 of 4 "
             (lambda () (cast (ref flights "dest") '(enum JFK))))
  (check-exn #rx"^with-columns: 2 of 4 values are not in the enum: IAH IAH$"
             (lambda () (with-default-polars-format
                          (with-columns flights (cast "dest" '(enum JFK MIA))))))
  (define nul-mia (string->symbol "MI\u0000A"))
  (define nul-dests (list 'enum 'JFK nul-mia 'IAH))
  (define nul-flights (dataframe [dest (list "IAH" "MI\u0000A" "JFK")]))
  (define nul-cast (cast (ref nul-flights "dest") nul-dests))
  (check-equal? (dtype nul-cast) nul-dests)
  (check-cells nul-cast (list 'IAH nul-mia 'JFK))
  (for ([target (in-list (list "dest" (col "dest")))])
    (define nul-coded (with-columns nul-flights (cast target nul-dests)))
    (check-equal? (dtype (ref nul-coded "dest")) nul-dests)
    (check-cells (ref nul-coded "dest") (list 'IAH nul-mia 'JFK))
    (check-equal? (column-names (select nul-coded (col nul-dests))) '("dest")))

  ;; --- operators inside filter / select / when-then (integration) -----------
  (check-equal? (height (filter ops-df (p-and (>= (col "value") 10) (<= (col "value") 25)))) 3)
  (check-equal? (height (filter ops-df (p-and (> (col "value") 15) (= (col "group") "a")))) 1)
  (check-equal? (height (filter ops-df (p-or (= (col "group") "a") (= (col "group") "c")))) 3)
  (check-equal? (height (filter ops-df (p-not (= (col "group") "a")))) 3)
  (let ([m (p-and (> v64 15) (< v64 20))])
    (check-equal? (height (filter ops-df m)) 1))
  (let ([d (select frame (alias (p+ (col "score") 1) "s1"))])
    (check-equal? (for/list ([i (in-range 3)]) (ref (ref d #:columns "s1") i)) '(11 26 19)))
  (let ([d (select frame (col "user")
                   (~> (p-when (> (col "score") 15)) (then 10) (otherwise 0) (alias "th")))])
    (check-equal? (column-names d) '("user" "th"))
    (check-equal? (for/list ([i (in-range 3)]) (ref (ref d #:columns "th") i)) '(0 10 10)))

  (let* ([sales (dataframe [store '("a" "a" "b" "b")]
                           [quarter '("q1" "q2" "q1" "q2")]
                           [sales '(10 20 30 40) #:dtype 'i32])]
         [pv (pivot sales #:on '("quarter") #:index '("store") #:values '("sales") #:agg 'sum)])
    (check-equal? (sort (column-names pv) string<?) '("q1" "q2" "store"))
    (check-equal? (height pv) 2)
    (check-equal? (height (unpivot pv #:on '("q1" "q2") #:index '("store"))) 4))
  (let* ([cells (dataframe [id '(1 1 2 2 2)] [k '("x" "y" "x" "y" "y")] [v '(10 11 20 21 22)])]
         [pv (sorted-by (pivot cells #:on '("k") #:index '("id") #:values '("v")) "id")])
    (check-equal? (column-names pv) '("id" "x" "y"))
    (check-equal? (dtype (ref pv "y")) 'int64)
    (check-equal? (column pv "y") '(11 21))
    (check-exn #rx"^pivot: cannot pivot the dataframe: "
               (lambda () (pivot cells #:on '("k") #:index '("id") #:values '("v") #:agg #f))))
  (let* ([gaps (dataframe [id '(1 2 2)] [k '("y" "x" "y")] [v (list 10 polars-null 21)])]
         [sums (sorted-by (pivot gaps #:on '("k") #:index '("id") #:values '("v") #:agg 'sum) "id")]
         [counts (sorted-by (pivot gaps #:on '("k") #:index '("id") #:values '("v") #:agg 'count) "id")]
         [inferred (sorted-by (pivot gaps #:on '("k") #:index '() #:values '("v") #:agg 'sum) "id")])
    (check-equal? (column-names sums) '("id" "x" "y"))
    (check-equal? (column sums "x") '(0 0))
    (check-equal? (column counts "x") '(0 1))
    (check-equal? (dtype (ref counts "x")) 'uint32)
    (check-equal? (column-names inferred) '("id" "x" "y")))
  (let ([numeric (dataframe [id '(1 1)] [k '(10 2)] [v '(5 6)])])
    (check-equal? (column-names (pivot numeric #:on '("k") #:index '("id") #:values '("v")))
                  '("id" "2" "10")))
  (let* ([wide (dataframe [id '(1 2)] [a '(10 20)] [b '(30 40)])]
         [long (unpivot wide #:on '() #:index '("id"))])
    (check-equal? (column-names long) '("id" "variable" "value"))
    (check-equal? (column long "variable") '("a" "a" "b" "b")))

  (for ([refusal
         (list (list 'select (lambda () (select ops-df (col "nope"))))
               (list 'with-columns (lambda () (with-columns ops-df (p+ (col "nope") 1))))
               (list 'filter (lambda () (filter ops-df (> (col "nope") 1))))
               (list 'agg (lambda () (~> ops-df (group-by "group") (agg (sum "nope")))))
               (list 'agg (lambda () (~> ops-df (group-by "nope") (agg (sum "value")))))
               (list 'collect (lambda () (~> ops-df lazy (select "nope") collect)))
               (list 'collect (lambda () (~> ops-df lazy (filter (> (col "nope") 2)) collect))))])
    (match-define (list who thunk) refusal)
    (define message
      (pregexp (format "^~a: not found: unable to find column \"nope\"; valid columns: \\[[^\n]*\\]$" who)))
    (check-exn (lambda (e) (and (not (exn:fail:contract? e)) (regexp-match? message (exn-message e))))
               thunk
               (object-name message)))
  (for ([verb (in-list (list select with-columns))]
        [who (in-list '(select with-columns))])
    (check-exn (regexp (format "^~a: expected a column name, series, or Expr, got 0$" who))
               (lambda () (verb (lazy ops-df) 0))))
  (check-pred lazyframe? (lazy ops-df))
  ;; lazy head / tail / slice (build the plan, then collect)
  (check-equal? (height (~> ops-df lazy (head 2) collect)) 2)
  (check-equal? (height (~> ops-df lazy (tail 2) collect)) 2)
  (check-equal? (height (~> ops-df lazy (slice 1 3) collect)) 3)
  (for ([row (list (list (- (expt 2 33)) (+ (expt 2 33) 2) '(10 25 7 30 18))
                   (list (- (expt 2 33)) (- (expt 2 33) 2) '(10 25 7))
                   (list (- (expt 2 63)) (sub1 (expt 2 64)) '(10 25 7 30 18))
                   (list 1 (sub1 (expt 2 64)) '(25 7 30 18)))])
    (match-define (list offset length expected) row)
    (for ([via (list (list 'eager (lambda () (slice ops-df offset length)))
                     (list 'lazy (lambda () (~> ops-df lazy (slice offset length) collect)))
                     (list 'expr (lambda () (select ops-df (slice (col "value") offset length)))))])
      (match-define (list label sliced) via)
      (check-equal? (series->list (ref (sliced) "value")) expected
                    (format "~a ~a ~a" label offset length))))
  (let ([nums (dataframe [v '(1 2 3 4 5)])])
    (check-equal? (~> nums
                      (select (slice (col "v") (- (expt 2 63)) (sub1 (expt 2 64))))
                      (ref "v")
                      series->list)
                  '(1 2 3 4 5)))

  (define-runtime-path iris-csv "../../scribblings/guide/iris.csv")
  (define iris-plan
    (~> (wrap-lazyframe (lazyframe-scan-csv iris-csv))
        (filter (> (col "sepal_length") 5))
        (group-by "species")
        (agg (mean "sepal_width"))))
  (define iris-explained (contracted:explain iris-plan))
  (check-true (string-contains? iris-explained "AGGREGATE"))
  (check-true (string-contains? iris-explained "Csv SCAN ["))
  (check-true (string-contains? iris-explained "SELECTION: col(\"sepal_length\") > 5.0"))
  (check-false (string-contains? (contracted:explain iris-plan #:optimized #f) "SELECTION"))
  (check-not-equal? (contracted:explain iris-plan #:format 'tree) iris-explained)
  (check-equal? (object-name contracted:explain) 'explain)
  (check-exn exn:fail:contract:blame? (lambda () (contracted:explain ops-df)))
  (check-exn exn:fail:contract:blame? (lambda () (contracted:explain iris-plan #:format 'dot)))
  (check-exn exn:fail:contract:blame? (lambda () (contracted:explain iris-plan #:optimized 1)))
  (check-regexp-match
   (explain-failure 'explain "nope")
   (with-handlers ([exn:fail? exn-message])
     (contracted:explain (select (lazy ops-df) "nope"))))

  (for ([n (in-list nul-names)])
    (define long (dataframe [id '(0 0)] [k (list n "x")] [v '(1 2)]))
    (check-equal? (sort (column-names (pivot long #:on '("k") #:index '("id") #:values '("v")))
                        string<?)
                  (sort (list "id" n "x") string<?))
    (check-true (string-contains? (contracted:explain (lazy (nul-frame n))) n)))

  (for ([n (in-list nul-names)])
    (define named (named-frame n))
    (check-equal? (series-name (rename (series '(1)) n)) n)
    (define renamed! (series '(1)))
    (rename! renamed! n)
    (check-equal? (series-name renamed!) n)
    (for ([m (in-list nul-names)] #:unless (equal? m n))
      (check-equal? (column-names (rename named "a" m)) (list n m)))
    (check-equal? (column-names (rename (dataframe [a '(1)]) "a" n))
                  (list n))
    (check-equal? (column-names (rename named n "z")) '("z" "a"))
    (check-equal? (column-names (select named (col n))) (list n))
    (check-equal? (~> named (select (col n)) (ref 0) series->list) '(1 2))
    (check-equal? (column-names (select named (alias (col "a") n))) (list n))
    (check-equal? (column-names (drop named n)) '("a"))
    (check-equal? (column-names (drop named (string->bytes/utf-8 n))) '("a"))
    (check-equal? (column-names (drop named (list (string->bytes/utf-8 n)))) '("a"))
    (define selected (~> named (dataframe-select (list n)) wrap-dataframe))
    (check-equal? (column-names selected) (list n))
    (check-equal? (~> selected (ref 0) series->list) '(1 2))
    (define on-n (dataframe [id '(0 0)] ['("x" "y") #:name n] [v '(1 2)]))
    (check-equal? (column-names (pivot on-n #:on (list n) #:index '("id") #:values '("v")))
                  '("id" "x" "y"))
    (check-equal? (column-names (pivot on-n #:on '("id") #:index (list n) #:values '("v")))
                  (list n "0"))
    (define melted (unpivot named #:on '("a") #:index (list n)))
    (check-equal? (column-names melted) (list n "variable" "value"))
    (check-equal? (~> melted (ref 0) series->list) '(1 2)))

  (define three-rows (dataframe [v '(1 2 3)]))
  (for ([row (in-list `((,three-rows (0) #f)
                        (,three-rows (1 2 3) #f)
                        (,(dataframe '()) (1 2) #f)
                        (,(head three-rows 0) (0) #f)
                        (,three-rows (1 2)
                         "unable to add a column of length 2 to a DataFrame of height 3")
                        (,(head three-rows 0) (1 2)
                         "unable to add a column of length 2 to a DataFrame of height 0")))])
    (match-define (list d cells expected) row)
    (check-equal? (column-height-problem d (series cells #:name "w")) expected
                  (format "~s beside height ~a" cells (height d))))

  (test-case "the reference's reverse example"
    (define reversed (reverse (series '(1 2 3) #:name "r")))
    (check-equal? (series->list reversed) '(3 2 1))
    (check-equal? (series-name reversed) "r")
    (check-equal? (column (select (dataframe [c '(-5 12 31)])
                                  (reverse (col "c")))
                          "c")
                  '(31 12 -5))
    (check-equal? (reverse '(1 2 3)) '(3 2 1))
    (check-exn #rx"^reverse: expected a series, Expr, or list, got \"c\""
               (lambda () (reverse "c"))))

  (define-runtime-path data-dir "../../scribblings/data")
  (define nothing (series (list polars-null polars-null)))
  (define (nothing-cast-in-plan spelling)
    (dtype (ref (select (dataframe ["n" (list polars-null polars-null)]) (cast "n" spelling)) "n")))

  (test-case "a nested cast of an all-null series gives the canonical datum"
    (for ([sample (in-list (nested-dtype-samples 300))])
      (match-define (list spelling canonical) sample)
      (define label (format "~s" spelling))
      (define r (cast nothing spelling))
      (check-equal? (dtype r) canonical label)
      (check-equal? (len r) 2 label)
      (check-equal? (null-count r) 2 label)
      (check-equal? (nothing-cast-in-plan spelling) canonical label)
      (check-equal? (dtype (cast r (dtype r))) canonical label)
      (check-equal? (dtype (ref (select (dataframe ["r" r]) (cast "r" (dtype r))) "r")) canonical
                    label)))

  (test-case "a zone is canonical inside nesting"
    (for ([spelling (in-list '((list (datetime microseconds "+01:00"))
                               (struct [t (datetime microseconds "+01:00")])))]
          [expected (in-list '((list (datetime microseconds "Etc/GMT-1"))
                               (struct ("t" (datetime microseconds "Etc/GMT-1")))))])
      (check-equal? (dtype (cast nothing spelling)) expected)
      (check-equal? (nothing-cast-in-plan spelling) expected)))

  (test-case "a flat cast gives the dtype it gave before nesting"
    (define flat-casts
      '((int8 int8) (int16 int16) (int32 int32) (int64 int64) (uint8 uint8) (uint16 uint16)
        (uint32 uint32) (uint64 uint64) (float32 float32) (float64 float64) (boolean boolean)
        (string string) (i8 int8) (i16 int16) (i32 int32) (i64 int64) (u8 uint8) (u16 uint16)
        (u32 uint32) (u64 uint64) (f32 float32) (f64 float64) (bool boolean) (str string)
        (date date) (time time) (datetime (datetime microseconds #f)) (categorical categorical)
        (null null) (binary binary) (duration (duration microseconds))
        ((datetime nanoseconds) (datetime nanoseconds #f))
        ((datetime nanoseconds #f) (datetime nanoseconds #f))
        ((duration nanoseconds) (duration nanoseconds))
        ((duration nanoseconds #f) (duration nanoseconds))
        ((datetime microseconds) (datetime microseconds #f))
        ((datetime microseconds #f) (datetime microseconds #f))
        ((duration microseconds) (duration microseconds))
        ((duration microseconds #f) (duration microseconds))
        ((datetime milliseconds) (datetime milliseconds #f))
        ((datetime milliseconds #f) (datetime milliseconds #f))
        ((duration milliseconds) (duration milliseconds))
        ((duration milliseconds #f) (duration milliseconds))
        ((datetime #f) (datetime microseconds #f)) ((datetime #f #f) (datetime microseconds #f))
        ((duration #f) (duration microseconds)) ((duration #f #f) (duration microseconds))
        ((datetime none) (datetime microseconds #f))
        ((datetime none #f) (datetime microseconds #f))
        ((duration none) (duration microseconds)) ((duration none #f) (duration microseconds))
        ((datetime microseconds "UTC") (datetime microseconds "UTC"))
        ((datetime nanoseconds "Europe/Brussels") (datetime nanoseconds "Europe/Brussels"))
        ((datetime milliseconds "+01:00") (datetime milliseconds "Etc/GMT-1"))
        ((enum a b) (enum a b)) ((enum) (enum))))
    (for ([row (in-list flat-casts)])
      (match-define (list spelling expected) row)
      (check-equal? (dtype (cast nothing spelling)) expected (format "~s" spelling)))
    (check-equal? (dtype (ref (read-parquet (build-path data-dir "produce.parquet")) "price"))
                  '(decimal 10 2)))

  (define nested-record
    (call-with-input-file (build-path data-dir "nested-dtype-expected.rktd") read))

  (define (check-cast-outcome result who outcome label)
    (match* (outcome result)
      [((list 'ok expected) _) (check-equal? result (list 'ok expected) label)]
      [((list 'error fragment) (list 'error message))
       (check-regexp-match (regexp (string-append "^" (regexp-quote (format "~a: " who))))
                           message label)
       (check-true (string-contains? message (or (enum-cast-reason fragment) fragment))
                   (format "~a: ~s" label message))]
      [(_ _) (fail (format "~a: expected ~s, gave ~s" label outcome result))]))

  (define deprecated-wraps '(id-list))

  (test-case "nested casts of real data give Python's outcomes"
    (define cases
      (for*/list ([row (in-list (hash-ref nested-record 'casts))]
                  [in-plan? (in-list '(#f #t))])
        (cons row in-plan?)))
    (define forms
      (for/list ([case (in-list cases)])
        (match-define (cons (list _ file column target _) in-plan?) case)
        (define frame `(read-ndjson ,(path->string (build-path data-dir file))))
        `(with-handlers ([exn:fail? (lambda (e) (list 'error (exn-message e)))])
           (list 'ok (dtype ,(if in-plan?
                                 `(ref (select ,frame (cast ,column ',target)) ,column)
                                 `(cast (ref ,frame ,column) ',target)))))))
    (define-values (status runs completed errors)
      (call-each-in-child '((only-in polars cast dtype read-ndjson ref select)) forms
                          #:timeout 300))
    (check-equal? status 0 errors)
    (check-equal? completed (length forms) errors)
    (for ([run (in-list (or runs '()))]
          [case (in-list cases)])
      (match-define (list result stderr) run)
      (match-define (cons (list name _ _ _ outcome) in-plan?) case)
      (define label (format "~a~a" name (if in-plan? " in a plan" "")))
      (check-cast-outcome result (if in-plan? 'select 'cast) outcome label)
      (if (memq name deprecated-wraps)
          (check-regexp-match #rx"to list type is deprecated" stderr label)
          (check-equal? stderr "" label))))

  (define tags (ref (read-ndjson (build-path data-dir "nested.ndjson")) "tags"))

  (test-case "a target holding an enum anywhere casts strictly"
    (check-equal? (dtype tags) '(list string))
    (check-exn #rx"^cast: " (lambda () (cast tags '(list (enum a b)))))
    (check-exn #rx"^select: "
               (lambda () (select (dataframe ["s" tags]) (cast "s" '(list (enum a b))))))
    (check-equal? (dtype (cast tags '(list (enum a b z)))) '(list (enum a b z)))
    (check-equal? (dtype (cast tags '(list i64))) '(list int64))
    (check-equal? (null-count (cast tags '(list i64))) 1))

  (test-case "the reference's nested examples"
    (define grouped
      (~> (dataframe ["g" '("a" "b" "a")] ["v" '(1 2 3)])
          (group-by "g")
          (agg (col "v"))
          (sort "g")))
    (check-equal? (column-names grouped) '("g" "v"))
    (check-equal? (column grouped "g") '("a" "b"))
    (check-equal? (len grouped) 2)
    (check-equal? (dtype (ref grouped "v")) '(list int64))
    (check-equal? (series->list (ref grouped "v")) '((1 3) (2)))
    (check-equal? (dtype (cast nothing '(struct [id u32] ["first name" str])))
                  '(struct ("id" uint32) ("first name" string)))
    (check-equal? (dtype (cast nothing '(array (list f32) 3))) '(array (list float32) 3))
    (check-equal? (dtype (cast nothing '(list (datetime milliseconds "Europe/Brussels"))))
                  '(list (datetime milliseconds "Europe/Brussels")))
    (check-exn (lambda (e) (and (exn:fail:contract:blame? e)
                                (regexp-match? #rx"^cast: contract violation\n" (exn-message e))))
               (lambda () (contracted:cast nothing '(struct [a i64] ["a" str]))))
    (check-equal? (column-names (select grouped (col '(list i64)))) '("v"))
    (check-equal? (dtype (cast (series (list polars-null)) '(list i64))) '(list int64))
    (check-true (dtype-spec? '(struct [a i64] [b (list str)])))
    (check-false (dtype-spec? '(struct [a i64] ["a" str])))
    (define letter-lists
      (~> (dataframe ["g" '(1 1)] ["s" '("a" "z")])
          (group-by "g")
          (agg (col "s"))
          (ref "s")))
    (check-equal? (dtype (cast letter-lists '(list categorical))) '(list categorical))
    (check-exn #rx"^cast: " (lambda () (cast letter-lists '(list (enum a b)))))
    (define built (series '((1 2) (3)) #:dtype '(list i64)))
    (check-equal? (dtype built) '(list int64))
    (check-equal? (series->list built) '((1 2) (3))))

  (let ()
    (define-check (check-column actual kind values)
      (check-equal? (dtype actual) kind)
      (check-equal? (series->list actual) values))

    (define frame
      (dataframe [g '("x" "x" "x" "y" "y")]
                 [a (list 3 polars-null 3 1 2)]
                 [b (list polars-null 5 polars-null 7 polars-null)]))
    (define (only e) (ref (select frame (alias e "out")) "out"))

    (test-case "unique of a column, by name or expression"
      (for ([x (in-list (list "a" (col "a")))])
        (check-pred Expr-ptr? (unique x))
        (check-column (only (unique x #:maintain-order #t)) 'int64 (list 3 polars-null 1 2)))
      (check-column (only (sort (unique "a"))) 'int64 (list polars-null 1 2 3))
      (check-equal? (dataframe->hash
                     (sort (agg (group-by frame "g") (unique "a" #:maintain-order #t)) "g"))
                    (hash "g" #("x" "y") "a" (vector (list 3 polars-null) '(1 2))))
      (check-exn #rx"^with-columns: .*length 4" (lambda () (with-columns frame (unique "a")))))

    (test-case "unique of a series can keep its order, a frame's cannot"
      (define s (series (list 2 1 2 polars-null polars-null) #:name "s"))
      (check-column (unique s #:maintain-order #t) 'int64 (list 2 1 polars-null))
      (check-equal? (series-name (unique s #:maintain-order #t)) "s")
      (check-column (sort (unique s)) 'int64 (list polars-null 1 2))
      (check-exn #rx"^unique: contract violation.*column-only/c"
                 (lambda () (unique frame #:maintain-order #t)))))

  (test-case "the reference's unique examples"
    (define dups (dataframe [v (list 1 1 2 polars-null)] [w '("a" "a" "b" "c")]))
    (check-equal? (column (select dups (unique "v" #:maintain-order #t)) "v") (list 1 2 polars-null))
    (check-equal? (~> dups (group-by "w") (agg (unique "v")) (sort "w") dataframe->hash)
                  (hash "w" #("a" "b" "c") "v" (vector '(1) '(2) (list polars-null))))
    (check-equal? (series->list (unique (ref dups "w") #:maintain-order #t)) '("a" "b" "c"))
    (check-exn #rx"^unique: contract violation.*column-only/c"
               (lambda () (unique dups #:maintain-order #t))))

  (let ()
    (define frame (dataframe [a '(1 2)]))
    (define added (series '(3 4) #:name "b"))

    (test-case "with-columns adds a series, or replaces the column of its name"
      (check-equal? (dataframe->hash (with-columns frame added)) (hash "a" #(1 2) "b" #(3 4)))
      (check-equal? (column-names (with-columns frame added)) '("a" "b"))
      (check-equal? (dataframe->hash (with-columns frame (series '("x" "y") #:name "a")))
                    (hash "a" #("x" "y"))))

    (test-case "a series mixes with expressions, in a list and on a plan"
      (check-equal? (dataframe->hash (with-columns frame (list added (* (col "a") 2))))
                    (hash "a" #(2 4) "b" #(3 4)))
      (check-equal? (~> frame lazy (with-columns added) collect dataframe->hash)
                    (hash "a" #(1 2) "b" #(3 4)))
      (check-equal? (dataframe->hash (with-columns frame (alias (* (col "a") 3) "c") added))
                    (hash "a" #(1 2) "b" #(3 4) "c" #(3 6))))

    (test-case "select takes a series too"
      (check-equal? (dataframe->hash (select frame added "a")) (hash "a" #(1 2) "b" #(3 4)))
      (check-equal? (dataframe->hash (select frame (series '(3 4 5) #:name "b")))
                    (hash "b" #(3 4 5))))

    (test-case "a series of another length is refused, one value included"
      (check-exn #rx"^with-columns: .*length 3 .*height 2"
                 (lambda () (with-columns frame (series '(1 2 3) #:name "b"))))
      (check-exn #rx"^with-columns: .*length 1 .*height of 2"
                 (lambda () (with-columns frame (series '(1) #:name "b")))))

    (test-case "the refusal of any other value is one line"
      (check-exn #rx"^with-columns: expected a column name, index, series, or Expr, got [^\n]*$"
                 (lambda () (with-columns frame (hash 1 2))))))

  (test-case "the reference's with-columns example of two series"
    (define stock (dataframe [item '("pen" "cup")] [sold '(4 7)]))
    (check-equal? (dataframe->hash (with-columns stock
                                     (series '(5 7) #:name "sold")
                                     (series '(1.5 8.0) #:name "price")))
                  (hash "item" #("pen" "cup") "sold" #(5 7) "price" #(1.5 8.0)))
    (check-exn #rx"^with-columns: .*length 3 .*height 2"
               (lambda () (with-columns stock (series '(1 2 3) #:name "price"))))))
