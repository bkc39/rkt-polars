#lang racket/base

(module+ test
  (require (prefix-in base: (only-in racket/base list-tail max min))
           (only-in gregor date<?)
           rackunit
           racket/match
           (only-in racket/list
                    append-map check-duplicates drop drop-right filter-map filter-not make-list
                    range remove-duplicates take)
           (only-in racket/sequence in-slice)
           (only-in racket/set list->seteq)
           (only-in racket/string string-join string-contains?)
           (only-in threading ~>)
           (only-in polars
                    * + > = agg alias cast col collect dataframe dtype element explode
                    expr->string filter first group-by implode is-null last lazy len list-agg
                    list-diff list-eval list-first list-item list-tail max meta-output-name
                    meta-root-names min mod n-unique polars-null polars-null?
                    ref select series series->list slice sort sum vstack with-columns)
           (only-in polars/tests/generic/frame-table columns-of recorded-columns refusal-checker)
           (only-in polars/tests/generic/list-namespace-table
                    cases fixtures list-functions recorded run wrong-dtype-text)
           (only-in polars/tests/generic/nested-gen build-leaves generated-cases leaf-pool)
           (only-in (submod polars/tests/generic/test-fixtures test) call-each-in-child)
           (only-in polars/tests/test-helpers contains-all? contract-violation-of message-of))

  (define N polars-null)

  (define flags '(#t #f))

  (define fixture-names (map car fixtures))

  (define check-refused (refusal-checker run))

  (test-case "the table and Python's record name the same cases, once each"
    (check-false (check-duplicates (map car cases)))
    (check-equal? (list->seteq (map car cases)) (list->seteq (hash-keys recorded))))

  (define (lazily form)
    (define (lazy-frames form)
      (match form
        [(? symbol? name) #:when (memq name fixture-names) `(lazy ,name)]
        [(list parts ...) (map lazy-frames parts)]
        [_ form]))
    `(collect ,(lazy-frames form)))

  (for ([row (in-list cases)])
    (match-define (list name (and form (list verb _ ...)) carried ...) row)
    (define python (recorded-columns recorded name))
    (test-case (format "~a gives Python's columns, or raises as it does, lazily too" name)
      (match carried
        ['()
         (check-equal? (columns-of (run form)) python)
         (check-equal? (columns-of (run (lazily form))) python)]
        [(list text)
         (check-false python)
         (check-refused form verb text)
         (check-refused (lazily form) 'collect text)])))

  (define null-count-cases
    (append
     `([(select no-rows (list-head "v" "n")) (("v" (list int64) ()))]
       [(select one-row (list-head "v" "n")) (("v" (list int64) (,N)))]
       [(select one-row (list-tail "v" "n")) (("v" (list int64) (,N)))]
       [(filter stacked (is-null (list-head "v" "n")))
        (("v" (list int64) ((7 8 9))) ("n" int64 (,N)))]
       [(filter stacked (> (list-len (list-head "v" "n")) 2))
        (("v" (list int64) ()) ("n" int64 ()))]
       [(with-columns all-null-first (list-head "v" "n"))
        (("v" (list int64) (,N ,N (1) (4 5))) ("n" int64 (1 2 1 2)))]
       [(sort (agg (group-by stacked "n") (list-tail "v" "n")) "n")
        (("n" int64 (,N 1 2)) ("v" (list (list int64)) ((,N) ((3)) ((5 6)))))])
     (append-map
      (match-lambda
        [(list form cells)
         `([(select stacked ,form) (("v" (list int64) ,cells))]
           [(with-columns stacked ,form) (("v" (list int64) ,cells) ("n" int64 (1 2 ,N)))])])
      `([(list-head "v" "n") ((1) (4 5) ,N)]
        [(list-tail "v" "n") ((3) (5 6) ,N)]
        [(list-slice "v" 0 "n") ((1) (4 5) ,N)]
        [(list-slice "v" "n" 1) ((2) (6) ,N)]
        [(list-slice "v" "n") ((2 3) (6) ,N)]
        [(list-slice "v" "n" "n") ((2) (6) ,N)]))))

  (for ([row (in-list null-count-cases)])
    (match-define (list form expected) row)
    (test-case (format "~s gives a null count's row null, lazily too" form)
      (check-equal? (columns-of (run form)) expected)
      (check-equal? (columns-of (run (lazily form))) expected)))

  ;; Python 1.42.1 gives wrong rows, raises or panics on these (#430, #431).
  (define fixed-cases
    `([(select cats (list-min "v")) (("v" categorical (heron auk)))]
      [(select cats (list-max "v")) (("v" categorical (tern tern)))]
      [(select enums (list-min "v")) (("v" (enum c a b) (c b ,N)))]
      [(select enums (list-max "v")) (("v" (enum c a b) (a b ,N)))]
      [(select deep (list-contains "v" (cast (concat-list 1) '(list i64))))
       (("v" boolean (#t ,N #f #f)))]
      [(select deep (list-contains "v" (cast (concat-list 1) '(list i64)) #:nulls-equal #f))
       (("v" boolean (#t ,N #f #f)))]
      [(select deep (list-contains "v" (cast (lit polars-null) '(list i64)) #:nulls-equal #f))
       (("v" boolean (,N ,N ,N ,N)))]
      [(select deep (list-contains "s" (cast (as-struct (alias (lit 1) "a")) '(struct [a i64]))))
       (("s" boolean (#t ,N #f #f)))]
      [(select one-row (list-join "t" (explode (concat-list (lit "-") (lit "+")))))
       (("t" string ("a-b" "a+b")))]
      [(select main (list-get "v" (- (expt 2 63)) #:null-on-oob #t))
       (("v" int64 (,N ,N ,N ,N)))]
      [(select main (list-agg "v" (lit 5))) (("v" int32 (5 5 ,N 5)))]
      [(select nulls (list-agg "v" (min (element)))) (("v" null (,N ,N ,N)))]
      [(select deep (list-agg "s" (first (element))))
       (("s" (struct ("a" int64)) (,(hash "a" 2) ,N ,(hash "a" 3) ,N)))]
      [(select short (list-diff "v" #:n 3 #:null-behavior 'drop)) (("v" (list int64) (() (4))))]
      [(select no-lists (list-diff "v")) (("v" (list int64) (,N ,N)))]))

  (for ([row (in-list fixed-cases)])
    (match-define (list form expected) row)
    (test-case (format "~s gives the right rows, lazily too" form)
      (check-equal? (columns-of (run form)) expected)
      (check-equal? (columns-of (run (lazily form))) expected)))

  (for ([row (in-list
              '([(select tags (list-join "t" (explode (concat-list (lit "-") (lit "+")))))
                 "arguments for `list.join` have different lengths (5 != 2)"]
                [(select main (list-get "v" (- (expt 2 63)))) "get index is out of bounds"]))])
    (match-define (list form text) row)
    (test-case (format "~s raises, lazily too" form)
      (check-refused form 'select text)
      (check-refused (lazily form) 'collect text)))

  (define integers '(int8 int32 int64))
  (define leaves (append integers '(boolean string date)))

  (define list-columns
    (filter-map (match-lambda
                  [(list _ (list 'list (? symbol? leaf)) cells) (list leaf cells)]
                  [_ #f])
                (generated-cases 120 #:seed 412 #:leaves leaves #:kinds '(list))))

  (test-case "the generated columns cover every leaf"
    (check-equal? (list->seteq (map car list-columns)) (list->seteq leaves)))

  (define (list-frame leaf cells)
    (dataframe ["v" cells #:dtype (list 'list leaf)]
               ["i" (range (length cells)) #:dtype 'i64]))

  (define (stacked-sliced-and-filtered leaf cells)
    (define df (list-frame leaf cells))
    (define height (length cells))
    (define twice (append cells cells))
    (define odd-cells
      (for/list ([cell (in-list cells)] [i (in-naturals)] #:when (odd? i)) cell))
    (define odd-rows (= (mod (col "i") 2) 1))
    (list (list leaf df cells)
          (list leaf (vstack df df) twice)
          (list leaf (slice (vstack df df) 1 height) (take (drop twice (min 1 height)) height))
          (list leaf (filter df odd-rows) odd-cells)
          (list leaf (filter (vstack df df) odd-rows) (append odd-cells odd-cells))))

  (define copies
    (append-map (match-lambda [(list leaf cells) (stacked-sliced-and-filtered leaf cells)])
                list-columns))

  (define (of-leaves wanted rows)
    (filter (match-lambda [(list leaf _ ...) (memq leaf wanted)]) rows))

  (define (values-of df e)
    (series->list (ref (select df e) "v")))

  (define (present cell)
    (filter-not polars-null? cell))

  (define ((of-present f) cell)
    (match (present cell)
      ['() N]
      [xs (f xs)]))

  (define (before? a b)
    (match a
      [(? number?) (< a b)]
      [(? string?) (string<? a b)]
      [(? boolean?) (and (not a) b)]
      [_ (date<? a b)]))

  (define ((sorted descending nulls-last) cell)
    (define ascending (sort (present cell) before?))
    (define values (if descending (reverse ascending) ascending))
    (define nulls (filter polars-null? cell))
    (if nulls-last (append values nulls) (append nulls values)))

  (define (wrapped bits n)
    (define low (modulo n (expt 2 bits)))
    (if (< low (expt 2 (sub1 bits))) low (- low (expt 2 bits))))

  (define ((wrapped-sum bits) cell)
    (wrapped bits (apply + (present cell))))

  (define ((shifted n) cell)
    (define gap (make-list (base:min (abs n) (length cell)) N))
    (if (negative? n)
        (append (drop cell (length gap)) gap)
        (append gap (drop-right cell (length gap)))))

  (define ((differences n) cell)
    (for/list ([x (in-list cell)] [earlier (in-list ((shifted n) cell))])
      (if (or (polars-null? x) (polars-null? earlier)) N (wrapped 64 (- x earlier)))))

  (define ((dropped-differences n) cell)
    (define gap (base:min (abs n) (length cell)))
    ((if (negative? n) drop-right drop) ((differences n) cell) gap))

  (define ((kept holds?) cell)
    (filter holds? (present cell)))

  (define (comparisons item)
    (list (list '= (lambda (x) (equal? x item)))
          (list '> (lambda (x) (before? item x)))
          (list '<= (lambda (x) (not (before? item x))))))

  (define shifts (range -3 4))
  (define far-shifts (list (- (expt 2 63)) -100 100 (sub1 (expt 2 63))))

  (define (rounded-mean xs)
    (exact->inexact (/ (apply + xs) (length xs))))

  (define ((at index) cell)
    (define i (if (negative? index) (+ (length cell) index) index))
    (if (< -1 i (length cell)) (list-ref cell i) N))

  (define ((window offset count) cell)
    (define height (length cell))
    (define (clamp i) (max 0 (min i height)))
    (cond
      [(or (polars-null? offset) (polars-null? count)) N]
      [else
       (define start (if (negative? offset) (+ height offset) offset))
       (define from (clamp start))
       (define to (if count (clamp (+ start count)) height))
       (take (drop cell from) (max 0 (- to from)))]))

  (define (last-window count)
    (if (or (polars-null? count) (zero? count)) (window 0 count) (window (- count) count)))

  (define ((some ignore-nulls) cell)
    (cond
      [(member #t cell) #t]
      [(and (not ignore-nulls) (member N cell)) N]
      [else #f]))

  (define ((every ignore-nulls) cell)
    (cond
      [(member #f cell) #f]
      [(and (not ignore-nulls) (member N cell)) N]
      [else #t]))

  (define ((joined ignore-nulls) cell)
    (if (and (not ignore-nulls) (member N cell)) N (string-join (present cell) "-")))

  (define counterparts
    (append
     (list (list '(list-len "v") length leaves)
           (list '(list-n-unique "v") (compose1 length remove-duplicates) leaves)
           (list '(list-sum "v") (wrapped-sum 64) '(int8 int64))
           (list '(list-sum "v") (wrapped-sum 32) '(int32))
           (list '(list-mean "v") (of-present rounded-mean) '(int8 int32))
           (list '(list-min "v") (of-present (compose1 first (sorted #f #f))) leaves)
           (list '(list-max "v") (of-present (compose1 last (sorted #f #f))) leaves)
           (list '(list-first "v") (at 0) leaves)
           (list '(list-last "v") (at -1) leaves)
           (list '(list-head "v") (window 0 5) leaves)
           (list '(list-tail "v") (window -5 5) leaves)
           (list '(list-reverse "v") reverse leaves)
           (list '(list-drop-nulls "v") present leaves)
           (list '(list-unique "v" #:maintain-order #t) remove-duplicates leaves)
           (list '(~> "v" list-unique list-sort)
                 (compose1 (sorted #f #f) remove-duplicates)
                 leaves)
           (list '(list-sort (list-sort "v")) (sorted #f #f) leaves))
     (for*/list ([descending (in-list flags)] [nulls-last (in-list flags)])
       (list `(list-sort "v" #:descending ,descending #:nulls-last ,nulls-last)
             (sorted descending nulls-last)
             leaves))
     (append-map
      (lambda (ignore-nulls)
        (list (list `(list-any "v" #:ignore-nulls ,ignore-nulls) (some ignore-nulls) '(boolean))
              (list `(list-all "v" #:ignore-nulls ,ignore-nulls) (every ignore-nulls) '(boolean))
              (list `(list-join "v" "-" #:ignore-nulls ,ignore-nulls) (joined ignore-nulls)
                    '(string))))
      flags)
     (for/list ([i (in-range -5 5)])
       (list `(list-get "v" ,i #:null-on-oob #t) (at i) leaves))
     (for/list ([n (in-range 6)])
       (list `(list-head "v" ,n) (window 0 n) leaves))
     (for/list ([n (in-range 6)])
       (list `(list-tail "v" ,n) (last-window n) leaves))
     (for/list ([offset (in-range -5 6)])
       (list `(list-slice "v" ,offset) (window offset #f) leaves))
     (for*/list ([offset (in-range -5 6)] [count (in-range 4)])
       (list `(list-slice "v" ,offset ,count) (window offset count) leaves))
     (for*/list ([leaf (in-list leaves)]
                 [item (in-list (cons N (vector->list (leaf-pool leaf))))])
       (list `(list-contains "v" ',item) (lambda (cell) (and (member item cell) #t))
             (list leaf)))
     (for*/list ([leaf (in-list leaves)]
                 [item (in-vector (leaf-pool leaf))]
                 [comparison (in-list (comparisons item))])
       (match-define (list op holds?) comparison)
       (list `(list-filter "v" (,op (element) ',item)) (kept holds?) (list leaf)))
     (append-map
      (lambda (n)
        (list (list `(list-shift "v" ,n) (shifted n) leaves)
              (list `(list-diff "v" #:n ,n) (differences n) '(int64))
              (list `(list-diff "v" #:n ,n #:null-behavior 'drop) (dropped-differences n)
                    '(int64))))
      (append shifts far-shifts))
     (for/list ([n (in-list shifts)])
       (list `(list-shift (list-shift "v" ,n) (- ,n)) (compose1 (shifted (- n)) (shifted n))
             leaves))))

  (for ([row (in-list counterparts)])
    (match-define (list form counterpart defined) row)
    (test-case (format "~s is its Racket counterpart on each list, stacked, sliced and filtered too"
                       form)
      (define e (run form))
      (for ([copy (in-list (of-leaves defined copies))])
        (match-define (list leaf df cells) copy)
        (check-equal? (values-of df e)
                      (for/list ([cell (in-list cells)])
                        (if (polars-null? cell) N (counterpart cell)))
                      (format "~s ~s" leaf cells)))))

  (define parts-by-column
    (list (list '(list-head "v" "n") (lambda (_offset n) (window 0 n)))
          (list '(list-tail "v" "n") (lambda (_offset n) (last-window n)))
          (list '(list-slice "v" 1 "n") (lambda (_offset n) (window 1 n)))
          (list '(list-slice "v" "offset") (lambda (offset _n) (window offset #f)))
          (list '(list-slice "v" "offset" 2) (lambda (offset _n) (window offset 2)))
          (list '(list-slice "v" "offset" "n") window)))

  (define nonempty-columns
    (filter (match-lambda [(list _ cells) (pair? cells)]) list-columns))

  (define (stack frames)
    (for/fold ([df (car frames)]) ([below (in-list (cdr frames))]) (vstack df below)))

  (define (rows->frame leaf rows)
    (match-define (list (list cells offsets counts) ...) rows)
    (dataframe ["v" cells #:dtype (list 'list leaf)]
               ["offset" offsets #:dtype 'i64]
               ["n" counts #:dtype 'i64]))

  (for ([row (in-list parts-by-column)])
    (match-define (list form part) row)
    (test-case (format "~s gives a stacked frame what it gives the same rows in one chunk" form)
      (define e (run form))
      (define missing (is-null e))
      (for ([column (in-list nonempty-columns)])
        (match-define (list leaf cells) column)
        (define rows
          (for/list ([cell (in-list cells)]
                     [offset (in-cycle (list -2 N 1 0 N))]
                     [n (in-cycle (list N 2 0))])
            (list cell offset n)))
        (define whole (rows->frame leaf rows))
        (check-equal? (values-of whole e)
                      (for/list ([row (in-list rows)])
                        (match-define (list cell offset n) row)
                        (if (polars-null? cell) N ((part offset n) cell)))
                      (format "~s ~s" leaf rows))
        (for* ([height (in-list '(1 2))]
               [in-context (in-list (list (lambda (df) (with-columns df e))
                                          (lambda (df) (filter df missing))
                                          (lambda (df) (select df e))
                                          (lambda (df) (collect (with-columns (lazy df) e)))))])
          (define chunked
            (stack (for/list ([chunk (in-slice height rows)]) (rows->frame leaf chunk))))
          (check-equal? (columns-of (in-context chunked))
                        (columns-of (in-context whole))
                        (format "~s ~a ~s" leaf height rows))))))

  (test-case "is-in and list-contains read the rows of a sliced and of a filtered stack"
    (define df (dataframe ["k" '(1 5 9 2)] ["v" '((1 2) (3) (9) (4 2 2))]))
    (define stacked (stack (list df df df)))
    (for* ([row (in-list (list (list (slice stacked 1 9) '(#f #t #t #t #f #t #t #t #f))
                               (list (filter stacked (> (col "k") 1))
                                     '(#f #t #t #f #t #t #f #t #t))))]
           [e (in-list (run '(list (alias (is-in "k" (col "v")) "v")
                                   (list-contains "v" (col "k")))))])
      (match-define (list rows expected) row)
      (check-equal? (values-of rows e) expected (format "~a" e))))

  (define deep-columns
    (filter-map (match-lambda
                  [(list _ (and dtype (list 'list _)) cells) (dataframe ["v" cells #:dtype dtype])]
                  [_ #f])
                (generated-cases 80 #:seed 413)))

  (define flat-columns (map (match-lambda [(list _ df _) df]) copies))

  (define leaf-columns
    (for/list ([leaf (in-list build-leaves)])
      (dataframe ["v" (list (cons N (vector->list (leaf-pool leaf))) '() N)
                      #:dtype (list 'list leaf)])))

  (define same-everywhere
    (append
     '([(list-eval "v" (element)) "v"]
       [(list-reverse (list-reverse "v")) "v"]
       [(list-first (list-reverse "v")) (list-last "v")]
       [(list-n-unique "v") (list-len (list-unique "v"))]
       [(list-contains "v" polars-null)
        (> (list-len "v") (list-len (list-drop-nulls "v")))
        flat])
     (for/list ([n (in-range 6)])
       `[(concat-list (list-head "v" ,n) (list-slice "v" ,n)) "v"])
     (for/list ([n (in-range 6)])
       `[(list-head "v" ,n) (list-slice "v" 0 ,n)])
     (for/list ([n (in-range 1 6)])
       `[(list-tail "v" ,n) (list-slice "v" (- ,n) ,n)])
     (for/list ([i (in-range -5 5)])
       `[(list-get "v" ,i #:null-on-oob #t) (list-first (list-slice "v" ,i 1))])))

  (for ([row (in-list same-everywhere)])
    (match-define (list form other scope ...) row)
    (test-case (format "~s equals ~s for every leaf, and for lists of lists and of structs"
                       form other)
      (define e (run form))
      (define other-e (run other))
      (for ([df (in-list (if (null? scope) (append leaf-columns deep-columns) flat-columns))])
        (check-equal? (columns-of (select df e))
                      (columns-of (select df other-e))
                      (format "~s" (columns-of df))))))

  (define same-on-leaves
    (append
     `([(list-agg "v" (min (element))) (list-min "v") ,leaves]
       [(list-agg "v" (max (element))) (list-max "v") ,leaves]
       [(list-agg "v" (n-unique (element))) (list-n-unique "v") ,leaves]
       [(list-agg "v" (sum (element))) (list-sum "v") (int64)]
       [(list-get "v" (list-arg-min "v") #:null-on-oob #t) (list-min "v")
        ,(append integers '(string date))]
       [(list-get "v" (list-arg-max "v") #:null-on-oob #t) (list-max "v")
        ,(append integers '(string date))])
     (for*/list ([leaf (in-list leaves)]
                 [item (in-vector (leaf-pool leaf))]
                 [op (in-list '(= > <=))])
       (define predicate `(,op (element) ',item))
       `[(list-filter "v" ,predicate) (list-eval "v" (filter (element) ,predicate)) (,leaf)])))

  (for ([row (in-list same-on-leaves)])
    (match-define (list form other defined) row)
    (test-case (format "~s equals ~s, stacked, sliced and filtered too" form other)
      (define e (run form))
      (define other-e (run other))
      (for ([copy (in-list (of-leaves defined copies))])
        (match-define (list leaf df cells) copy)
        (check-equal? (columns-of (select df e)) (columns-of (select df other-e))
                      (format "~s ~s" leaf cells)))))

  (define (within-a-trillionth? a b)
    (match* (a b)
      [((? flonum?) (? flonum?)) (<= (abs (- a b)) (* 1e-12 (base:max (abs a) (abs b))))]
      [(_ _) (equal? a b)]))

  (for ([row (in-list '([(list-median "v") (median (element))]
                        [(list-std "v") (std (element))]
                        [(list-std "v" #:ddof 0) (std (drop-nulls (element)) #:ddof 0)]
                        [(list-var "v") (var (element))]
                        [(list-var "v" #:ddof 2) (var (element) #:ddof 2)]))])
    (match-define (list form evaluation) row)
    (test-case (format "~s is list-agg of ~s, within 1e-12" form evaluation)
      (define e (run form))
      (define aggregated (list-agg "v" (run evaluation)))
      (for ([copy (in-list (of-leaves integers copies))])
        (match-define (list leaf df cells) copy)
        (define values (values-of df e))
        (define expected (values-of df aggregated))
        (check-equal? (length values) (length expected))
        (for ([value (in-list values)] [other (in-list expected)] [cell (in-list cells)])
          (check within-a-trillionth? value other (format "~s ~s" leaf cell))))))

  (define shapes
    (let ([whole (run '(dataframe [v (list '(3 1) '() polars-null (list polars-null 2))]))])
      (list whole
            (vstack whole whole)
            (slice (vstack whole whole) 1 5)
            (slice whole 0 1)
            (slice whole 1 1)
            (slice whole 2 1)
            (slice whole 0 0)
            (run '(dataframe [v (list polars-null polars-null) #:dtype '(list i64)])))))

  (define smallest (of-present (compose1 first (sorted #f #f))))

  (for ([row (in-list
              `([(lit 5) ,(lambda (_cell) 5)]
                [(cast (lit polars-null) 'i64) ,(lambda (_cell) N)]
                [(~> (when (lit #t)) (then "yes") (otherwise "no")) ,(lambda (_cell) "yes")]
                [(first (lit 5)) ,(lambda (_cell) 5)]
                [(min (element)) ,smallest]))])
    (match-define (list evaluation counterpart) row)
    (test-case (format "list-agg of ~s gives a value per list, and null for a null one" evaluation)
      (define e (list-agg "v" (run evaluation)))
      (for ([df (in-list shapes)])
        (define cells (values-of df "v"))
        (define expected
          (for/list ([cell (in-list cells)]) (if (polars-null? cell) N (counterpart cell))))
        (check-equal? (values-of df e) expected (format "~s" cells))
        (check-equal? (series->list (ref (with-columns df (alias e "w")) "w")) expected
                      (format "~s" cells)))))

  (test-case "a literal in list-agg is the first of it, in every context"
    (for ([context (in-list
                    '((lambda (e) (select main e))
                      (lambda (e) (with-columns main e))
                      (lambda (e) (sort (agg (group-by keyed "g") e) "g"))
                      (lambda (e) (select keyed (over e "g")))
                      (lambda (e) (collect (select (lazy main) e)))))])
      (check-equal? (columns-of (run `(,context (list-agg "v" (lit 5)))))
                    (columns-of (run `(,context (list-agg "v" (first (lit 5))))))
                    (format "~s" context))))

  (test-case "list-diff has one dtype for a column, for none of its rows and for its nulls"
    (for ([row (in-list
                '([(i8 i16 i32 i64 f32 f64) #f]
                  [(u8) (list int16)]
                  [(u16) (list int32)]
                  [(u32 u64) (list int64)]
                  [((decimal 10 2)) (list (decimal 38 2))]
                  [(date) (list (duration microseconds))]))]
          #:do [(match-define (list inners expected) row)]
          [inner (in-list inners)])
      (define df
        (run `(select (dataframe [v (list '(1 2) '() polars-null)]) (cast "v" '(list ,inner)))))
      (for ([rows (in-list (list df (slice df 0 0) (slice df 2 1)))])
        (check-equal? (dtype (ref (select rows (list-diff "v")) "v"))
                      (or expected (dtype (ref df "v")))
                      (format "~s ~s" inner (columns-of rows))))))

  (test-case "list-item of one-element lists is list-first, and one longer list raises"
    (for ([column (in-list list-columns)])
      (match-define (list leaf cells) column)
      (define singletons (append-map (lambda (cell) (if (pair? cell) (map list cell) '())) cells))
      (define df (list-frame leaf (cons N singletons)))
      (check-equal? (columns-of (select df (list-item "v")))
                    (columns-of (select df (list-first "v")))
                    (format "~s ~s" leaf singletons))
      (define pool (vector->list (leaf-pool leaf)))
      (check-exn #rx"^select: .*expected a single value"
                 (lambda ()
                   (select (list-frame leaf (cons (take pool 2) singletons)) (list-item "v")))
                 (format "~s" leaf))))

  (test-case "list-any is the negation of list-all on the negated elements"
    (for* ([ignore-nulls (in-list flags)]
           [copy (in-list (of-leaves '(boolean) copies))])
      (match-define (list _ df _) copy)
      (check-equal?
       (columns-of (select df (run `(list-any "v" #:ignore-nulls ,ignore-nulls))))
       (columns-of
        (select df (run `(not (list-all (list-eval "v" (not (element)))
                                        #:ignore-nulls ,ignore-nulls))))))))

  (define filled-frames
    (for/list ([column (in-list list-columns)])
      (match-define (list leaf cells) column)
      (list leaf (list-frame leaf (filter pair? cells)))))

  (test-case "an elementwise list-eval is explode, the expression, then implode per row"
    (for ([row (in-list
                `([is-null ,leaves]
                  [(lambda (e) (cast e 'str)) ,leaves]
                  [(lambda (e) (+ e 1)) ,integers]
                  [(lambda (e) (* e 2)) ,integers]
                  [(lambda (e) (> e 0)) ,integers]))])
      (match-define (list transform defined) row)
      (for ([filled (in-list (of-leaves defined filled-frames))])
        (match-define (list leaf df) filled)
        (check-equal? (columns-of (select df "i" (run `(list-eval "v" (,transform (element))))))
                      (columns-of (~> df
                                      (explode "v")
                                      (select "i" (run `(,transform (col "v"))))
                                      (group-by "i")
                                      (agg (col "v"))
                                      (sort "i")))
                      (format "~s ~a ~s" transform leaf (columns-of df))))))

  (test-case "the reductions equal a group-by of the exploded rows"
    (define listed
      (run '(list (alias (list-sum "v") "sum") (alias (list-min "v") "min")
                  (alias (list-max "v") "max") (alias (list-n-unique "v") "n"))))
    (for ([filled (in-list (of-leaves '(int8) filled-frames))])
      (match-define (list _ df) filled)
      (check-equal? (columns-of (apply select df "i" listed))
                    (columns-of (~> df
                                    (explode "v")
                                    (group-by "i")
                                    (agg (alias (sum "v") "sum") (alias (min "v") "min")
                                         (alias (max "v") "max") (alias (n-unique "v") "n"))
                                    (sort "i"))))))

  (test-case "list-tail on a plain list is racket/base's, its errors included"
    (for* ([lst (in-list '(() (1) (1 2 3) (1 . 2) (1 2 . 3) ((1) () (2 3))))]
           [k (in-range 5)])
      (define (dropped list-tail)
        (or (message-of (lambda () (list-tail lst k))) (list (list-tail lst k))))
      (check-equal? (dropped list-tail) (dropped base:list-tail) (format "~s ~a" lst k)))
    (check-exn #rx"^list-tail: index too large for list\n  index: 3\n"
               (lambda () (list-tail '(1 2) 3)))
    (check-exn (lambda (e)
                 (and ((contract-violation-of 'list-tail) e)
                      (string-contains? (exn-message e)
                                        "a list needs the number of elements to drop")))
               (lambda () (list-tail '(1 2)))))

  (test-case "polars' list-tail shadows a module language's, and element clashes with a library's"
    (define namespace (make-base-namespace))
    (define (declared-value lang required)
      (define name (gensym 'client))
      (parameterize ([current-namespace namespace])
        (eval `(module ,name ,lang
                 (require ,@required)
                 (provide value)
                 (define value (list-tail '(1 2 3) 1))))
        (dynamic-require `',name 'value)))
    (for ([lang (in-list '(racket racket/base))])
      (check-equal? (declared-value lang '(polars)) '(2 3)))
    (for ([library (in-list '(xml scribble/core))])
      (check-equal? (declared-value 'racket/base `((except-in ,library element) polars)) '(2 3))
      (check-exn #rx"identifier already required.*element"
                 (lambda () (declared-value 'racket/base `(,library polars)))
                 (format "~a" library))))

  (define (check-contract-refusal form expected)
    (match-define (list verb _ ...) form)
    (check-exn (lambda (e)
                 (and ((contract-violation-of verb) e)
                      (contains-all? (exn-message e) (list expected "blaming: top-level"))))
               (lambda () (run form))
               (format "~s" form)))

  (for ([row (in-list list-functions)])
    (match-define (list _ (list verb _ arguments ...) _) row)
    (test-case (format "~a refuses a receiver that is not a column" verb)
      (for ([receiver (in-list (append '((ref main "v") 5 'v main)
                                       (if (eq? verb 'list-tail) '() '('(1 2)))))])
        (check-contract-refusal `(,verb ,receiver ,@arguments) "col-expr/c"))))

  (test-case "a misused argument is the caller's contract violation"
    (for ([row (in-list
                '([(list-get "v" 1.5) "expected: list-index/c"]
                  [(list-get "v" (expt 2 63)) "expected: list-index/c"]
                  [(list-get "v" polars-null) "expected: list-index/c"]
                  [(list-get "v" 0 #:null-on-oob 1) "expected: boolean?"]
                  [(list-head "v" -1) "expected: list-length/c"]
                  [(list-head "v" polars-null) "expected: list-length/c"]
                  [(list-head "v" 1.0) "expected: list-length/c"]
                  [(list-head "v" (expt 2 63)) "expected: list-length/c"]
                  [(list-tail "v" -1) "expected: list-length/c"]
                  [(list-tail "v" polars-null) "expected: list-length/c"]
                  [(list-tail '(1 2) -1) "expected: natural?"]
                  [(list-tail '(1 2) "n") "expected: natural?"]
                  [(list-slice "v" 1.5) "expected: list-index/c"]
                  [(list-slice "v" polars-null) "expected: list-index/c"]
                  [(list-slice "v" 0 -1) "list-length/c"]
                  [(list-slice "v" 0 polars-null) "list-length/c"]
                  [(list-contains "v" '(1)) "expected: list-item/c"]
                  [(list-contains "v" (ref main "i")) "expected: list-item/c"]
                  [(list-contains "v" 3 #:nulls-equal 1) "expected: boolean?"]
                  [(list-any "v" #:ignore-nulls 1) "expected: boolean?"]
                  [(list-all "v" #:ignore-nulls 1) "expected: boolean?"]
                  [(list-sort "v" #:descending 1) "expected: boolean?"]
                  [(list-sort "v" #:nulls-last 1) "expected: boolean?"]
                  [(list-unique "v" #:maintain-order 1) "expected: boolean?"]
                  [(list-join "v" 1) "expected: separator/c"]
                  [(list-join "v" polars-null) "expected: separator/c"]
                  [(list-join "v" "-" #:ignore-nulls 1) "expected: boolean?"]
                  [(list-eval "v" "x") "expected: Expr-ptr?"]
                  [(list-eval "v" (lambda (x) x)) "expected: Expr-ptr?"]
                  [(list-agg "v" "x") "expected: Expr-ptr?"]
                  [(list-filter "v" "x") "expected: Expr-ptr?"]
                  [(list-filter "v" #t) "expected: Expr-ptr?"]
                  [(list-item "v" #:allow-empty 1) "expected: boolean?"]
                  [(list-std "v" #:ddof 256) "expected: (integer-in 0 255)"]
                  [(list-std "v" #:ddof -1) "expected: (integer-in 0 255)"]
                  [(list-var "v" #:ddof 256) "expected: (integer-in 0 255)"]
                  [(list-var "v" #:ddof -1) "expected: (integer-in 0 255)"]
                  [(list-shift "v" 1.5) "expected: list-index/c"]
                  [(list-shift "v" polars-null) "expected: list-index/c"]
                  [(list-diff "v" #:n (expt 2 63)) "expected: (integer-in"]
                  [(list-diff "v" #:null-behavior 'keep)
                   "expected: (or/c (quote ignore) (quote drop))"]))])
      (apply check-contract-refusal row)))

  (test-case "a flat column, an Array column or a missing one raises under the verb that ran the plan"
    (for* ([row (in-list list-functions)]
           [frame (in-list '(flat arrays))])
      (match-define (list _ form reason) row)
      (define text (wrong-dtype-text reason frame))
      (check-refused `(with-columns ,frame ,form) 'with-columns text)
      (check-refused `(filter ,frame (is-null ,form)) 'filter text))
    (for ([row (in-list list-functions)])
      (match-define (list _ (list verb _ arguments ...) _) row)
      (check-refused `(select main (,verb "zz" ,@arguments)) 'select
                     "unable to find column \"zz\""))
    (for ([form (in-list '((list-get "v" "zz") (list-head "v" "zz") (list-tail "v" "zz")
                           (list-slice "v" "zz") (list-slice "v" 0 "zz")
                           (list-contains "v" (col "zz")) (list-shift "v" "zz")))])
      (check-refused `(select main ,form) 'select "unable to find column \"zz\"")))

  (test-case "element raises outside list-eval"
    (for ([row (in-list '([select (select main (element))]
                          [select (select main (+ (col "i") (element)))]
                          [with-columns (with-columns main (element))]
                          [filter (filter main (> (element) 1))]
                          [collect (collect (select (lazy main) (element)))]
                          [agg (agg (group-by keyed "g") (element))]))])
      (match-define (list who form) row)
      (check-refused form who "`element` is not allowed in this context")))

  (test-case "no function changes its frame or its arguments"
    (define (snapshot)
      (for/list ([name (in-list fixture-names)]) (columns-of (run name))))
    (define before (snapshot))
    (for ([row (in-list cases)])
      (match-define (list _ form _ ...) row)
      (message-of (lambda () (run form))))
    (check-equal? (snapshot) before)
    (define arguments (run '(list (col "v") (col "i") (col "n") (lit "-") (* (element) 2))))
    (define printed (map expr->string arguments))
    (define build
      (run '(lambda (v i n separator evaluation)
              (list (list-len v) (list-get v i) (list-first v) (list-head v n) (list-tail v n)
                    (list-slice v i n) (list-contains v i) (list-any v) (list-sort v)
                    (list-unique v) (list-join v separator) (list-eval v evaluation)
                    (list-shift v i) (list-agg v evaluation) (list-filter v evaluation)))))
    (check-equal? (length (apply build arguments)) 15)
    (check-equal? (map expr->string arguments) printed))

  (test-case "element prints as itself, and a list-eval is rooted at its column"
    (define e (run '(element)))
    (check-equal? (expr->string e) "element()")
    (check-equal? (format "~a" e) "element()")
    (define evaluated (list-eval "v" e))
    (check-equal? (meta-root-names evaluated) '("v"))
    (check-equal? (meta-output-name evaluated) "v"))

  (test-case "the functions print nothing on native stderr, a Polars panic included"
    (define-values (status runs _completed _errors)
      (call-each-in-child
       '()
       '((series->list (ref (select (dataframe [v '((2 1) (3))]) (list-sort "v")) "v"))
         (series->list (ref (select (dataframe [v '((2 1) (3))])
                                    (list-eval "v" (* (element) 2)))
                            "v"))
         (series->list
          (ref (select (dataframe [v (list (list polars-null) polars-null) #:dtype '(list null)])
                       (list-agg "v" (min (element))))
               "v"))
         (with-handlers ([exn:fail? (lambda (e) 'raised)])
           (select (dataframe [v '((2000000000)) #:dtype '(list i32)])
                   (list-eval (cast "v" '(list date)) (dt-strftime (element) "%Y")))))))
    (check-equal? (list status runs)
                  '(0 ((((1 2) (3)) "")
                       (((4 2) (6)) "")
                       ((polars-null polars-null) "")
                       (raised ""))))))
