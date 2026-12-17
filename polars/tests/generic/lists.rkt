#lang racket/base

(module+ test
  (require (prefix-in base: (only-in racket/base list-tail))
           (only-in gregor date<?)
           rackunit
           racket/match
           (only-in racket/list
                    append* check-duplicates drop drop-right filter-not last make-list range
                    remove-duplicates take)
           (only-in racket/set list->seteq)
           (only-in racket/string string-join string-contains?)
           (only-in threading ~>)
           (only-in polars
                    * + > = agg alias cast col dataframe element explode expr->string filter
                    group-by implode is-null len list-eval list-tail max meta-output-name
                    meta-root-names min mod n-unique polars-null polars-null? ref select series
                    series->list slice sort sum vstack)
           (only-in polars/tests/generic/frame-table columns-of recorded-columns)
           (only-in polars/tests/generic/list-namespace-table
                    cases fixtures list-functions recorded run)
           (only-in polars/tests/generic/nested-gen build-leaves generated-cases leaf-pool)
           (only-in (submod polars/tests/generic/test-fixtures test) call-each-in-child)
           (only-in polars/tests/test-helpers contains-all? contract-violation-of message-of
                    who-prefix))

  (define N polars-null)

  (define flags '(#t #f))

  (define fixture-names (map car fixtures))

  (define (check-refused form who carried)
    (check-exn (lambda (e)
                 (and (regexp-match? (who-prefix who) (exn-message e))
                      (string-contains? (exn-message e) carried)))
               (lambda () (run form))
               (format "~s" form)))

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

  (define integers '(int8 int32 int64))
  (define leaves (append integers '(boolean string date)))

  (define (flat-leaf-case generated)
    (match generated
      [(list _ (list 'list (? symbol? leaf)) cells) (list leaf cells)]
      [_ #f]))

  (define list-columns
    (filter values
            (map flat-leaf-case
                 (generated-cases 120 #:seed 412 #:leaves leaves #:kinds '(list)))))

  (test-case "the generated columns cover every leaf"
    (check-equal? (list->seteq (map car list-columns)) (list->seteq leaves)))

  (define (list-frame leaf cells)
    (dataframe ["v" cells #:dtype (list 'list leaf)]
               ["i" (range (length cells)) #:dtype 'i64]))

  (define (stacked-sliced-and-filtered leaf cells)
    (define df (list-frame leaf cells))
    (define height (length cells))
    (define twice (append cells cells))
    (list (list df cells)
          (list (vstack df df) twice)
          (list (slice (vstack df df) 1 height) (take (drop twice (min 1 height)) height))
          (list (filter df (= (mod (col "i") 2) 1))
                (for/list ([cell (in-list cells)] [i (in-naturals)] #:when (odd? i)) cell))))

  (define copies
    (for*/list ([column (in-list list-columns)]
                [copy (in-list (apply stacked-sliced-and-filtered column))])
      (cons (car column) copy)))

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

  (define ((wrapped-sum bits) cell)
    (define total (modulo (apply + (present cell)) (expt 2 bits)))
    (if (< total (expt 2 (sub1 bits))) total (- total (expt 2 bits))))

  (define (rounded-mean xs)
    (exact->inexact (/ (apply + xs) (length xs))))

  (define ((at index) cell)
    (define i (if (negative? index) (+ (length cell) index) index))
    (if (< -1 i (length cell)) (list-ref cell i) N))

  (define ((window offset count) cell)
    (define height (length cell))
    (define (clamp i) (max 0 (min i height)))
    (define start (if (negative? offset) (+ height offset) offset))
    (define from (clamp start))
    (define to (if count (clamp (+ start count)) height))
    (take (drop cell from) (max 0 (- to from))))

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
           (list '(list-n-unique "v") (lambda (cell) (length (remove-duplicates cell))) leaves)
           (list '(list-sum "v") (wrapped-sum 64) '(int8 int64))
           (list '(list-sum "v") (wrapped-sum 32) '(int32))
           (list '(list-mean "v") (of-present rounded-mean) '(int8 int32))
           (list '(list-min "v") (of-present (lambda (xs) (car (sort xs before?)))) leaves)
           (list '(list-max "v") (of-present (lambda (xs) (last (sort xs before?)))) leaves)
           (list '(list-first "v") (at 0) leaves)
           (list '(list-last "v") (at -1) leaves)
           (list '(list-head "v") (window 0 5) leaves)
           (list '(list-tail "v") (window -5 5) leaves)
           (list '(list-reverse "v") reverse leaves)
           (list '(list-drop-nulls "v") present leaves)
           (list '(list-unique "v" #:maintain-order #t) remove-duplicates leaves)
           (list '(~> "v" list-unique list-sort)
                 (lambda (cell) ((sorted #f #f) (remove-duplicates cell)))
                 leaves)
           (list '(list-sort (list-sort "v")) (sorted #f #f) leaves))
     (for*/list ([descending (in-list flags)] [nulls-last (in-list flags)])
       (list `(list-sort "v" #:descending ,descending #:nulls-last ,nulls-last)
             (sorted descending nulls-last)
             leaves))
     (append*
      (for/list ([ignore-nulls (in-list flags)])
        (list (list `(list-any "v" #:ignore-nulls ,ignore-nulls) (some ignore-nulls) '(boolean))
              (list `(list-all "v" #:ignore-nulls ,ignore-nulls) (every ignore-nulls) '(boolean))
              (list `(list-join "v" "-" #:ignore-nulls ,ignore-nulls) (joined ignore-nulls)
                    '(string)))))
     (for/list ([i (in-range -5 5)])
       (list `(list-get "v" ,i #:null-on-oob #t) (at i) leaves))
     (for/list ([n (in-range 6)])
       (list `(list-head "v" ,n) (window 0 n) leaves))
     (for/list ([n (in-range 6)])
       (list `(list-tail "v" ,n) (if (zero? n) (window 0 0) (window (- n) n)) leaves))
     (for/list ([offset (in-range -5 6)])
       (list `(list-slice "v" ,offset) (window offset #f) leaves))
     (for*/list ([offset (in-range -5 6)] [count (in-range 4)])
       (list `(list-slice "v" ,offset ,count) (window offset count) leaves))
     (for*/list ([leaf (in-list leaves)]
                 [item (in-list (cons N (vector->list (leaf-pool leaf))))])
       (list `(list-contains "v" ',item) (lambda (cell) (and (member item cell) #t))
             (list leaf)))))

  (for ([row (in-list counterparts)])
    (match-define (list form counterpart defined) row)
    (test-case (format "~s is its Racket counterpart on each list, stacked, sliced and filtered too"
                       form)
      (define e (run form))
      (for ([copy (in-list copies)] #:when (memq (car copy) defined))
        (match-define (list leaf df cells) copy)
        (check-equal? (values-of df e)
                      (for/list ([cell (in-list cells)])
                        (if (polars-null? cell) N (counterpart cell)))
                      (format "~s ~s" leaf cells)))))

  (define deep-columns
    (for/list ([generated (in-list (generated-cases 80 #:seed 413))]
               #:when (eq? (car (cadr generated)) 'list))
      (match-define (list _ dtype cells) generated)
      (dataframe ["v" cells #:dtype dtype])))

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
      (for ([df (in-list (if (null? scope) (append leaf-columns deep-columns) (map cadr copies)))])
        (check-equal? (columns-of (select df e))
                      (columns-of (select df other-e))
                      (format "~s" (columns-of df))))))

  (test-case "list-any is the negation of list-all on the negated elements"
    (for* ([ignore-nulls (in-list flags)]
           [copy (in-list copies)]
           #:when (eq? (car copy) 'boolean))
      (define df (cadr copy))
      (check-equal?
       (columns-of (select df (run `(list-any "v" #:ignore-nulls ,ignore-nulls))))
       (columns-of
        (select df (run `(not (list-all (list-eval "v" (not (element)))
                                        #:ignore-nulls ,ignore-nulls))))))))

  (define filled-frames
    (for*/list ([column (in-list list-columns)]
                [cells (in-value (filter-not (lambda (cell) (or (polars-null? cell) (null? cell)))
                                             (cadr column)))]
                #:when (pair? cells))
      (list (car column) (list-frame (car column) cells))))

  (test-case "an elementwise list-eval is explode, the expression, then implode per row"
    (for* ([row (in-list
                 `([is-null ,leaves]
                   [(lambda (e) (cast e 'str)) ,leaves]
                   [(lambda (e) (+ e 1)) ,integers]
                   [(lambda (e) (* e 2)) ,integers]
                   [(lambda (e) (> e 0)) ,integers]))]
           [filled (in-list filled-frames)]
           #:when (memq (car filled) (cadr row)))
      (match-define (list transform _) row)
      (match-define (list leaf df) filled)
      (check-equal? (columns-of (select df "i" (run `(list-eval "v" (,transform (element))))))
                    (columns-of (~> df
                                    (explode "v")
                                    (select "i" (run `(,transform (col "v"))))
                                    (group-by "i")
                                    (agg (col "v"))
                                    (sort "i")))
                    (format "~s ~a ~s" transform leaf (columns-of df)))))

  (test-case "the reductions equal a group-by of the exploded rows"
    (define listed
      (run '(list (alias (list-sum "v") "sum") (alias (list-min "v") "min")
                  (alias (list-max "v") "max") (alias (list-n-unique "v") "n"))))
    (for ([filled (in-list filled-frames)] #:when (eq? (car filled) 'int8))
      (define df (cadr filled))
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

  (test-case "polars' list-tail shadows a module language's, and element clashes with xml's alone"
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
    (check-equal? (declared-value 'racket/base '((except-in xml element) polars)) '(2 3))
    (check-exn #rx"identifier already required.*element"
               (lambda () (declared-value 'racket/base '(xml polars)))))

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
                  [(list-eval "v" (lambda (x) x)) "expected: Expr-ptr?"]))])
      (apply check-contract-refusal row)))

  (test-case "a flat column, an Array column or a missing one raises under the verb that ran the plan"
    (for* ([row (in-list list-functions)]
           [frame (in-list '(flat arrays))])
      (match-define (list _ form _) row)
      (check-refused `(with-columns ,frame ,form) 'with-columns "")
      (check-refused `(filter ,frame (is-null ,form)) 'filter ""))
    (for ([row (in-list list-functions)])
      (match-define (list _ (list verb _ arguments ...) _) row)
      (check-refused `(select main (,verb "zz" ,@arguments)) 'select
                     "unable to find column \"zz\""))
    (for ([form (in-list '((list-get "v" "zz") (list-head "v" "zz") (list-tail "v" "zz")
                           (list-slice "v" "zz") (list-slice "v" 0 "zz")
                           (list-contains "v" (col "zz"))))])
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
                    (list-unique v) (list-join v separator) (list-eval v evaluation)))))
    (check-equal? (length (apply build arguments)) 12)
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
         (with-handlers ([exn:fail? (lambda (e) 'raised)])
           (select (dataframe [v '((1))])
                   (list-get "v" (- (expt 2 63)) #:null-on-oob #t))))))
    (check-equal? (list status runs)
                  '(0 ((((1 2) (3)) "") (((4 2) (6)) "") (raised ""))))))
