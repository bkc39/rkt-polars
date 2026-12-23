#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (prefix-in base: (only-in racket/base reverse sort))
           (only-in racket/flonum ->fl fl/)
           (only-in racket/list append* check-duplicates filter-map make-list range)
           (only-in racket/random random-ref)
           (only-in racket/set list->seteq)
           (only-in racket/string string-join)
           (only-in polars
                    agg alias col dataframe dataframe? dtype expr->string group-by height list-get
                    list->struct meta-output-name over polars-null polars-null? ref reverse rle
                    rle-id select series series->list series-name series? slice sort str-extract
                    str-extract-groups struct-rename-fields unnest value-counts vstack ~>)
           (only-in polars/tests/generic/frame-table columns-of recorded-columns refusal-checker)
           (only-in polars/tests/generic/struct-results-table cases fixtures recorded run)
           (only-in polars/tests/generic/nested-gen build-leaves generated-cases leaf-pool
                    spell-dtype)
           (only-in (submod polars/tests/generic/test-fixtures test) call-each-in-child)
           (only-in polars/tests/test-helpers apply-keywords contains-all? contract-violation-of
                    raised-by))

  (define N polars-null)

  (define frame-names
    (filter-map (match-lambda [(cons name _) (and (dataframe? (run name)) name)]) fixtures))

  (define check-refused (refusal-checker run))

  (define (lazily form)
    (define (lazy-frames form)
      (match form
        [(? symbol? name) #:when (memq name frame-names) `(lazy ,name)]
        [(list parts ...) (map lazy-frames parts)]
        [_ form]))
    `(collect ,(lazy-frames form)))

  (test-case "the table and Python's record name the same cases, once each"
    (check-false (check-duplicates (map car cases)))
    (check-equal? (list->seteq (map car cases)) (list->seteq (hash-keys recorded))))

  (for ([row (in-list cases)])
    (match-define (list name (and form (list verb _ ...)) carried ...) row)
    (define python (recorded-columns recorded name))
    (define frame-verb? (memq verb '(select with-columns filter sort agg unnest)))
    (test-case (format "~a gives Python's columns, or raises as it does" name)
      (match carried
        ['()
         (check-equal? (columns-of (run form)) python)
         (when frame-verb?
           (check-equal? (columns-of (run (lazily form))) python))]
        [(list text)
         (check-false python)
         (check-refused form verb text)
         (when frame-verb?
           (check-refused (lazily form) 'collect text))]
        [(list text who)
         (check-false python)
         (check-refused form who text)])))

  (define exact-leaves (remove* '(float32 float64) build-leaves))

  (define (flat-frames seed)
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed seed)
      (for*/list ([leaf (in-list exact-leaves)] [_ (in-range 20)])
        (define choices (cons N (vector->list (leaf-pool leaf))))
        (dataframe ["s" (for/list ([_ (in-range (random 13))]) (random-ref choices))
                        #:dtype (spell-dtype leaf)]))))

  (define (nested-frames seed #:kinds [kinds '(list array struct)])
    (for/list ([generated (in-list (generated-cases 60 #:seed seed #:leaves exact-leaves
                                                    #:kinds kinds))])
      (match-define (list spelled _ cells) generated)
      (dataframe ["s" cells #:dtype spelled])))

  (define (copies df)
    (define stacked (vstack df df))
    (list df stacked (slice stacked 1 (height df))))

  (define frames
    (for*/list ([df (in-list (append (flat-frames 420) (nested-frames 421)))]
                [copy (in-list (copies df))])
      copy))

  (define (cells df [name "s"])
    (series->list (ref df name)))

  (define (tally vs)
    (for/fold ([counts (hash)]) ([v (in-list vs)])
      (hash-update counts v add1 0)))

  (define (count-rows frame)
    (match-define (list (list _ _ vs) (list _ _ counts)) (columns-of frame))
    (map cons vs counts))

  (define (counted df . options)
    (define out (unnest (select df (apply-keywords value-counts options "s")) "s"))
    (values out (count-rows out)))

  (define (dtypes-of df)
    (map (match-lambda [(list _ d _) d]) (columns-of df)))

  (define (rows->tally rows)
    (for/hash ([row (in-list rows)]) (values (car row) (cdr row))))

  (define (check-counts df rows message)
    (check-false (check-duplicates (map car rows)) message)
    (check-equal? (rows->tally rows) (tally (cells df)) message)
    (check-equal? (apply + (map cdr rows)) (height df) message))

  (test-case "value-counts gives each distinct value once, with the rows that hold it"
    (for ([df (in-list frames)])
      (define message (format "~s ~s" (dtype (ref df "s")) (cells df)))
      (define-values (out rows) (counted df))
      (check-counts df rows message)
      (check-equal? (dtypes-of out) (list (dtype (ref df "s")) 'uint32) message)))

  (test-case "a normalized count is the count over the height, exactly"
    (for ([df (in-list frames)])
      (define message (format "~s" (cells df)))
      (define-values (_counts rows) (counted df))
      (define-values (out shares) (counted df '(#:normalize . #t)))
      (check-equal? (dtypes-of out) (list (dtype (ref df "s")) 'float64) message)
      (check-equal? (rows->tally shares)
                    (for/hash ([(v n) (in-hash (rows->tally rows))])
                      (values v (fl/ (->fl n) (->fl (height df)))))
                    message)))

  (test-case "#:sort puts the counts in non-increasing order, and #:parallel changes no row"
    (for ([df (in-list frames)])
      (define message (format "~s" (cells df)))
      (for ([options (in-list '(((#:sort . #t)) ((#:parallel . #t))
                                ((#:sort . #t) (#:parallel . #t))))])
        (define-values (_out rows) (apply counted df options))
        (check-counts df rows message)
        (when (assq '#:sort options)
          (define counts (map cdr rows))
          (check-equal? counts (base:sort counts >) message)))))

  (test-case "the struct is named for its input, its fields for the input and #:name"
    (define df (dataframe [s '(1 1 2)]))
    (for* ([e (in-list (list "s" (alias (col "s") "t") (reverse (col "s"))))]
           [row (in-list '([#f #f "count"] [#f #t "proportion"] ["" #f "count"]
                           ["" #t "proportion"] ["n" #f "n"] ["n" #t "n"]))])
      (match-define (list name normalize field) row)
      (define out (meta-output-name (if (string? e) (col e) e)))
      (check-equal? (dtype (ref (select df (value-counts e #:name name #:normalize normalize)) out))
                    `(struct (,out int64) (,field ,(if normalize 'float64 'uint32)))
                    (format "~s ~s ~s" e name normalize))))

  (test-case "value-counts of a series is its frame's counts, unnested"
    (for ([df (in-list frames)])
      (define s (ref df "s"))
      (for ([options (in-list '(() ((#:sort . #t)) ((#:normalize . #t) (#:name . "p"))))])
        (define got (apply-keywords value-counts options s))
        (define want (~> (dataframe s)
                         (select (apply-keywords value-counts options (series-name s)))
                         (unnest (series-name s))))
        (check-pred dataframe? got)
        (check-equal? (map car (columns-of got)) (map car (columns-of want)))
        (check-equal? (rows->tally (count-rows got)) (rows->tally (count-rows want))
                      (format "~s ~s" options (cells df))))))

  (define (keyed-frames seed)
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed seed)
      (for/list ([_ (in-range 40)])
        (define n (random 13))
        (dataframe [g (for/list ([_ (in-range n)]) (random 3))]
                   [x (for/list ([_ (in-range n)]) (random-ref (list N 0 1 2)))
                      #:dtype 'i64]))))

  (define (group-values df key)
    (for/list ([g (in-list (cells df "g"))] [x (in-list (cells df "x"))] #:when (equal? g key))
      x))

  (test-case "in agg each group counts its own values"
    (for ([df (in-list (keyed-frames 422))])
      (define out (sort (agg (group-by df "g") (value-counts "x")) "g"))
      (for ([key (in-list (cells out "g"))] [counts (in-list (cells out "x"))])
        (check-equal? (for/hash ([h (in-list counts)]) (values (hash-ref h "x") (hash-ref h "count")))
                      (tally (group-values df key))
                      (format "~s ~s" key (cells df "x"))))))

  (define (runs-of vs)
    (match vs
      ['() '()]
      [(cons v more)
       (match (runs-of more)
         [(cons (cons (== v) n) rest) (cons (cons v (add1 n)) rest)]
         [rest (cons (cons v 1) rest)])]))

  (define (rle-rows df)
    (for/list ([h (in-list (cells (select df (rle "s"))))])
      (cons (hash-ref h "value") (hash-ref h "len"))))

  (test-case "rle's runs expand back to the column, and rle-id numbers them"
    (for ([df (in-list frames)])
      (define vs (cells df))
      (define message (format "~s" vs))
      (define rows (rle-rows df))
      (check-equal? rows (runs-of vs) message)
      (check-equal? (append* (map (match-lambda [(cons v n) (make-list n v)]) rows)) vs message)
      (check-equal? (dtype (ref (select df (rle "s")) "s"))
                    `(struct ("len" uint32) ("value" ,(dtype (ref df "s"))))
                    message)
      (define ids (select df (rle-id "s")))
      (check-equal? (columns-of ids)
                    `(("s" uint32 ,(append* (for/list ([row (in-list rows)] [k (in-naturals)])
                                              (make-list (cdr row) k)))))
                    message)))

  (test-case "a run spans the chunks of a stacked frame, and a slice starts at its offset"
    (for ([df (in-list (append (flat-frames 423) (nested-frames 424)))])
      (define stacked (vstack df df))
      (for ([copy (in-list (list stacked (slice stacked 1 (height df))))])
        (define rebuilt (dataframe ["s" (cells copy) #:dtype (dtype (ref copy "s"))]))
        (for ([spec (in-list (list (rle "s") (rle-id "s")))])
          (check-equal? (columns-of (select copy spec)) (columns-of (select rebuilt spec))
                        (format "~s" (cells copy)))))))

  (test-case "rle-id under over numbers the runs within each group"
    (for ([df (in-list (keyed-frames 425))])
      (define got (cells (select df (over (rle-id "x") "g")) "x"))
      (define want
        (for/list ([g (in-list (cells df "g"))] [i (in-naturals)])
          (define earlier
            (for/list ([h (in-list (cells df "g"))]
                       [x (in-list (cells df "x"))]
                       [_ (in-range (add1 i))]
                       #:when (equal? h g))
              x))
          (sub1 (length (runs-of earlier)))))
      (check-equal? got want (format "~s ~s" (cells df "g") (cells df "x")))))

  (test-case "rle and rle-id of a series are its frame's, named as the series"
    (for ([df (in-list frames)])
      (define s (ref df "s"))
      (for ([f (in-list (list rle rle-id))])
        (define got (f s))
        (check-pred series? got)
        (define name (series-name s))
        (check-equal? (columns-of got)
                      (columns-of (~> (dataframe s) (select (f name)) (ref name)))))))

  (test-case "a series named as a pattern is read as its name"
    (define named (series '(1 1 2) #:name "^a.*$"))
    (define plain (series '(1 1 2) #:name "a"))
    (for ([f (in-list (list rle rle-id))])
      (match-define (list (list "a" d vs)) (columns-of (f plain)))
      (check-equal? (columns-of (f named)) `(("^a.*$" ,d ,vs)) (format "~s" f))))

  (define (group-pattern kinds)
    (string-join (for/list ([kind (in-list kinds)] [k (in-naturals 1)])
                   (if kind (format "(?<g~a>[ab]+)" k) "([ab]*)"))
                 "-"))

  (define (patterns seed)
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed seed)
      (for/list ([_ (in-range 40)])
        (for/list ([_ (in-range (random 5))]) (zero? (random 2))))))

  (define (words seed)
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed seed)
      (dataframe [s (for/list ([_ (in-range 30)])
                      (if (zero? (random 6))
                          N
                          (list->string (for/list ([_ (in-range (random 7))])
                                          (random-ref (string->list "ab-c"))))))
                    #:dtype 'str])))

  (define (group-names kinds)
    (for/list ([kind (in-list kinds)] [k (in-naturals 1)])
      (if kind (format "g~a" k) (number->string k))))

  (define (expected-groups pattern names text)
    (define racket-pattern (pregexp (regexp-replace* #rx"[(][?]<g[0-9]+>" pattern "(")))
    (cond
      [(polars-null? text) N]
      [else
       (define groups (match (regexp-match racket-pattern text)
                        [#f (map (lambda (_) #f) names)]
                        [(cons _ groups) groups]))
       (for/hash ([name (in-list names)] [group (in-list groups)])
         (values name (or group N)))]))

  (test-case "str-extract-groups names each group and takes the first match's groups"
    (define df (words 426))
    (for ([kinds (in-list (patterns 427))])
      (define pattern (group-pattern kinds))
      (define names (group-names kinds))
      (define out (select df (str-extract-groups "s" pattern)))
      (check-equal? (dtype (ref out "s")) (cons 'struct (map (lambda (n) (list n 'string)) names))
                    pattern)
      (check-equal? (cells out)
                    (for/list ([text (in-list (cells df))])
                      (if (null? names) (hash) (expected-groups pattern names text)))
                    pattern)
      (for ([name (in-list names)] [k (in-naturals 1)])
        (check-equal? (cells (unnest out "s") name)
                      (cells (select df (str-extract "s" pattern #:group-index k)))
                      (format "~a ~a" pattern k)))))

  (test-case "an invalid pattern raises at the call, before any frame"
    (for ([row (in-list '(["(" "regex parse error"]
                          ["(?<a>x)(?<a>y)" "regex parse error"]
                          ["(?=a)" "regex parse error"]
                          ["(a{100000}){100000}" "exceeds size limit"]))])
      (match-define (list pattern text) row)
      (check-exn (raised-by 'str-extract-groups text)
                 (lambda () (str-extract-groups "s" pattern))
                 pattern)))

  (define list-frames
    (for*/list ([df (in-list (nested-frames 428 #:kinds '(list)))]
                #:when (match (dtype (ref df "s")) [(list 'list _) #t] [_ #f])
                [copy (in-list (copies df))])
      copy))

  (define name-pool '("a" "b" "first name" "λ" "" "a\u0000b"))

  (define (field-names-of seed)
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed seed)
      (for/list ([_ (in-range 6)])
        (for/fold ([names '()]) ([_ (in-range (random 5))])
          (define name (random-ref name-pool))
          (if (member name names) names (append names (list name)))))))

  (define (element-at cell i)
    (cond
      [(polars-null? cell) N]
      [(< i (length cell)) (list-ref cell i)]
      [else N]))

  (test-case "field i of list->struct is element i of each list, null when it is short"
    (for* ([df (in-list list-frames)] [names (in-list (field-names-of 429))])
      (match-define (list 'list inner) (dtype (ref df "s")))
      (define message (format "~s ~s" names (cells df)))
      (define out (select df (list->struct "s" #:fields names)))
      (check-equal? (dtype (ref out "s")) (cons 'struct (map (lambda (n) (list n inner)) names))
                    message)
      (check-equal? (cells out)
                    (for/list ([cell (in-list (cells df))])
                      (for/hash ([name (in-list names)] [i (in-naturals)])
                        (values name (element-at cell i))))
                    message)
      (for ([(name i) (in-indexed names)])
        (check-equal? (map (lambda (h) (hash-ref h name)) (cells out))
                      (cells (select df (list-get "s" i #:null-on-oob #t)))
                      message))))

  (test-case "#:upper-bound names fields field_i, a procedure names them as called"
    (for* ([df (in-list list-frames)] [n (in-range 4)])
      (define (fields-of spec) (columns-of (select df spec)))
      (check-equal? (fields-of (list->struct "s" #:upper-bound n))
                    (fields-of (list->struct "s" #:fields (build-list n (lambda (i)
                                                                         (format "field_~a" i))))))
      (define calls '())
      (define (namer i)
        (set! calls (cons i calls))
        (format "f~a" i))
      (define e (list->struct "s" #:fields namer #:upper-bound n))
      (check-equal? (base:reverse calls) (range n))
      (check-equal? (fields-of e) (fields-of (list->struct "s" #:fields (map namer (range n)))))))

  (test-case "a rename after list->struct is list->struct with the new names"
    (for ([df (in-list list-frames)])
      (define a '("x" "y"))
      (define b '("p" "q"))
      (check-equal? (columns-of (select df (struct-rename-fields (list->struct "s" #:fields a) b)))
                    (columns-of (select df (list->struct "s" #:fields b))))))

  (define (check-contract-refusal form expected)
    (match-define (list who _ ...) form)
    (check-exn (lambda (e)
                 (and ((contract-violation-of who) e)
                      (contains-all? (exn-message e) (list expected "blaming: top-level"))))
               (lambda () (run form))
               (format "~s" form)))

  (test-case "a misused argument is the caller's contract violation"
    (for ([row (in-list
                '([(value-counts 5) "(or/c series? col-expr/c)"]
                  [(value-counts colors) "(or/c series? col-expr/c)"]
                  [(value-counts (lazy colors)) "(or/c series? col-expr/c)"]
                  [(value-counts "c" #:sort 1) "boolean?"]
                  [(value-counts "c" #:parallel 'yes) "boolean?"]
                  [(value-counts "c" #:normalize "t") "boolean?"]
                  [(value-counts "c" #:name 'n) "(or/c #f string?)"]
                  [(rle 'x) "(or/c series? col-expr/c)"]
                  [(rle-id 5) "(or/c series? col-expr/c)"]
                  [(rle (lazy ints)) "(or/c series? col-expr/c)"]
                  [(str-extract-groups 5 "(a)") "col-expr/c"]
                  [(str-extract-groups (lazy votes) "(a)") "(or/c series? col-expr/c)"]
                  [(str-extract-groups "url" #rx"(a)") "string?"]
                  [(str-extract-groups "url" (col "p")) "string?"]
                  [(list->struct "n") "needs #:fields as a list of names, or #:upper-bound"]
                  [(list->struct "n" #:fields (lambda (i) "x"))
                   "needs #:fields as a list of names, or #:upper-bound"]
                  [(list->struct "n" #:fields '("a") #:upper-bound 2) "takes no #:upper-bound"]
                  [(list->struct "n" #:fields '("a" "a")) "field-names/c"]
                  [(list->struct "n" #:fields "ab") "field-names/c"]
                  [(list->struct "n" #:fields '(a)) "field-names/c"]
                  [(list->struct "n" #:upper-bound -1) "field-count/c"]
                  [(list->struct "n" #:upper-bound 1.0) "field-count/c"]
                  [(list->struct "n" #:upper-bound 1025) "field-count/c"]
                  [(list->struct "n" #:fields number->string #:upper-bound 1025) "field-count/c"]
                  [(list->struct "n" #:fields (lambda () "a") #:upper-bound 1) "1"]
                  [(list->struct "n" #:fields (lambda (i) i) #:upper-bound 2) "string?"]
                  [(list->struct (lazy ns) #:fields '("a")) "(or/c series? col-expr/c)"]
                  [(list->struct 5 #:fields '("a")) "col-expr/c"]))])
      (apply check-contract-refusal row)))

  (test-case "the five print as Polars prints them, named for their input"
    (for ([row (in-list
                '([(value-counts "c" #:sort #t #:normalize #t #:name "p" #:parallel #t)
                   "col(\"c\").value_counts()" "c"]
                  [(rle "x") "col(\"x\").rle()" "x"]
                  [(rle-id "x") "col(\"x\").rle_id()" "x"]
                  [(str-extract-groups "s" "(a)") "col(\"s\").str.extract_groups()" "s"]
                  [(list->struct "n" #:fields '("a")) "col(\"n\").list.to_struct()" "n"]))])
      (match-define (list form printed output) row)
      (define e (run form))
      (check-equal? (expr->string e) printed (format "~s" form))
      (check-equal? (meta-output-name e) output (format "~s" form))))

  (test-case "no function changes the expression it is given"
    (define e (col "x"))
    (define before (expr->string e))
    (for ([f (in-list (list value-counts rle rle-id
                            (lambda (e) (str-extract-groups e "(a)"))
                            (lambda (e) (list->struct e #:upper-bound 2))))])
      (f e)
      (check-equal? (expr->string e) before)))

  (test-case "the functions print nothing on native stderr, a refused pattern included"
    (define-values (status runs _completed _errors)
      (call-each-in-child
       '()
       '((series->list (ref (select (dataframe [c '("a" "b" "a")]) (value-counts "c" #:sort #t))
                            "c"))
         (with-handlers ([exn:fail? (lambda (e) 'raised)])
           (str-extract-groups "s" "("))
         (series->list (ref (select (dataframe [n (list '(1 2) '(3))])
                                    (list->struct "n" #:fields '("a")))
                            "n")))))
    (check-equal? (list status runs)
                  `(0 (((,(hash "c" "a" "count" 2) ,(hash "c" "b" "count" 1)) "")
                       (raised "")
                       ((,(hash "a" 1) ,(hash "a" 3)) "")))))

  (test-case "racket binds none of the five names"
    (define exported
      (parameterize ([current-namespace (make-base-namespace)])
        (module-declared? 'racket #t)
        (define-values (variables syntaxes) (module->exports 'racket))
        (for*/list ([phase+names (in-list (append variables syntaxes))]
                    #:when (eqv? (car phase+names) 0)
                    [entry (in-list (cdr phase+names))])
          (car entry))))
    (check-not-false (memq 'first exported))
    (check-equal? (filter (lambda (name) (memq name exported))
                          '(value-counts rle rle-id str-extract-groups list->struct))
                  '())))
