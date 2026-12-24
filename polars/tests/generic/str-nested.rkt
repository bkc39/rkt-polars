#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in json jsexpr->string)
           (only-in racket/format ~a)
           (only-in racket/list check-duplicates drop filter-map shuffle)
           (only-in racket/random random-ref)
           (only-in racket/set list->seteq)
           (only-in racket/string string-join)
           (only-in polars
                    alias arr->list as-struct cast col collect dataframe dataframe? dtype
                    expr->string height lazy list-get list-join list-len lit meta-output-name
                    polars-null polars-null? ref select series->list str-count-matches
                    str-json-decode str-split str-split-exact str-splitn str-strip-prefix
                    str-strip-suffix struct-field struct-json-encode ~>)
           (only-in polars/private/dtype-spelling normalize-dtype)
           (only-in polars/private/dtype-text map-dtype-elements)
           (only-in polars/private/expr-core expr-drop expr-drop-count)
           (only-in (submod polars/private/expr-str internal)
                    expr-str-json-decode/who expr-str-split-exact/who expr-str-split/who
                    expr-str-splitn/who)
           (only-in polars/tests/generic/frame-table
                    columns-of contract-refusal-checker recorded-columns refusal-checker)
           (only-in polars/tests/generic/str-nested-table cases deviations fixtures recorded run)
           (only-in polars/tests/generic/nested-gen build-leaves generated-cases)
           (only-in polars/tests/test-helpers arity-refused-by drops-once raised-by))

  (define N polars-null)

  (define frame-names
    (filter-map (match-lambda [(cons name _) (and (dataframe? (run name)) name)]) fixtures))

  (define check-refused (refusal-checker run))

  (define check-contract-refused (contract-refusal-checker run))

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
    (define wrong (match (assq name deviations) [(list _ columns) columns] [#f #f]))
    (test-case (format "~a gives Python's columns, or raises as it does" name)
      (match carried
        ['()
         (check-equal? (columns-of (run form)) python)
         (check-equal? (columns-of (run (lazily form))) python)]
        [(list text)
         (check-equal? python wrong)
         (check-refused form verb text)
         (check-refused (lazily form) 'collect text)]
        [(list text who)
         (check-equal? python wrong)
         (check-refused form who text)])))

  (define pieces '("a" "b" " " "-" "é" "\u0000"))

  (define separators '(" " "-" "--" "é" "a"))

  (define (random-text)
    (apply string-append (for/list ([_ (in-range (random 9))]) (random-ref pieces))))

  (define (json-text v)
    (if (polars-null? v) N (jsexpr->string v)))

  (define-values (sample-frames sample-separators sample-counts)
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed 414)
      (for/lists (frames seps counts) ([_ (in-range 200)])
        (define texts
          (for/list ([_ (in-range (random 7))]) (if (zero? (random 6)) N (random-text))))
        (values (dataframe [s texts #:dtype 'str] [j (map json-text texts) #:dtype 'str])
                (random-ref separators)
                (random 5)))))

  (define (random-cells count)
    (for/list ([_ (in-range count)]) (if (zero? (random 5)) N (- (random 9) 4))))

  (define (cells->json row)
    (format "[~a]" (string-join (for/list ([v (in-list row)]) (if (polars-null? v) "null" (~a v)))
                                ",")))

  (define samples (in-parallel sample-frames sample-separators sample-counts))

  (define (cells df [name "s"])
    (series->list (ref df name)))

  (define (column-of df e)
    (cells (select df e) (meta-output-name e)))

  (define (literal-parts s sep)
    (regexp-split (regexp (regexp-quote sep)) s))

  (define (inclusive-parts s sep)
    (match-define (list leading ... final) (literal-parts s sep))
    (append (for/list ([part (in-list leading)]) (string-append part sep))
            (if (equal? final "") '() (list final))))

  (define (per-row texts f)
    (for/list ([s (in-list texts)]) (if (polars-null? s) N (f s))))

  (define (null-fields? v)
    (and (hash? v) (andmap polars-null? (hash-values v))))

  (define (field-names n)
    (for/list ([i (in-range n)]) (format "field_~a" i)))

  (test-case "L1: a row per input row, eager or lazy; a null row is a null list or null fields"
    (for* ([(df sep n) samples]
           [row (in-list (list (list (str-split "s" sep) polars-null?)
                               (list (str-split-exact "s" sep n) null-fields?)
                               (list (str-splitn "s" sep n) null-fields?)
                               (list (str-json-decode "j" 'str) polars-null?)))])
      (match-define (list e null-row?) row)
      (define message (format "~a ~s" (expr->string e) (cells df)))
      (define eager (select df e))
      (check-equal? (height eager) (height df) message)
      (check-equal? (columns-of (collect (select (lazy df) e))) (columns-of eager) message)
      (for ([in (in-list (cells df))] [out (in-list (cells eager (meta-output-name e)))]
            #:when (polars-null? in))
        (check-true (null-row? out) message))))

  (test-case "L2: a literal split is Racket's regexp-split on the quoted separator"
    (for ([(df sep _) samples])
      (check-equal? (column-of df (str-split "s" sep))
                    (per-row (cells df) (lambda (s) (literal-parts s sep)))
                    (format "~s ~s" sep (cells df)))))

  (test-case "L3: the empty separator gives the characters, inclusive or not"
    (for ([df (in-list sample-frames)])
      (define expected (per-row (cells df) (lambda (s) (map string (string->list s)))))
      (check-equal? (column-of df (str-split "s" "")) expected)
      (check-equal? (column-of df (str-split "s" "" #:inclusive #t)) expected)))

  (test-case "L4: an inclusive part keeps the separator that ends it, and joins back to the row"
    (for ([(df sep _) samples])
      (define parts (column-of df (str-split "s" sep #:inclusive #t)))
      (check-equal? parts (per-row (cells df) (lambda (s) (inclusive-parts s sep))))
      (check-equal? (per-row parts (lambda (ps) (apply string-append ps)))
                    (cells df))))

  (test-case "L5: list-join with the separator undoes the split"
    (for ([(df sep _) samples])
      (check-equal? (column-of df (~> "s" (str-split sep) (list-join sep))) (cells df))))

  (test-case "L6: a row splits into one more part than the separator's matches"
    (for ([(df sep _) samples])
      (for ([len (in-list (column-of df (list-len (str-split "s" sep))))]
            [matches (in-list (column-of df (str-count-matches "s" sep #:literal #t)))]
            #:unless (polars-null? len))
        (check-equal? len (add1 matches)))))

  (test-case "L7: a regex without metacharacters splits as the literal does"
    (for ([(df sep _) samples])
      (check-equal? (column-of df (str-split "s" sep #:literal #f))
                    (column-of df (str-split "s" sep)))
      (for ([s (in-list (cells df))]
            [regex (in-list (column-of df (str-split "s" sep #:literal #f #:inclusive #t)))]
            [literal (in-list (column-of df (str-split "s" sep #:inclusive #t)))]
            #:unless (equal? s ""))
        (check-equal? regex literal (format "~s ~s" sep s)))))

  (test-case "L8: field i of str-split-exact is part i of str-split, null past the parts"
    (for* ([(df sep n) samples] [inclusive (in-list '(#f #t))])
      (define fields (column-of df (str-split-exact "s" sep n #:inclusive inclusive)))
      (for ([i (in-range (add1 n))])
        (check-equal? (for/list ([v (in-list fields)]) (hash-ref v (format "field_~a" i)))
                      (column-of df (list-get (str-split "s" sep #:inclusive inclusive) i
                                              #:null-on-oob #t))
                      (format "~s ~a ~a ~s" sep n i (cells df))))))

  (define (splitn-row s sep n)
    (define parts (literal-parts s sep))
    (for/hash ([i (in-range n)])
      (values (format "field_~a" i)
              (cond
                [(>= i (length parts)) N]
                [(= i (sub1 n)) (string-join (drop parts i) sep)]
                [else (list-ref parts i)]))))

  (test-case "L9: str-splitn keeps the rest of the row in its last field"
    (for ([(df sep n) samples])
      (define m (add1 n))
      (check-equal? (column-of df (str-splitn "s" sep m))
                    (for/list ([s (in-list (cells df))])
                      (if (polars-null? s)
                          (for/hash ([name (in-list (field-names m))]) (values name N))
                          (splitn-row s sep m)))
                    (format "~s ~a ~s" sep m (cells df)))))

  (test-case "L10: the fields are field_0, field_1, ..., n+1 of them for exact and n for splitn"
    (for ([(df sep n) samples])
      (define (dtype-of e) (dtype (ref (select df e) "s")))
      (define (string-fields count)
        (cons 'struct (for/list ([name (in-list (field-names count))]) (list name 'string))))
      (check-equal? (dtype-of (str-split-exact "s" sep n)) (string-fields (add1 n)))
      (check-equal? (dtype-of (str-splitn "s" sep n)) (string-fields n))))

  (define json-cases
    (generated-cases 120 #:seed 414 #:leaves '(int64 float64 boolean string)
                     #:kinds '(list array struct) #:finite? #t))

  (define (holds-array? d)
    (match d
      [(cons 'array _) #t]
      [(? list?) (ormap holds-array? d)]
      [_ #f]))

  (define array-cases (filter (match-lambda [(list spelled _ _) (holds-array? spelled)]) json-cases))

  (test-case "L11: struct-json-encode and str-json-decode give back the column and its dtype"
    (for ([generated (in-list json-cases)])
      (match-define (list spelled canonical rows) generated)
      (define df (dataframe [x rows #:dtype spelled]))
      (define back
        (select df (~> (as-struct "x")
                       struct-json-encode
                       (str-json-decode (list 'struct (list "x" spelled)))
                       (struct-field "x"))))
      (check-equal? (columns-of back) (columns-of df) (format "~s ~s" spelled rows))
      (check-equal? (dtype (ref back "x")) canonical)))

  (define (zone-of d)
    (match d
      [(list 'datetime _ (? string? zone)) zone]
      [(? list?) (ormap zone-of d)]
      [_ #f]))

  (define dtype-cases
    (generated-cases 120 #:seed 415
                     #:leaves (list* '(datetime milliseconds "UTC") '(decimal 10 2) '(decimal 38 0)
                                     build-leaves)
                     #:kinds '(list array struct) #:rows 0))

  (test-case "L12: the dtype is the normalized one on an empty and an all-null column"
    (check-equal? (list->seteq (map (match-lambda [(list _ canonical _) (zone-of canonical)])
                                    dtype-cases))
                  (list->seteq (list #f "UTC" "Europe/London")))
    (for ([generated (in-list dtype-cases)])
      (match-define (list spelled canonical _) generated)
      (check-equal? (normalize-dtype spelled) canonical)
      (match (zone-of canonical)
        [(or #f "UTC")
         (for ([texts (in-list (list '() (list N N)))])
           (define df (dataframe [j texts #:dtype 'str]))
           (check-equal? (dtype (ref (select df (str-json-decode "j" spelled)) "j")) canonical
                         (format "~s ~s" spelled texts)))]
        [_ (check-contract-refused `(str-json-decode "j" ',spelled) "json-decode-dtype/c")])))

  (define (arrays-as-lists d)
    (match d
      [(list 'array element _) (list 'list (arrays-as-lists element))]
      [_ (map-dtype-elements arrays-as-lists d)]))

  (test-case "A1: a dtype with arrays decodes as the one with lists, cast; A4: and to the column"
    (check-equal? (list->seteq (map caar array-cases)) (list->seteq '(list array struct)))
    (for ([generated (in-list array-cases)])
      (match-define (list spelled canonical rows) generated)
      (define message (format "~s ~s" spelled rows))
      (define df (dataframe [x rows #:dtype spelled]))
      (define texts
        (select df (~> (as-struct "x")
                       struct-json-encode
                       (str-strip-prefix "{\"x\":")
                       (str-strip-suffix "}")
                       (alias "x"))))
      (define decoded (select texts (str-json-decode "x" spelled)))
      (check-equal? (columns-of decoded) (columns-of df) message)
      (check-equal? (columns-of (select texts (~> "x"
                                                  (str-json-decode (arrays-as-lists spelled))
                                                  (cast spelled))))
                    (columns-of decoded)
                    message)
      (check-equal? (dtype (ref decoded "x")) canonical message)))

  (define width-samples
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed 446)
      (for/list ([_ (in-range 200)])
        (define width (random 4))
        (define misfits (random-ref '(0 0 1 3)))
        (define rows
          (shuffle
           (append (for/list ([_ (in-range (random 7))])
                     (if (zero? (random 4)) N (random-cells width)))
                   (for/list ([_ (in-range misfits)])
                     (random-cells (random-ref (remv width '(0 1 2 3 4))))))))
        (list width (zero? misfits) rows))))

  (test-case "A3: an array is the list whose every row has the width; any other row raises"
    (for ([sample (in-list width-samples)])
      (match-define (list width fits? rows) sample)
      (define texts (for/list ([row (in-list rows)]) (if (polars-null? row) N (cells->json row))))
      (define df (dataframe [j texts #:dtype 'str]))
      (define arrays (str-json-decode "j" (list 'array 'i64 width)))
      (define message (format "~a ~s" width texts))
      (cond
        [fits?
         (define lists (columns-of (select df (str-json-decode "j" '(list i64)))))
         (check-equal? lists (list (list "j" '(list int64) rows)) message)
         (check-equal? (columns-of (select df (arr->list arrays))) lists message)
         (check-equal? (columns-of (collect (select (lazy df) (arr->list arrays)))) lists message)]
        [else
         (define text (format "not all elements have the specified width ~a" width))
         (check-exn (raised-by 'select text) (lambda () (select df arrays)) message)
         (check-exn (raised-by 'collect text) (lambda () (collect (select (lazy df) arrays)))
                    message)])))

  (test-case "L13: a misused argument is the caller's contract violation, before any plan"
    (for ([row (in-list
                '([(str-split "s" 1) "(or/c string? Expr-ptr?)"]
                  [(str-split "s" 's) "(or/c string? Expr-ptr?)"]
                  [(str-split "s" polars-null) "(or/c string? Expr-ptr?)"]
                  [(str-split (ref words "s") " ") "col-expr/c"]
                  [(str-split 5 " ") "col-expr/c"]
                  [(str-split "s" " " #:inclusive 1) "boolean?"]
                  [(str-split "s" " " #:strict #f) "#:strict applies to a regular expression"]
                  [(str-split "s" " " #:literal #t #:strict #t)
                   "#:strict applies to a regular expression"]
                  [(str-split-exact "s" " " -1) "field-count/c"]
                  [(str-split-exact "s" " " 1.5) "field-count/c"]
                  [(str-split-exact "s" " " 1025) "field-count/c"]
                  [(str-split-exact "s" 1 1) "(or/c string? Expr-ptr?)"]
                  [(str-split-exact "s" " " 1 #:inclusive 'yes) "boolean?"]
                  [(str-split-exact (ref words "s") " " 1) "col-expr/c"]
                  [(str-splitn "s" " " -1) "field-count/c"]
                  [(str-splitn "s" " " 1.5) "field-count/c"]
                  [(str-splitn "s" " " 1025) "field-count/c"]
                  [(str-splitn "s" #\space 1) "(or/c string? Expr-ptr?)"]
                  [(str-json-decode "j" 'binary) "json-decode-dtype/c"]
                  [(str-json-decode "j" '(list binary)) "json-decode-dtype/c"]
                  [(str-json-decode "j" '(array binary 2)) "json-decode-dtype/c"]
                  [(str-json-decode "j" '(struct [a binary])) "json-decode-dtype/c"]
                  [(str-json-decode "j" '(array i64 -1)) "json-decode-dtype/c"]
                  [(str-json-decode "j" '(decimal 5 6)) "json-decode-dtype/c"]
                  [(str-json-decode "j" '(list decimal)) "json-decode-dtype/c"]
                  [(str-json-decode "j" 5) "json-decode-dtype/c"]
                  [(str-json-decode "j" '(array (datetime microseconds "Europe/London") 2))
                   "json-decode-dtype/c"]
                  [(str-json-decode "j" 'bogus) "json-decode-dtype/c"]
                  [(str-json-decode "j" '(datetime microseconds "Europe/London"))
                   "json-decode-dtype/c"]
                  [(str-json-decode "j" '(list (datetime milliseconds "Etc/UTC")))
                   "json-decode-dtype/c"]
                  [(str-json-decode "j" '(struct [t (datetime nanoseconds "GMT")]))
                   "json-decode-dtype/c"]
                  [(str-json-decode (ref objs "j") 'i64) "col-expr/c"]))])
      (apply check-contract-refused row))
    (check-exn (arity-refused-by 'str-json-decode) (lambda () (run '(str-json-decode "j")))))

  (test-case "L14: a refusal at run time names the verb that ran the plan"
    (for ([row (in-list
                '([(select words (str-split "s" "(" #:literal #f)) "invalid regex pattern"]
                  [(select nums (str-split "s" " ")) "expected `String`, got `i64`"]
                  [(select nums (str-split-exact "s" " " 1)) "expected `String`, got `i64`"]
                  [(select nums (str-splitn "s" " " 1)) "expected `String`, got `i64`"]
                  [(select nums (str-json-decode "s" 'i64)) "expected `String`, got `i64`"]
                  [(select cat-words (str-split "s" " ")) "expected `String`, got `cat`"]
                  [(select cat-words (str-split-exact "s" " " 1)) "expected `String`, got `cat`"]
                  [(select cat-words (str-splitn "s" " " 1)) "expected `String`, got `cat`"]
                  [(select cat-words (str-json-decode "s" 'str)) "expected `String`, got `cat`"]
                  [(select bad (str-json-decode "j" '(struct [a i64])))
                   "error deserializing JSON"]))])
      (match-define (list form text) row)
      (check-refused form 'select text)
      (check-refused (lazily form) 'collect text)))

  (test-case "L15: a row that is not one JSON value, or holds a raw NUL, raises; a padded one decodes"
    (for ([row (in-list '([("1,2" "3") i64] [("\"a" "b\"") str] [("") i64]
                          [("1\u00002" "3") i64] [("true\u0000false" "true") bool]
                          [("[1\u00002,3]") (list i64)]))])
      (match-define (list texts dtype) row)
      (define frame `(dataframe [j ',texts]))
      (define e `(str-json-decode "j" ',dtype))
      (check-refused `(select ,frame ,e) 'select "row 0 is not a single JSON value")
      (check-refused `(collect (select (lazy ,frame) ,e)) 'collect
                     "row 0 is not a single JSON value"))
    (check-equal? (column-of (dataframe [j (list "1" " 2 " "null" N)]) (str-json-decode "j" 'i64))
                  (list 1 2 N N)))

  (test-case "L16: an invalid pattern under #:strict #f gives a null list on every row"
    (for ([df (in-list sample-frames)])
      (check-equal? (column-of df (str-split "s" "(" #:literal #f #:strict #f))
                    (map (lambda (_) N) (cells df)))))

  (test-case "L17: each entry point's result is released once"
    (define x (col "s"))
    (define by (lit " "))
    (for ([make (in-list
                 (list (lambda () (expr-str-split/who 'test x by #f #t #t))
                       (lambda () (expr-str-split-exact/who 'test x by 1 #f))
                       (lambda () (expr-str-splitn/who 'test x by 1))
                       (lambda () (expr-str-json-decode/who 'test x "(list int64)"))
                       (lambda () (expr-str-json-decode/who 'test x "(array int64 2)"))
                       (lambda () (expr-str-json-decode/who 'test x "(decimal 10 2)"))))])
      (check-equal? (drops-once expr-drop-count expr-drop make) 1)))

  (test-case "L18: the result keeps its input's name"
    (for* ([input (in-list (list "s" (lit "a b")))]
           [e (in-list (list (str-split input " ") (str-split-exact input " " 1)
                             (str-splitn input " " 1) (str-json-decode input 'str)))])
      (check-equal? (meta-output-name e) (if (string? input) "s" "literal") (expr->string e))))

  (test-case "L19: the row a refusal names counts the rows the expression is given"
    (define frame '(dataframe [g '(1 2 1 2 3)] [j '("1" "2" "1,2" "3" "4")]))
    (define e '(str-json-decode "j" 'i64))
    (for ([row (in-list
                `([(select (filter ,frame (= (col "g") 1)) ,e) select "row 1"]
                  [(collect (select (filter (lazy ,frame) (= (col "g") 1)) ,e)) collect "row 1"]
                  [(select ,frame (str-json-decode (filter (col "j") (= (col "g") 1)) 'i64))
                   select "row 1"]
                  [(agg (group-by ,frame "g") ,e) agg "row 2"]
                  [(collect (agg (group-by (lazy ,frame) "g") ,e)) collect "row 2"]))])
      (match-define (list form who text) row)
      (check-refused form who (string-append text " is not a single JSON value")))))
