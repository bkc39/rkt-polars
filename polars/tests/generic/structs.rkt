#lang racket/base

(module+ test
  (require (only-in json string->jsexpr)
           rackunit
           racket/match
           (only-in racket/file delete-directory/files file->string make-temporary-directory)
           (only-in racket/list check-duplicates filter-map)
           (only-in racket/set list->seteq)
           (only-in racket/string string-contains?)
           (only-in polars
                    alias col collect column-names dataframe dataframe? dtype expr->string field
                    height join lazy lit meta-output-name polars-null polars-null? ref select
                    series series->list series-name slice struct-field struct-fields
                    struct-json-encode struct-rename-fields struct-unnest tail unnest vstack
                    with-columns write-json write-ndjson ~>)
           (only-in polars/private/resource with-release)
           (only-in polars/tests/generic/frame-table columns-of recorded-columns refusal-checker)
           (only-in polars/tests/generic/struct-namespace-table cases fixtures recorded run)
           (only-in polars/tests/generic/nested-gen generated-cases json-leaves)
           (only-in (submod polars/tests/generic/test-fixtures test) call-each-in-child)
           (only-in polars/tests/test-helpers contains-all? contract-violation-of message-of))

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
    (define frame-verb? (memq verb '(select with-columns filter sort agg)))
    (test-case (format "~a gives Python's columns, or raises as it does" name)
      (match carried
        ['()
         (check-equal? (columns-of (run form)) python)
         (when frame-verb?
           (check-equal? (columns-of (run (lazily form))) python))]
        [(list text)
         (check-false python)
         (check-refused form verb text)
         (check-refused (lazily form) 'collect text)])))

  (test-case "an Array field after a null Array row encodes its values, where Python's are nulls"
    (check-equal? (columns-of (run '(select array-after-null (struct-json-encode "s"))))
                  '(("s" string ("{\"k\":null}" "{\"k\":[3,4]}")))))

  ;; Polars drops extra names or fields with a warning; the fork raises, as Polars 2.0 will.
  (test-case "struct-rename-fields raises when the names and the fields differ in number"
    (for ([names (in-list '(("x") ("x" "y" "z")))])
      (check-refused `(select people (struct-rename-fields "person" ',names)) 'select
                     (format "struct.rename_fields got ~a names for 2 fields" (length names)))))

  (define struct-columns
    (filter-map (match-lambda
                  [(list _ (and dtype (list 'struct (list names _) ...)) cells)
                   #:when (and (pair? cells)
                               (not (for/or ([name (in-list names)])
                                      (string-contains? name "\u0000"))))
                   (dataframe ["s" cells #:dtype dtype])]
                  [_ #f])
                (generated-cases 60 #:seed 414 #:kinds '(struct list) #:min-fields 1)))

  (define (fields-of df)
    (match-define (cons 'struct fields) (dtype (ref df "s")))
    (map car fields))

  (define (join-masked df)
    (join (dataframe ["k" '(0 1) #:dtype 'i32]) (with-columns df (alias (lit 0) "k"))
          #:on '("k") #:how 'left))

  (test-case "struct-unnest is struct-field of \"*\" and the frame's unnest"
    (for* ([df (in-list struct-columns)] [copy (in-list (list df (vstack df df) (join-masked df)))])
      (define unnested (columns-of (select copy (struct-unnest "s"))))
      (check-equal? unnested (columns-of (select copy (struct-field "s" "*"))))
      (check-equal? unnested (columns-of (unnest (select copy "s") "s")))))

  (test-case "a struct series unnests to its frame's unnest, a zero-field and a no-row one included"
    (define zero (run 'zero-fields))
    (for ([s (in-list (list* (ref zero "s") (ref (run 'no-rows) "s")
                             (map (lambda (df) (ref df "s")) struct-columns)))])
      (define frame (struct-unnest s))
      (check-equal? (columns-of frame) (columns-of (unnest (dataframe s) (series-name s))))
      (check-equal? (height frame) (length (series->list s))))
    (check-equal? (height (struct-unnest (ref zero "s"))) 2))

  (test-case "a struct series named as a pattern unnests by its name"
    (define (fields-of name)
      (columns-of (struct-unnest (series (list (hash "a" 1)) #:name name
                                         #:dtype '(struct [a i64])))))
    (check-equal? (fields-of "^b.*$") (fields-of "b")))

  (test-case "struct-fields are the dtype's names, and a rename gives its names back"
    (for ([df (in-list struct-columns)])
      (define names (fields-of df))
      (check-equal? (struct-fields (ref df "s")) names)
      (define renamed (for/list ([i (in-range (length names))]) (format "f~a" i)))
      (check-equal? (~> (select df (run `(struct-rename-fields "s" ',renamed)))
                        (ref "s")
                        struct-fields)
                    renamed)))

  (test-case "a regexp, names and indices pick fields in schema order"
    (for ([df (in-list struct-columns)])
      (define names (fields-of df))
      (for ([rx (in-list (list #rx"a" #rx"^[a-z]+$" #rx"^$" #rx"b|λ"))])
        (check-equal? (column-names (select df (struct-field "s" rx)))
                      (filter (lambda (f) (regexp-match? rx f)) names)
                      (format "~s ~s" rx names)))
      (define wanted (reverse names))
      (check-equal? (column-names (select df (apply struct-field "s" wanted))) names)
      (for* ([(name i) (in-indexed names)] [index (in-list (list i (- i (length names))))])
        (check-equal? (columns-of (select df (struct-field "s" index)))
                      (columns-of (select df (struct-field "s" name)))
                      (format "~a ~s" index names)))))

  (define (json-value v)
    (match v
      [(? polars-null?) 'null]
      [(? hash?) (for/hasheq ([(k x) (in-hash v)]) (values (string->symbol k) (json-value x)))]
      [(? list?) (map json-value v)]
      [(? vector?) (map json-value (vector->list v))]
      [(? flonum?) (+ v 0.0)] ; string->jsexpr reads -0.0 as 0.0
      [_ v]))

  (test-case "each json-encoded row reads back as the row"
    (for ([generated (in-list (generated-cases 60 #:seed 415 #:leaves json-leaves
                                               #:kinds '(struct list) #:min-fields 1
                                               #:finite? #t))])
      (match generated
        [(list _ (and dtype (list 'struct _ _ ...)) cells)
         (define df (dataframe ["s" cells #:dtype dtype]))
         (define encoded (series->list (ref (select df (run '(struct-json-encode "s"))) "s")))
         (define rows (series->list (ref df "s")))
         (for ([text (in-list encoded)] [row (in-list rows)])
           (if (polars-null? row)
               (check-equal? text "null")
               (check-equal? (string->jsexpr text) (json-value row) text)))]
        [_ (void)])))

  (test-case "each json-encoded row of a sliced, tailed or lazily sliced copy reads back as the row"
    (for ([generated (in-list (generated-cases 60 #:seed 416 #:leaves json-leaves
                                               #:kinds '(struct list array) #:min-fields 1
                                               #:finite? #t))])
      (match generated
        [(list _ (and dtype (list 'struct _ _ ...)) cells)
         (define df (dataframe ["s" cells #:dtype dtype]))
         (define n (height df))
         (for ([copy (in-list (list (slice df 1 n) (tail df (max 0 (sub1 n)))
                                    (collect (slice (lazy df) 1 n))))])
           (define encoded (series->list (ref (select copy (struct-json-encode "s")) "s")))
           (for ([text (in-list encoded)] [row (in-list (series->list (ref copy "s")))])
             (if (polars-null? row)
                 (check-equal? text "null")
                 (check-equal? (string->jsexpr text) (json-value row)
                               (format "~s ~a" dtype text)))))]
        [_ (void)])))

  (define (second-row-copies dtype first-row second-row)
    (define df (dataframe ["l" (list first-row second-row) #:dtype dtype]))
    (list (tail df 1) (slice df 1 1) (collect (slice (lazy df) 1 1))))

  (define tailed-nested
    `([(list (array i64 2)) ,(list (vector 9 9)) ,(list N (vector 3 4)) "[null,[3,4]]"]
      [(list (struct [a i64])) ,(list (hash "a" 9)) ,(list N (hash "a" 2)) "[null,{\"a\":2}]"]
      [(struct [xs (list (array i64 2))]) ,(hash "xs" (list (vector 9 9)))
       ,(hash "xs" (list N (vector 3 4))) "{\"xs\":[null,[3,4]]}"]))

  (test-case "a null under a sliced List of Arrays or of Structs encodes on its own row"
    (for ([row (in-list tailed-nested)])
      (match-define (list dtype first-row second-row text) row)
      (for ([copy (in-list (second-row-copies dtype first-row second-row))])
        (check-equal? (series->list (ref (select copy (struct-json-encode "l")) "l")) (list text)
                      (format "~s" dtype)))))

  (test-case "write-ndjson and write-json put a sliced List's nulls on their own rows"
    (with-release ([dir (make-temporary-directory "rkt-polars-structs-~a") delete-directory/files])
      (for ([row (in-list tailed-nested)])
        (match-define (list dtype first-row second-row text) row)
        (for ([copy (in-list (second-row-copies dtype first-row second-row))]
              [i (in-naturals)])
          (define ndjson (build-path dir (format "~a.ndjson" i)))
          (define json (build-path dir (format "~a.json" i)))
          (write-ndjson copy ndjson)
          (write-json copy json)
          (check-equal? (file->string ndjson) (format "{\"l\":~a}\n" text) (format "~s" dtype))
          (check-equal? (file->string json) (format "[{\"l\":~a}]" text) (format "~s" dtype))))))

  (test-case "fields of a stacked, sliced, filtered or masked column are each row's"
    (for ([df (in-list struct-columns)])
      (define names (fields-of df))
      (define rows (series->list (ref df "s")))
      (define (field-cells name rows)
        (for/list ([row (in-list rows)])
          (if (polars-null? row) N (hash-ref row name N))))
      (for ([copy (in-list (list (vstack df df) (slice (vstack df df) 1 (length rows))))])
        (define copy-rows (series->list (ref copy "s")))
        (for ([name (in-list names)])
          (check-equal? (series->list (ref (select copy (struct-field "s" name)) name))
                        (field-cells name copy-rows))))
      (match-define (cons name _) names)
      (check-equal? (series->list (ref (select (join-masked df) (struct-field "s" name)) name))
                    (append (field-cells name rows) (list N)))))

  (define (check-contract-refusal form expected)
    (match-define (list verb _ ...) form)
    (check-exn (lambda (e)
                 (and ((contract-violation-of verb) e)
                      (contains-all? (exn-message e) (list expected "blaming: top-level"))))
               (lambda () (run form))
               (format "~s" form)))

  (test-case "a misused argument is the caller's contract violation"
    (for ([row (in-list
                '([(struct-field "s") "expected: field-specs/c"]
                  [(struct-field "s" '()) "expected: field-specs/c"]
                  [(struct-field "s" 0 "a") "expected: field-specs/c"]
                  [(struct-field "s" 0 1) "expected: field-specs/c"]
                  [(struct-field "s" 'a) "expected: field-specs/c"]
                  [(struct-field "s" (col "a")) "expected: field-specs/c"]
                  [(struct-field "s" (expt 2 63)) "expected: field-specs/c"]
                  [(struct-field "s" #px"(?=a)") "Polars' regex engine has no lookahead"]
                  [(struct-field "s" (list "a" #px"a(?!b)"))
                   "Polars' regex engine has no lookahead"]
                  [(struct-field 5 "a") "expected: col-expr/c"]
                  [(struct-field (ref people "person") "a") "expected: col-expr/c"]
                  [(struct-rename-fields "s" '("x" "x")) "expected: field-names/c"]
                  [(struct-rename-fields "s" "x") "expected: field-names/c"]
                  [(struct-rename-fields "s" '(x)) "expected: field-names/c"]
                  [(struct-rename-fields 5 '("x")) "expected: col-expr/c"]
                  [(struct-json-encode 'v) "expected: col-expr/c"]
                  [(struct-fields (series '(1))) "expected: struct-series/c"]
                  [(struct-fields "s") "expected: struct-series/c"]
                  [(struct-unnest (series '(1))) "expected: (or/c struct-series/c col-expr/c)"]
                  [(struct-unnest 5) "expected: (or/c struct-series/c col-expr/c)"]
                  [(field) "expected: field-name-specs/c"]
                  [(field '()) "expected: field-name-specs/c"]
                  [(field 'x) "expected: field-name-specs/c"]
                  [(field 1) "expected: field-name-specs/c"]
                  [(field (col "x")) "expected: field-name-specs/c"]
                  [(field #rx"x") "expected: field-name-specs/c"]
                  [(field '(("x"))) "expected: field-name-specs/c"]
                  [(field "x" 'y) "expected: field-name-specs/c"]
                  [(struct-with-fields 5) "expected: col-expr/c"]
                  [(struct-with-fields (ref points "p")) "expected: col-expr/c"]
                  [(struct-with-fields "p" 0) "with-fields-spec/c"]
                  [(struct-with-fields "p" 'x) "with-fields-spec/c"]
                  [(struct-with-fields "p" #rx"x") "with-fields-spec/c"]
                  [(struct-with-fields "p" (ref points "w")) "with-fields-spec/c"]
                  [(struct-with-fields "p" (list 0)) "with-fields-spec/c"]
                  [(struct-with-fields "p" (series '(5))) "with-fields-spec/c"]
                  [(name-prefix-fields "p" 'a) "expected: string?"]
                  [(name-prefix-fields 5 "a") "expected: col-expr/c"]
                  [(name-prefix-fields (ref points "p") "a") "expected: col-expr/c"]
                  [(name-suffix-fields "p" 'a) "expected: string?"]
                  [(name-suffix-fields 5 "a") "expected: col-expr/c"]
                  [(name-suffix-fields (ref points "p") "a") "expected: col-expr/c"]))])
      (apply check-contract-refusal row)))

  (test-case "a non-struct column or a missing one raises under the verb that ran the plan"
    (for ([row (in-list
                '([(struct-field "v" "a") "a" #t]
                  [(struct-field "v" "a" "b") "struct.field operation not supported for dtype `i64`"
                                              #f]
                  [(struct-field "v" 0) "struct.field operation not supported for dtype `i64`" #t]
                  [(struct-unnest "v") "struct.field operation not supported for dtype `i64`" #f]
                  [(struct-rename-fields "v" '("a")) "expected `Struct`, got `i64`" #t]
                  [(struct-json-encode (struct-field "v" "a")) "a" #t]))])
      (match-define (list form text single?) row)
      (check-refused `(with-columns flat ,form) 'with-columns text)
      (when single?
        (check-refused `(filter flat (is-null ,form)) 'filter text)))
    (for ([form (in-list '((struct-field "zz" "a") (struct-unnest "zz")
                           (struct-rename-fields "zz" '("a")) (struct-json-encode "zz")))])
      (check-refused `(select people ,form) 'select "unable to find column \"zz\"")))

  (test-case "no function changes its frame, its arguments or its series"
    (define (snapshot)
      (for/list ([name (in-list (remq 'binary frame-names))]) (columns-of (run name))))
    (define before (snapshot))
    (for ([row (in-list cases)])
      (match-define (list _ form _ ...) row)
      (message-of (lambda () (run form))))
    (check-equal? (snapshot) before)
    (define s (col "s"))
    (define spec (alias (field "a") "b"))
    (define (printed) (map expr->string (list s spec)))
    (define before-printed (printed))
    (run `(list (struct-field ',s "a") (struct-unnest ',s) (struct-rename-fields ',s '("a"))
                (struct-json-encode ',s) (field "a" '("b"))
                (struct-with-fields ',s ',spec (list ',spec))
                (name-prefix-fields ',s "a_") (name-suffix-fields ',s "_b")))
    (check-equal? (printed) before-printed))

  (define affixes '("" "a_" "é" "*" "^$" "x.y"))

  (define (struct-copies df)
    (define stacked (vstack df df))
    (list df stacked (slice stacked 1 (height df)) (join-masked df)))

  (define (select-of df spec)
    (run `(select ',df ,spec)))

  (define (nulls-of df)
    (~> (select-of df '(alias (is-null "s") "null")) (ref "null") series->list))

  (define (unused base names)
    (string-append base (make-string (apply max 0 (map string-length names)) #\_)))

  (test-case "name-prefix-fields and name-suffix-fields rename each field, and keep the rest"
    (for* ([df (in-list struct-columns)]
           [copy (in-list (struct-copies df))]
           [affix (in-list affixes)]
           [row (in-list `([name-prefix-fields ,(lambda (n) (string-append affix n))]
                           [name-suffix-fields ,(lambda (n) (string-append n affix))]))])
      (match-define (list rename affixed) row)
      (match-define (cons 'struct fields) (dtype (ref copy "s")))
      (define renamed (select-of copy (list rename "s" affix)))
      (define message (format "~a ~s ~s" rename affix fields))
      (define (affixed-cell cell)
        (if (polars-null? cell) cell (for/hash ([(k v) (in-hash cell)]) (values (affixed k) v))))
      (check-equal? (column-names renamed) '("s") message)
      (check-equal? (dtype (ref renamed "s"))
                    (cons 'struct (map (match-lambda [(list n d) (list (affixed n) d)]) fields))
                    message)
      (check-equal? (series->list (ref renamed "s"))
                    (map affixed-cell (series->list (ref copy "s")))
                    message)
      (check-equal? (nulls-of renamed) (nulls-of copy) message)))

  (test-case "a rename undoes a prefix, the empty affix is the identity, and affixes compose"
    (for ([df (in-list struct-columns)])
      (define names (fields-of df))
      (define original (columns-of (select-of df "s")))
      (define (fields-after spec) (fields-of (select-of df spec)))
      (for ([a (in-list affixes)] [b (in-list (reverse affixes))])
        (define message (format "~s ~s ~s" a b names))
        (check-equal? (columns-of (select-of df `(struct-rename-fields (name-prefix-fields "s" ,a)
                                                                       ',names)))
                      original message)
        (check-equal? (fields-after `(name-prefix-fields (name-prefix-fields "s" ,a) ,b))
                      (fields-after `(name-prefix-fields "s" ,(string-append b a))) message)
        (check-equal? (fields-after `(name-suffix-fields (name-prefix-fields "s" ,a) ,b))
                      (fields-after `(name-prefix-fields (name-suffix-fields "s" ,b) ,a)) message))
      (for ([spec (in-list '((name-prefix-fields "s" "") (name-suffix-fields "s" "")))])
        (check-equal? (columns-of (select-of df spec)) original (format "~s" spec)))))

  (test-case "struct-with-fields of nothing, or of its own fields, is the struct"
    (for ([df (in-list struct-columns)])
      (define names (fields-of df))
      (define original (columns-of (select-of df "s")))
      (for ([spec (in-list `((struct-with-fields "s")
                             (struct-with-fields "s" (field ,@names))
                             (struct-with-fields "s" (field ',names))
                             ,@(map (lambda (n) `(struct-with-fields "s" (field ,n))) names)))])
        (check-equal? (columns-of (select-of df spec)) original (format "~s" spec)))))

  (test-case "every spec reads the fields as they were, a replaced one keeps its place"
    (for* ([df (in-list struct-columns)] [n (in-list (fields-of df))])
      (define names (fields-of df))
      (define c (unused "c" names))
      (define result
        (select-of df `(struct-with-fields "s" (alias (lit 0) ,n) (alias (field ,n) ,c))))
      (define (field-column df name)
        (columns-of (select-of df `(alias (struct-field "s" ,name) "v"))))
      (define message (format "~s ~s" n names))
      (check-equal? (fields-of result) (append names (list c)) message)
      (check-equal? (field-column result c) (field-column df n) message)
      (match-define (list (list _ _ replaced)) (field-column result n))
      (check-equal? replaced (map (lambda (missing?) (if missing? N 0)) (nulls-of df)) message)))

  (test-case "new fields follow in order, a replacement keeps it, and a null struct stays null"
    (for ([df (in-list struct-columns)])
      (define names (fields-of df))
      (define c1 (unused "c1" names))
      (define c2 (unused "c2" names))
      (check-equal? (fields-of (select-of df `(struct-with-fields "s" (alias (lit 1) ,c2)
                                                                  (alias (lit 1) ,c1))))
                    (append names (list c2 c1)))
      (for ([n (in-list names)])
        (match-define (cons 'struct fields)
          (~> (select-of df `(struct-with-fields "s" (alias (lit "v") ,n))) (ref "s") dtype))
        (check-equal? (map car fields) names)
        (check-equal? (assoc n fields) (list n 'string)))
      (for ([copy (in-list (struct-copies df))])
        (check-equal? (nulls-of (select-of copy `(struct-with-fields "s" (alias (lit 1) ,c1))))
                      (nulls-of copy)))))

  (test-case "field and the name- functions print as Polars prints them"
    (for ([row (in-list
                '([(expr->string (field "x")) "pl.field([\"x\"])"]
                  [(expr->string (struct-with-fields "p" (alias (field "x") "z")))
                   "col(\"p\").struct.eval([pl.field([\"x\"]).alias(\"z\")]"]
                  [(expr->string (name-prefix-fields "p" "a_")) "col(\"p\").name.prefix_fields()"]
                  [(meta-output-name (struct-with-fields "p" (alias (field "x") "z"))) "p"]
                  [(meta-root-names (struct-with-fields "p" (+ (col "w") (field "x"))))
                   ("p" "w")]))])
      (match-define (list form expected) row)
      (check-equal? (run form) expected (format "~s" form))))

  (test-case "polars' field shadows racket's, and clashes with racket/class required beside it"
    (define namespace (make-base-namespace))
    (define (declared-value lang required)
      (define name (gensym 'client))
      (parameterize ([current-namespace namespace])
        (eval `(module ,name ,lang
                 (require ,@required)
                 (provide value)
                 (define value (object-name field))))
        (dynamic-require `',name 'value)))
    (check-equal? (declared-value 'racket '(polars)) 'field)
    (check-equal? (declared-value 'racket/base '((except-in racket/class field) polars)) 'field)
    (check-exn #rx"identifier already required.*field"
               (lambda () (declared-value 'racket/base '(racket/class polars)))))

  (test-case "a field prints as Polars prints it, and is named for its field"
    (check-equal? (expr->string (struct-field "s" "a")) "col(\"s\").struct.field_by_name(a)()")
    (check-equal? (meta-output-name (struct-field "s" "a")) "a")
    (for ([e (in-list (list (struct-field "s" "*") (struct-field "s" "a" "b")
                            (struct-unnest "s")))])
      (check-equal? (expr->string e) "col(\"s\").struct.field()")))

  (test-case "a field named * or ^a$ is a field, and \"*\" is still the wildcard, lazily too"
    (for ([row (in-list '([(select star-and-a (struct-field "s" "*"))
                           (("*" int64 (1)) ("a" int64 (2)))]
                          [(select star-and-a (struct-unnest "s"))
                           (("*" int64 (1)) ("a" int64 (2)))]
                          [(select anchored (struct-unnest "s"))
                           (("^a$" int64 (1)) ("a" int64 (2)) ("ab" int64 (3)))]
                          [(select anchored (struct-field "s" "^a$")) (("a" int64 (2)))]))])
      (match-define (list form expected) row)
      (check-equal? (columns-of (run form)) expected (format "~s" form))
      (check-equal? (columns-of (run (lazily form))) expected (format "~s" form))))

  (test-case "the functions print nothing on native stderr, a Polars panic included"
    (define-values (status runs _completed _errors)
      (call-each-in-child
       '()
       '((series->list (ref (select (dataframe [s (list (hash "a" 1))]) (struct-json-encode "s"))
                            "s"))
         (with-handlers ([exn:fail? (lambda (e) 'raised)])
           (select (dataframe [s (list (hash "d" 2000000000))])
                   (dt-strftime (struct-field (cast "s" '(struct [d date])) "d") "%Y"))))))
    (check-equal? (list status runs) '(0 ((("{\"a\":1}") "") (raised ""))))))
