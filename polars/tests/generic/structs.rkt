#lang racket/base

(module+ test
  (require json
           (only-in racket/contract exn:fail:contract:blame?)
           rackunit
           racket/match
           (only-in racket/list check-duplicates filter-map)
           (only-in racket/set list->seteq)
           (only-in racket/string string-contains?)
           (only-in polars
                    alias col column-names dataframe dataframe? dtype expr->string height join
                    lit meta-output-name polars-null polars-null? ref select series->list
                    series-name slice struct-field struct-fields struct-unnest unnest vstack
                    with-columns)
           (only-in polars/tests/generic/frame-table columns-of recorded-columns)
           (only-in polars/tests/generic/struct-namespace-table cases fixtures recorded run)
           (only-in polars/tests/generic/nested-gen generated-cases json-leaves)
           (only-in (submod polars/tests/generic/test-fixtures test) call-each-in-child)
           (only-in polars/tests/test-helpers contains-all? contract-violation-of message-of
                    who-prefix))

  (define N polars-null)

  (define frame-names
    (for/list ([fixture (in-list fixtures)] #:when (dataframe? (run (car fixture))))
      (car fixture)))

  (define (check-refused form who carried)
    (check-exn (lambda (e)
                 (and (regexp-match? (who-prefix who) (exn-message e))
                      (string-contains? (exn-message e) carried)))
               (lambda () (run form))
               (format "~s" form)))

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

  ;; Polars drops the extra names or fields with a deprecation warning; the fork raises, as
  ;; Polars 2.0 will (#436).
  (test-case "an Array field after a null Array row encodes its values, where Python's are nulls (S1)"
    (check-equal? (columns-of (run '(select array-after-null (struct-json-encode "s"))))
                  '(("s" string ("{\"k\":null}" "{\"k\":[3,4]}")))))

  (test-case "struct-rename-fields raises when the names and the fields differ in number"
    (for ([names (in-list '(("x") ("x" "y" "z")))])
      (check-exn (lambda (e)
                   (and (exn:fail? e)
                        (not (exn:fail:contract:blame? e))
                        (regexp-match? (who-prefix 'select) (exn-message e))))
                 (lambda () (run `(select people (struct-rename-fields "person" ',names))))
                 (format "~s" names))))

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
    (map car (cdr (dtype (ref df "s")))))

  (define (join-masked df)
    (join (dataframe ["k" '(0 1) #:dtype 'i32]) (with-columns df (alias (lit 0) "k")) #:on '("k") #:how 'left))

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

  (test-case "struct-fields are the dtype's names, and a rename gives its names back"
    (for ([df (in-list struct-columns)])
      (define names (fields-of df))
      (check-equal? (struct-fields (ref df "s")) names)
      (define renamed (for/list ([i (in-range (length names))]) (format "f~a" i)))
      (check-equal? (struct-fields (ref (select df (run `(struct-rename-fields "s" ',renamed))) "s"))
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
      (for ([i (in-range (- (length names)) (length names))])
        (define name (list-ref names (if (negative? i) (+ (length names) i) i)))
        (check-equal? (columns-of (select df (struct-field "s" i)))
                      (columns-of (select df (struct-field "s" name)))
                      (format "~a ~s" i names)))))

  (define (json-value v)
    (match v
      [(? polars-null?) 'null]
      [(? hash?) (for/hasheq ([(k x) (in-hash v)]) (values (string->symbol k) (json-value x)))]
      [(? list?) (map json-value v)]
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
      (define masked (join-masked df))
      (check-equal? (series->list (ref (select masked (struct-field "s" (car names))) (car names)))
                    (append (field-cells (car names) rows) (list N)))))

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
                  [(struct-field "s" (list "a" #px"a(?!b)")) "Polars' regex engine has no lookahead"]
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
                  [(struct-unnest 5) "expected: (or/c struct-series/c col-expr/c)"]))])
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
    (define printed (expr->string s))
    (run `(list (struct-field ',s "a") (struct-unnest ',s) (struct-rename-fields ',s '("a"))
                (struct-json-encode ',s)))
    (check-equal? (expr->string s) printed))

  (test-case "a field prints as Polars prints it, and is named for its field"
    (check-equal? (expr->string (struct-field "s" "a")) "col(\"s\").struct.field_by_name(a)()")
    (check-equal? (meta-output-name (struct-field "s" "a")) "a")
    (for ([e (in-list (list (struct-field "s" "*") (struct-field "s" "a" "b") (struct-unnest "s")))])
      (check-equal? (expr->string e) "col(\"s\").struct.field()")))

  (test-case "the functions print nothing on native stderr, a Polars panic included"
    (define-values (status runs _completed _errors)
      (call-each-in-child
       '()
       '((series->list (ref (select (dataframe [s (list (hash "a" 1))]) (struct-json-encode "s"))
                            "s"))
         (with-handlers ([exn:fail? (lambda (e) 'raised)])
           (select (dataframe [s (list (hash "*" 1))]) (struct-unnest "s"))))))
    (check-equal? (list status runs) '(0 ((("{\"a\":1}") "") (raised ""))))))
