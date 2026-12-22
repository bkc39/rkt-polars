#lang racket/base

(module+ test
  (require rackunit
           racket/match
           racket/runtime-path
           (only-in json json-null jsexpr->string)
           (only-in racket/list check-duplicates)
           (only-in racket/set list->seteq)
           (only-in racket/string string-prefix?)
           (only-in polars
                    dtype polars-null polars-null? series series->list series-name str-json-decode)
           (only-in polars/private/expr-core expr-drop-count)
           (only-in polars/private/owned dataframe-drop-count series-drop-count)
           (only-in polars/tests/generic/frame-table
                    columns-of contract-refusal-checker make-runner read-record
                    recorded-columns refusal-checker)
           (only-in polars/tests/generic/nested-gen generated-cases spell-dtype)
           (only-in polars/tests/test-helpers message-of raised-by settle!))

  (define N polars-null)

  (define receivers
    '([lists (list '(3 1 3) '() N (list 2 N)) (list i64)]
      [pairs (list '(1 2) '(3 4) N) (list i64)]
      [ones (list '(1) N) (list i64)]
      [bool-lists (list '(#t #f) N) (list bool)]
      [text-lists (list '("a" "b") N) (list str)]
      [arrays (list (vector 3 1) (vector 2 N) N) (array i64 2)]
      [bool-arrays (list (vector #t #f) N) (array bool 2)]
      [text-arrays (list (vector "a" "b") N) (array str 2)]
      [words (list "a b" "Tern" "" N) str]
      [days (list "2024-03-01" N) str]
      [clocks (list "12:30:00" N) str]
      [stamps (list "2024-03-01 12:30:00" N) str]
      [json (list "[1,2]" N) str]
      [times (list (datetime 2024 3 1 12 30) N) (datetime microseconds)]
      [zoned (list (moment 2024 3 1 12 30 #:tz "UTC") N) (datetime microseconds "UTC")]
      [structs (list (hash "a" 1 "b" "x") N) (struct [a i64] [b str])]
      [flags '(#t #f) bool]))

  (define calls
    '([list-len lists]
      [list-sum lists]
      [list-mean lists]
      [list-min lists]
      [list-max lists]
      [list-median lists]
      [list-std lists #:ddof 0]
      [list-var lists]
      [list-n-unique lists]
      [list-arg-min lists]
      [list-arg-max lists]
      [list-get lists 0 #:null-on-oob #t]
      [list-first lists]
      [list-last lists]
      [list-item ones #:allow-empty #t]
      [list-head lists 1]
      [list-tail lists 1]
      [list-slice lists 1 1]
      [list-shift lists -1]
      [list-diff lists #:null-behavior 'drop]
      [list-contains lists 3]
      [list-any bool-lists]
      [list-all bool-lists]
      [list-sort lists #:descending #t]
      [list-reverse lists]
      [list-unique lists #:maintain-order #t]
      [list-join text-lists "-"]
      [list-drop-nulls lists]
      [list-eval lists (* (element) 2)]
      [list-agg lists (sum (element))]
      [list-filter lists (> (element) 1)]
      [list->array pairs 2]
      [list->struct pairs #:fields '("x" "y")]
      [arr-len arrays]
      [arr-sum arrays]
      [arr-mean arrays]
      [arr-min arrays]
      [arr-max arrays]
      [arr-n-unique arrays]
      [arr-get arrays 1]
      [arr-first arrays]
      [arr-last arrays]
      [arr-head arrays 1]
      [arr-tail arrays 1 #:as-array #t]
      [arr-slice arrays 1 1]
      [arr-contains arrays 1]
      [arr-any bool-arrays]
      [arr-all bool-arrays]
      [arr-sort arrays]
      [arr-reverse arrays]
      [arr-unique arrays #:maintain-order #t]
      [arr-join text-arrays "-"]
      [arr-eval arrays (* (element) 2) #:as-list #t]
      [arr->list arrays]
      [str-to-lowercase words]
      [str-to-uppercase words]
      [str-len-bytes words]
      [str-len-chars words]
      [str-contains words "[ab]"]
      [str-starts-with words "a"]
      [str-ends-with words "n"]
      [str-strip-chars words "n"]
      [str-strip-prefix words "T"]
      [str-strip-suffix words "n"]
      [str-replace words "[a-z]" "_"]
      [str-replace-all words "e" "_" #:literal #t]
      [str-extract words "([a-z])" #:group-index 1]
      [str-extract-groups words "(a)(b)?"]
      [str-split words " "]
      [str-split-exact words " " 1]
      [str-splitn words " " 2]
      [str-json-decode json '(list i64)]
      [str-slice words 1 2]
      [str-head words 1]
      [str-tail words 1]
      [str-find words "[er]"]
      [str-find-literal words "e"]
      [str-count-matches words "[a-z]"]
      [str->date days]
      [str->datetime stamps #:unit 'milliseconds]
      [str->time clocks]
      [dt-year times]
      [dt-month times]
      [dt-day times]
      [dt-hour times]
      [dt-minute times]
      [dt-second times]
      [dt-iso-year times]
      [dt-quarter times]
      [dt-week times]
      [dt-weekday times]
      [dt-ordinal-day times]
      [dt-is-leap-year times]
      [dt-date times]
      [dt-time times]
      [dt-millisecond times]
      [dt-microsecond times]
      [dt-nanosecond times]
      [dt-truncate times "1h"]
      [dt-timestamp times #:unit 'milliseconds]
      [dt-strftime times "%Y"]
      [dt-convert-time-zone zoned "Europe/London"]
      [dt-replace-time-zone times "UTC"]
      [struct-field structs "a"]
      [struct-rename-fields structs '("x" "y")]
      [struct-json-encode structs]
      [struct-with-fields structs (> (field "a") 0)]))

  (define (receiver-form name label)
    (match-define (list cells dtype) (cdr (assq name receivers)))
    `(series ,cells #:name ,label #:dtype ',dtype))

  (define fixtures
    (cons '[N polars-null]
          (for/list ([row (in-list receivers)])
            (list (car row) (receiver-form (car row) "v")))))

  (define run (make-runner fixtures #:require '((only gregor datetime moment))))

  (define (result-name f label)
    (if (eq? f 'struct-field) "a" label))

  (test-case "the table names every function of the five namespaces that takes a column"
    (define-values (variables syntaxes) (module->exports 'polars))
    (define exported
      (for*/list ([phase (in-list (append variables syntaxes))] #:when (eqv? (car phase) 0)
                  [export (in-list (cdr phase))]
                  #:when (regexp-match? #rx"^(?:str|dt|list|arr|struct)(?:-|->)"
                                        (symbol->string (car export))))
        (car export)))
    (check-false (check-duplicates (map car calls)))
    (check-equal? (list->seteq (map car calls))
                  (list->seteq (remq* '(struct-fields struct-unnest) exported))))

  (for ([call (in-list calls)])
    (match-define (list f receiver arguments ...) call)
    (test-case (format "~a of a series is its column of a one-column frame, whatever the name" f)
      (for ([label (in-list '("v" "" "*" "^a.*$"))])
        (define out (run `(,f ,(receiver-form receiver label) ,@arguments)))
        (define name (result-name f label))
        (define column (run `(ref (select (dataframe ,receiver) (,f "v" ,@arguments))
                                  ,(result-name f "v"))))
        (check-equal? (list (series-name out) (dtype out) (series->list out))
                      (list name (dtype column) (series->list column))
                      label))))

  (define native-calls '(dt-convert-time-zone dt-replace-time-zone))

  (define (wrong-receiver f)
    (cond
      [(eq? f 'dt-timestamp) 'lists]
      [(string-prefix? (symbol->string f) "dt-") 'flags]
      [else 'times]))

  (define (without-verb message verb)
    (define prefix (format "~a: " verb))
    (check-true (string-prefix? message prefix) message)
    (substring message (string-length prefix)))

  (for ([call (in-list calls)] #:unless (eq? (car call) 'struct-json-encode))
    (match-define (list f _ arguments ...) call)
    (define wrong (wrong-receiver f))
    (test-case (format "~a of a wrong dtype raises the column's reason under its own name" f)
      (define reason (without-verb (message-of (lambda () (run `(,f ,wrong ,@arguments)))) f))
      (define column
        (message-of (lambda () (run `(select (dataframe ,wrong) (,f "v" ,@arguments))))))
      (if (memq f native-calls)
          (check-regexp-match #rx"expected Datetime, got bool" reason)
          (check-equal? reason (without-verb column 'select)))))

  (define check-contract-refused (contract-refusal-checker run))

  (test-case "a receiver that is neither is the caller's contract violation, naming both"
    (for ([call (in-list calls)])
      (match-define (list f _ arguments ...) call)
      (check-contract-refused `(,f 'who ,@arguments)
                              (if (eq? f 'list-tail)
                                  " pair? series? col-expr/c)"
                                  "expected: (or/c series? col-expr/c)"))))

  (test-case "name-prefix-fields and name-suffix-fields take no series"
    (for ([f (in-list '(name-prefix-fields name-suffix-fields))])
      (check-contract-refused `(,f structs "_") "expected: col-expr/c")))

  (define (drops thunk)
    (settle!)
    (define before (list (expr-drop-count) (series-drop-count) (dataframe-drop-count)))
    (thunk)
    (settle!)
    (map - (list (expr-drop-count) (series-drop-count) (dataframe-drop-count)) before))

  (test-case "a call releases its expressions, its result and both frames"
    (define through-expr
      (for/list ([call (in-list calls)] #:unless (memq (car call) native-calls)) call))
    (define ((run-each make-receiver))
      (for ([call (in-list through-expr)])
        (match-define (list f receiver arguments ...) call)
        (run `(,f ,(make-receiver receiver) ,@arguments))))
    (define count (length through-expr))
    (match-define (list column-exprs 0 0) (drops (run-each (lambda (_) '(col "v")))))
    (check-equal? (drops (run-each values)) (list (+ column-exprs count) count (* 2 count))))

  (test-case "a call that raises releases its expressions and its frame"
    (define raising
      (for/list ([call (in-list calls)]
                 #:unless (memq (car call) (list* 'struct-field 'struct-json-encode native-calls)))
        call))
    (define ((run-each receiver-for run-one))
      (for ([call (in-list raising)])
        (match-define (list f _ arguments ...) call)
        (run-one `(,f ,(receiver-for f) ,@arguments))))
    (define (refuse form)
      (check-exn exn:fail? (lambda () (run form)) (format "~s" form)))
    (define count (length raising))
    (match-define (list column-exprs 0 0) (drops (run-each (lambda (_) '(col "v")) run)))
    (check-equal? (drops (run-each wrong-receiver refuse)) (list (+ column-exprs count) 0 count)))

  (define fields '((hash "a" 1 "b" "x" "ab" 3) N))

  (define parity-run
    (make-runner
     `([N polars-null]
       [lists (series (list (list 3 1 N 3) '() N '(2)) #:name "v")]
       [spaced (series (list "a b" N) #:name "v")]
       [moments (series (list (datetime 2024 3 1 12 30) N) #:name "v")]
       [arrays (series (list (vector 1 2) N) #:name "v" #:dtype '(array i64 2))]
       [structs (series (list ,@fields) #:name "v" #:dtype '(struct [a i64] [b str] [ab i64]))]
       [(decode texts . options)
        (apply str-json-decode (series texts #:name "v" #:dtype 'str) options)]
       [wider '("{\"a\":1}" "{\"a\":2,\"b\":3}")])
     #:require '((only gregor datetime))))

  (define cases
    '([list-len (list-len lists)]
      [list-median (list-median lists)]
      [list-shift (list-shift lists)]
      [list-agg (list-agg lists (sum (element)))]
      [list-filter (list-filter lists (> (element) 1))]
      [str-split (str-split spaced " ")]
      [dt-year (dt-year moments)]
      [arr-sum (arr-sum arrays)]
      [field (struct-field structs "a")]
      [field-last (struct-field structs -1)]
      [field-pattern (struct-field structs "^a.*$")]
      [field-star (struct-field structs "*")]
      [field-missing (struct-field structs "zz") "field not found: zz"]
      [json-struct (decode (list "{\"a\":1}" N "{\"a\":null}"))]
      [json-float (decode '("1" "2.5"))]
      [json-one-row (str-json-decode (series '("1" "2.5") #:name "v") #:infer-schema-length 1)]
      [json-row-101 (tail (decode (append (build-list 100 (lambda (_) "1")) '("2.5"))) 1)]
      [json-row-100 (tail (decode (append (build-list 99 (lambda (_) "1")) '("2.5"))) 1)]
      [json-extra-field (str-json-decode (series wider) #:infer-schema-length 1)
                        "extra field in struct data: b"]
      [json-every-row (str-json-decode (series wider #:name "v") #:infer-schema-length #f)]
      [json-lists (decode '("[1]" "[]" "null"))]
      [json-text (decode '("1" "\"a\""))]
      [json-nulls (decode (list N N))]
      [json-no-rows (decode '())]
      [json-dtype (decode (list "[1]" N) '(list f64))]
      [json-integers (str-json-decode (series '(1))) "expected `String`, got `i64`"]
      [json-malformed (str-json-decode (series '("{"))) "row 0 is not a single JSON value"]))

  (define-runtime-path expected-file "../../scribblings/data/series-receivers-expected.rktd")

  (define recorded (read-record expected-file))

  (define check-refused (refusal-checker parity-run))

  (test-case "the cases and Python's record name the same ones, once each"
    (check-false (check-duplicates (map car cases)))
    (check-equal? (list->seteq (map car cases)) (list->seteq (hash-keys recorded))))

  (for ([row (in-list cases)])
    (match-define (list name (and form (list verb _ ...)) carried ...) row)
    (define python (recorded-columns recorded name))
    (test-case (format "~a gives Python's series, or raises as it does" name)
      (match carried
        ['() (check-equal? (columns-of (parity-run form)) python)]
        [(list text)
         (check-false python)
         (check-refused form verb text)])))

  (test-case "a string argument names a column of a frame that holds only the series"
    (define texts '(series '("aXb" "XX") #:name "v"))
    (check-equal? (series->list (run `(str-split ,texts (col "v")))) '(("" "") ("" "")))
    (check-equal? (series->list (run `(str-split ,texts "v"))) '(("aXb") ("XX")))
    (check-exn (raised-by 'list-head "unable to find column \"n\"")
               (lambda () (run '(list-head lists "n")))))

  (test-case "struct-field reads a pattern as one beside a field of that name, as on a column"
    (for ([row (in-list '([(hash "^a.*$" 1 "ab" 3) "^a.*$" ("ab" int64 (3))]
                          [(hash "a" 1 "*" 2) "*" ("*" int64 (2))]
                          [(hash "a" 1 "*" 2) 1 ("a" int64 (1))]))])
      (match-define (list cell spec expected) row)
      (define s `(series (list ,cell) #:name "q"))
      (check-equal? (columns-of (run `(struct-field ,s ,spec))) (list expected))
      (when (string? spec)
        (define all (run `(select (dataframe ,s) (struct-field "q" ,spec))))
        (check-equal? (car (columns-of all)) expected))))

  (test-case "an inferred object with a repeated key has both fields, and does not read back"
    (define repeated '(str-json-decode (series '("{\"a\":1,\"a\":2}"))))
    (define decoded (run repeated))
    (check-equal? (dtype decoded) '(struct ("a" int64) ("a" int64)))
    (check-equal? (series->list (run `(struct-field ,repeated "a"))) '(1))
    (check-exn (raised-by 'series->list "duplicate") (lambda () (series->list decoded))))

  (test-case "struct-field raises under its name for a field the series lacks"
    (for ([row (in-list '([(struct-field structs 2) "cannot get the 2-th column"]
                          [(struct-field structs -3) "cannot get the -3-th column"]
                          [(struct-field structs "^q$") "no field matches the pattern"]
                          [(struct-field lists "a") "field not found: a"]
                          [(struct-field lists 0) "not supported for dtype `list[i64]`"]))])
      (match-define (list form text) row)
      (check-exn (raised-by 'struct-field text) (lambda () (run form)) (format "~s" form))))

  (define (jsexpr-of v)
    (match v
      [(? polars-null?) (json-null)]
      [(? hash?) (for/hasheq ([(name x) (in-hash v)]) (values (string->symbol name) (jsexpr-of x)))]
      [(? list?) (map jsexpr-of v)]
      [_ v]))

  (define json-columns
    (append '((1 -3 9007199254740993) (1 2.5) (#t #f) ("a" "\u0000λ\"") () ("a" 1))
            (for/list ([row (in-list (generated-cases 60 #:leaves '(int64 float64 boolean string null)
                                                      #:kinds '(list struct) #:min-fields 1
                                                      #:finite? #t))])
              (caddr row))))

  (test-case "inference over every row decodes as its own dtype does"
    (for* ([cells (in-list json-columns)] [nulls (in-list (list '() (list N)))])
      (define texts
        (for/list ([v (in-list (append cells nulls))])
          (jsexpr->string (jsexpr-of v))))
      (define s (series texts #:name "j" #:dtype 'str))
      (define inferred (str-json-decode s #:infer-schema-length #f))
      (check-equal? (columns-of inferred)
                    (columns-of (str-json-decode s (spell-dtype (dtype inferred))))
                    (format "~s" texts))))

  (test-case "a misused option or field is the caller's contract violation"
    (for ([row (in-list
                '([(str-json-decode json 'i64 #:infer-schema-length 5)
                   "#:infer-schema-length infers a dtype; it takes none given"]
                  [(str-json-decode "v" 'i64 #:infer-schema-length #f)
                   "#:infer-schema-length infers a dtype; it takes none given"]
                  [(str-json-decode "v") "an expression needs the dtype; only a series infers one"]
                  [(str-json-decode (col "v") #:infer-schema-length 5)
                   "an expression needs the dtype; only a series infers one"]
                  [(str-json-decode json #:infer-schema-length 0) "given: 0"]
                  [(str-json-decode json #f) "expected: json-decode-dtype/c"]
                  [(struct-field structs "a" "b") "a series takes one field name or index"]
                  [(struct-field structs #rx"a") "a series takes one field name or index"]
                  [(struct-field structs '("a")) "a series takes one field name or index"]
                  [(struct-field structs) "expected: field-specs/c"]
                  [(str-contains 'v "a") "expected: (or/c series? col-expr/c)"]))])
      (apply check-contract-refused row)))

  (test-case "struct-field of a pattern releases what it builds"
    (check-equal? (drops (lambda () (run '(struct-field structs "^a$")))) '(2 1 2)))

  (test-case "an inferred decode releases its series once, and nothing when refused"
    (check-equal? (drops (lambda () (run '(str-json-decode json)))) '(0 1 0))
    (define (refuse) (run '(str-json-decode flags)))
    (check-equal? (drops (lambda () (check-exn (raised-by 'str-json-decode) refuse))) '(0 0 0))))
