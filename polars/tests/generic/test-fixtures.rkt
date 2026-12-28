#lang racket/base

(require racket/runtime-path
         (only-in rackunit check-equal? define-check fail-check with-check-info)
         (only-in racket/file file->value)
         (only-in polars/private/bulk series->list)
         (only-in polars/private/generic/clauses dataframe)
         (only-in polars/private/generic/core
                  column-names dtype len ref series wrap-series)
         (only-in polars/tests/test-helpers
                  apply-keywords contains-all? contract-violation-of drops-during drops-once
                  explain-failure gzip-file keyword-rejected? message-of not-utf-8-expected
                  not-utf-8-names refusal refusal-misses refused scratch-file settle!
                  staging-files who-prefix)
         (only-in polars/private/expr col Expr-ptr? expr-add)
         (only-in polars/private/foreign
                  dataframe-column polars-null polars-null? series-cast series-new-i32
                  series-new-i64)
         (only-in polars/private/parquet dataframe-read-parquet)
         (only-in polars/private/generic/reductions alias)
         (only-in polars/private/generic/reshape pivot select)
         (only-in gregor date datetime)
         (only-in gregor/period microseconds)
         (only-in gregor/time time)
         (only-in racket/list filter-not)
         (only-in racket/match match match-define)
         (only-in racket/math exact-round))

(provide (all-defined-out)
         (all-from-out polars/tests/test-helpers)
         col Expr-ptr? expr-add polars-null polars-null? datetime)

(define nul-names
  '("\u0000" "a\u0000b" "a\u0000" "\u0000a" "\u0000\u0000" "東京\u0000😀" "a\u0000\u0000b"))

(define (nul-frame n)
  (pivot (dataframe [id '(1 2)] [k (list n n)] [v '(3 4)])
         #:on '("k") #:index '("id") #:values '("v")))

(define (named-frame n [keys '(1 2)] [other "a"] [others '(3 4)])
  (dataframe [keys #:name n] [others #:name other]))

(define ints   (series '(1 2 3 4) #:name "ints" #:dtype 'i32))
(define floats (series '(1.5 2.0 4.25 8.0) #:name "floats"))
(define withnull (series (list 10 polars-null 30) #:dtype 'i32))

(define past-chrono-date (wrap-series (series-cast (series-new-i32 "d" '(2000000000)) 'date)))
(define past-chrono-datetime
  (wrap-series (series-cast (series-new-i64 "t" '(9223372036854775807))
                            '(datetime milliseconds #f))))
(define past-chrono-zoned
  (wrap-series (series-cast (series-new-i64 "k" '(9000000000000000000))
                            '(datetime microseconds "Europe/Brussels"))))

(define frame
  (dataframe [user '("alice" "bob" "carol")] [score '(10 25 18) #:dtype 'i32] [cost '(1.2 3.5 2.0)]))

(define ops-df
  (dataframe [group '("a" "a" "b" "b" "c")]
             [value '(10 25 7 30 18) #:dtype 'i32]
             [cost '(1.2 2.4 0.5 3.1 1.8)]))

(define v64 (series '(10 25 7 30 18) #:name "value"))   ; int64 (default)

(define-runtime-path nul-expected-file "../../scribblings/data/nul-expected.rktd")

(define (rktd-value v)
  (match v
    ['null polars-null]
    [(list 'date y m d) (date y m d)]
    [(list 'datetime y mo d h mi s ns) (datetime y mo d h mi s ns)]
    [(list 'time h m s ns) (time h m s ns)]
    [(list 'duration-us n) (microseconds n)]
    [(list 'category name) (string->symbol name)]
    [(list 'decimal digits) (string->number digits 10 'number-or-false 'decimal-as-exact)]
    [(? list?) (map rktd-value v)]
    [_ v]))

(define (nul-expected section)
  (for/list ([row (in-list (cdr (assq section (file->value nul-expected-file))))])
    (cons (car row) (map rktd-value (cdr row)))))

(define-runtime-path produce-parquet "../../scribblings/data/produce.parquet")

(define prices
  (wrap-series (dataframe-column (dataframe-read-parquet produce-parquet) "price")))

(define (series-cells s)
  (for/list ([i (in-range (len s))]) (ref s i)))

(define-check (check-cells s expected)
  (define listed (series->list s))
  (define refs (series-cells s))
  (unless (equal? (list listed refs) (list expected expected))
    (with-check-info (['series->list listed] ['ref refs] ['expected expected])
      (fail-check))))

(define-check (check-column actual kind values)
  (check-equal? (dtype actual) kind)
  (check-equal? (series->list actual) values))

(define (rounded values)
  (for/list ([v (in-list values)])
    (if (polars-null? v) v (/ (exact-round (* v 1000000)) 1000000))))

(define-check (check-floats actual values)
  (check-equal? (dtype actual) 'float64)
  (check-equal? (rounded (series->list actual)) (rounded values)))

(define (series-shape s)
  (list (dtype s) (series-cells s)))

(define (column d name)
  (series-cells (ref d #:columns name)))

(define (cells-match? got expected tolerance)
  (and (= (length got) (length expected))
       (for/and ([g (in-list got)] [e (in-list expected)])
         (match tolerance
           ['() (equal? g e)]
           [(list within) (or (equal? g e)
                              (and (flonum? g) (flonum? e) (<= (abs (- g e)) within)))]))))

(define (selected-row? row)
  (match row
    [(list (? string?) (? Expr-ptr?) (? list?)) #t]
    [(list (? string?) (? Expr-ptr?) (? list?) (? real?)) #t]
    [_ #f]))

(define (check-selected-rows d rows aliased?)
  (define malformed (filter-not selected-row? rows))
  (unless (null? malformed)
    (with-check-info (['malformed-rows malformed])
      (fail-check)))
  (define-values (names exprs)
    (for/lists (names exprs) ([row (in-list rows)])
      (match-define (list name expr _ _ ...) row)
      (values name (if aliased? (alias expr name) expr))))
  (define selected (apply select d exprs))
  (unless (equal? (column-names selected) names)
    (with-check-info (['actual-names (column-names selected)] ['expected-names names])
      (fail-check)))
  (for ([row (in-list rows)])
    (match-define (list name _ expected tolerance ...) row)
    (define got (column selected name))
    (unless (cells-match? got expected tolerance)
      (with-check-info (['column name] ['actual got] ['expected expected])
        (fail-check)))))

(define-check (check-selected d rows)
  (check-selected-rows d rows #t))

(define-check (check-selected-as-is d rows)
  (check-selected-rows d rows #f))

(define (frame=? a b)
  (and (equal? (column-names a) (column-names b))
       (for/and ([name (in-list (column-names a))])
         (and (equal? (dtype (ref a #:columns name)) (dtype (ref b #:columns name)))
              (equal? (column a name) (column b name))))))

(define (cause-of message)
  (caddr (regexp-match #rx"^[^:]*: (failed to [^:]*: )?([^\n]*)" message)))

(define (one-file-pattern path)
  (define-values (dir name _) (split-path path))
  (build-path dir (regexp-replace #rx"^." (path->string name) "[&]")))

(define (keyword-of name)
  (string->keyword (symbol->string name)))

(define (dtypes-of df)
  (for/list ([name (in-list (column-names df))])
    (list name (dtype (ref df name)))))

(module+ test
  (require rackunit
           syntax/parse/define
           (for-syntax racket/base)
           (only-in compiler/find-exe find-exe)
           (only-in racket/dict dict-set in-dict)
           (only-in racket/file delete-directory/files file->string make-temporary-directory)
           (only-in racket/list append-map filter-map)
           (only-in racket/match match match* match-define)
           (only-in racket/port copy-port)
           (only-in racket/string string-join)
           (only-in polars/private/generic/core shape)
           (only-in polars/private/generic/reshape collect)
           (only-in polars/private/io-contracts size-max))

  (provide call-each-in-child call-in-child check-nul-names-round-trip check-readers-agree
           check-reads-like-every check-staged-write eager-and-scan eager-reader failure-infos
           glob-reader outcome-difference read-outcome scan-reader)

  (define (failure-infos thunk)
    (parameterize ([current-check-around (lambda (check) (check))])
      (with-handlers ([exn:test:check? exn:test:check-stack]) (thunk) '())))

  (define (read-outcome thunk)
    (with-handlers ([exn:fail? (lambda (e) (cause-of (exn-message e)))]) (thunk)))

  (define ((eager-reader read) path kvs)
    (apply-keywords read kvs path))
  (define ((glob-reader read) path kvs)
    (apply-keywords read (dict-set kvs '#:glob #t) (one-file-pattern path)))
  (define ((scan-reader scan collect) path kvs)
    (collect (apply-keywords scan kvs path)))
  (define (eager-and-scan read scan)
    (list (cons 'eager (eager-reader read)) (cons 'scan (scan-reader scan collect))))

  (define (check-nul-names-round-trip write-frame path readers check)
    (for ([n (in-list nul-names)])
      (write-frame (named-frame n '(1 2) "s" '("x" "y")) path)
      (for ([(kind read-with) (in-dict readers)])
        (check n read-with (format "~a ~s" kind n)))))

  (define (column-difference a b name)
    (define da (dtype (ref a name)))
    (define db (dtype (ref b name)))
    (cond
      [(equal? da db) (column-value-difference name (column a name) (column b name))]
      [else (format "column ~s: dtype ~s against ~s" name da db)]))

  (define (column-value-difference name as bs)
    (define row (for/first ([x (in-list as)] [y (in-list bs)] [i (in-naturals)]
                            #:unless (equal? x y))
                  i))
    (and row (format "column ~s, row ~a: ~e against ~e"
                     name row (list-ref as row) (list-ref bs row))))

  (define (frame-difference a b)
    (cond
      [(not (equal? (column-names a) (column-names b)))
       (format "columns ~s against ~s" (column-names a) (column-names b))]
      [(not (equal? (shape a) (shape b)))
       (format "shape ~s against ~s" (shape a) (shape b))]
      [else (for/or ([name (in-list (column-names a))]) (column-difference a b name))]))

  (define (outcome-difference a b)
    (match* (a b)
      [((? string?) (? string?)) (and (not (equal? a b)) "the errors differ")]
      [((? string?) _) "only the first raised"]
      [(_ (? string?)) "only the second raised"]
      [(_ _) (frame-difference a b)]))

  (define (describe-outcome outcome)
    (match outcome
      [(? string?) (format "raised: ~a" outcome)]
      [_ (format "shape ~s, dtypes ~s\n~a" (shape outcome) (dtypes-of outcome) outcome)]))

  (define-check (check-readers-agree* readers path kvs)
    (define outcomes
      (for/list ([reader (in-list readers)])
        (cons (car reader) (read-outcome (lambda () ((cdr reader) path kvs))))))
    (match-define (cons (cons first-label first) others) outcomes)
    (define differences
      (filter-map (lambda (other)
                    (define difference (outcome-difference first (cdr other)))
                    (and difference (format "~a against ~a: ~a" first-label (car other) difference)))
                  others))
    (unless (null? differences)
      (with-check-info* (cons (make-check-info 'disagreement
                                               (string-info (string-join differences "; ")))
                              (for/list ([outcome (in-list outcomes)])
                                (make-check-info (car outcome)
                                                 (string-info (describe-outcome (cdr outcome))))))
        fail-check)))

  (define-syntax-parser check-readers-agree
    [(_ readers:expr path:expr kvs:expr (~optional message:expr))
     (syntax/loc this-syntax (check-readers-agree* readers path kvs (~? message)))])

  (define (call-in-child form #:timeout [seconds 120] #:libraries [libraries '("polars")])
    (define-values (child out in err)
      (apply subprocess #f #f #f (find-exe)
             (append (append-map (lambda (library) (list "-l" library))
                                 (cons "racket/base" libraries))
                     (list "-e" (format "~s" form)))))
    (close-output-port in)
    (define texts (list (open-output-string) (open-output-string)))
    (define copiers
      (for/list ([from (list out err)] [to (in-list texts)])
        (thread (lambda () (copy-port from to) (close-input-port from)))))
    (define status
      (cond
        [(sync/timeout seconds child) (subprocess-status child)]
        [else (subprocess-kill child #t) 'timeout]))
    (for-each thread-wait copiers)
    (apply values status (map get-output-string texts)))

  (define child-run-marker "-- call-each-in-child --\n")

  (define (call-each-in-child requires forms
                              #:timeout [seconds 120] #:libraries [libraries '("polars")])
    (define thunks (for/list ([form (in-list forms)]) `(lambda () ,form)))
    (define-values (status output errors)
      (call-in-child
       `(let ([results (current-output-port)])
          (local-require (only-in racket/port open-output-nowhere) ,@requires)
          (write (parameterize ([current-output-port (open-output-nowhere)])
                   (for/list ([run (in-list (list ,@thunks))])
                     (begin0 (run)
                             (write-string ,child-run-marker (current-error-port))
                             (flush-output (current-error-port)))))
                 results))
       #:timeout seconds
       #:libraries libraries))
    (define sections (regexp-split (regexp-quote child-run-marker) errors))
    (define completed (sub1 (length sections)))
    (define results (and (eqv? status 0) (= completed (length forms)) (read-all output)))
    (define runs
      (match* (results sections)
        [((? list?) (list sections ... "")) #:when (= (length results) (length forms))
         (map list results sections)]
        [(_ _) #f]))
    (values status runs completed errors))

  (define (read-all text)
    (define in (open-input-string text))
    (with-handlers ([exn:fail? (lambda (e) #f)])
      (define value (read in))
      (and (eof-object? (read in)) value)))

  (define-check (check-child-runs requires forms expected)
    (define-values (status runs completed errors)
      (call-each-in-child requires forms #:libraries '()))
    (define actual (list status runs completed))
    (with-check-info (['actual actual] ['expected expected] ['stderr errors])
      (unless (equal? actual expected)
        (fail-check))))

  (check-child-runs '() '() '(0 () 0))
  (check-child-runs '()
                    '((begin (display "(5)") (newline) 3)
                      (begin (write-string "w\n" (current-error-port)) 'x))
                    '(0 ((3 "") (x "w\n")) 2))
  (check-child-runs '() '(1 (car '()) 3) (list 1 #f 1))
  (check-child-runs '() '(1 (exit 3)) (list 3 #f 1))
  (check-child-runs '()
                    `((begin (write-string ,child-run-marker (current-error-port)) 1))
                    (list 0 #f 2))
  (check-child-runs '((only-in racket/list first)) '((first '(2)) (lambda () 1)) (list 0 #f 2))

  (define huge-counts (list (expt 2 62) size-max))

  (define (check-reads-like-every label every read-with)
    (for ([n (in-list huge-counts)])
      (check-true (frame=? (read-with n) every) (format "~a at ~a" label n))))

  (define char-device #o020000)

  (define (check-staged-write write! read ext df)
    (define dir (make-temporary-directory "rkt-polars-staged-~a"))
    (define (named stem) (format "~a.~a" stem ext))
    (define (failure cause)
      (pregexp (format "^~a: failed to write [^ ]+ to [^:]*: cannot create file: ~a"
                       (object-name write!) cause)))
    (define (check-replaced path)
      (write! df path)
      (check-true (frame=? (read path) df) (format "~a" path)))
    (define real (scratch-file dir (named "real") "OLD"))
    (define link (build-path dir (named "link")))
    (make-file-or-directory-link (named "real") link)
    (check-replaced link)
    (check-true (link-exists? link))
    (check-true (frame=? (read real) df))
    (define locked (scratch-file dir (named "locked") "OLD"))
    (file-or-directory-permissions locked #o444)
    (unless (memq 'write (file-or-directory-permissions locked))
      (define listing (directory-list dir))
      (check-exn (failure "Permission denied") (lambda () (write! df locked)))
      (check-equal? (file->string locked) "OLD")
      (check-equal? (directory-list dir) listing))
    (define private (scratch-file dir (named "private") "OLD"))
    (file-or-directory-permissions private #o600)
    (check-replaced private)
    (check-equal? (file-or-directory-permissions private 'bits) #o600)
    (write! df "/dev/null")
    (check-equal? (bitwise-and (hash-ref (file-or-directory-stat "/dev/null") 'mode) #o170000)
                  char-device)
    (check-replaced (build-path dir (named (make-string (- 249 (string-length ext)) #\x))))
    (define sub (build-path dir "sub"))
    (make-directory sub)
    (check-exn (failure "it is a directory$") (lambda () (write! df sub)))
    (check-equal? (staging-files dir) '())
    (check-equal? (directory-list sub) '())
    (delete-directory/files dir))

  (let ([frame (dataframe [x '(1.0 2.0)])])
    (define (failed-on thunk)
      (for/list ([info (in-list (failure-infos thunk))]
                 #:when (memq (check-info-name info)
                              '(column actual-names malformed-rows)))
        (check-info-name info)))
    (for ([passing (list (lambda () (check-selected frame (list (list "y" (col "x") '(1.0 2.0)))))
                         (lambda () (check-selected frame (list (list "y" (col "x") '(1.0 2.05) 0.1))))
                         (lambda ()
                           (check-selected-as-is frame (list (list "x" (col "x") '(1.0 2.0))))))])
      (check-equal? (failed-on passing) '()))
    (for ([planted
           (list (lambda () (check-selected frame (list (list "y" (col "x") '(1.0 3.0)))))
                 (lambda () (check-selected frame (list (list "y" (col "x") '(1.0 2.5) 0.1))))
                 (lambda () (check-selected frame (list (list "y" (col "x") '(1 2)))))
                 (lambda () (check-selected frame (list (list "y" (col "x") '(1 2) 0.1))))
                 (lambda () (check-selected frame (list (list "y" (col "x") '(1.0)))))
                 (lambda () (check-selected-as-is frame (list (list "y" (col "x") '(1.0 2.0)))))
                 (lambda () (check-selected frame (list (list "y" (col "x")))))
                 (lambda () (check-selected frame (list (list 'y (col "x") '(1.0 2.0)))))
                 (lambda ()
                   (check-selected frame (list (list "y" (col "x") '(1.0 2.0) 0.1 0.2)))))]
          [failure '(column column column column column actual-names
                     malformed-rows malformed-rows malformed-rows)])
      (check-equal? (failed-on planted) (list failure)))))
