#lang racket/base

(require racket/contract/base
         rackunit
         (only-in racket/file file->value)
         (only-in racket/list filter-map)
         (only-in racket/match match match* match-define match-lambda)
         (only-in racket/string string-append* string-join)
         (only-in gregor
                  ->day ->hours ->minutes ->month ->nanoseconds ->seconds ->timezone ->year date
                  date? datetime datetime? moment moment?)
         (only-in gregor/period microseconds nanoseconds period?)
         (only-in gregor/time time time?)
         (only-in polars/private/bulk series->list)
         (only-in polars/private/foreign series-name)
         (only-in polars/private/generic/core dtype series?)
         (only-in polars/private/temporal period->nanoseconds)
         (only-in polars/tests/generic/test-fixtures polars-null polars-null?))

(provide alternative?
         audit-row-key
         check-audit
         class-reasons
         classify
         decode
         deviating-rows
         error-kind-class
         python-alternatives
         python-outcome
         python-row-outcome
         raised?
         read-deviations
         read-outcomes
         renamed?
         run-outcome
         series-outcome
         series-outcome?
         short-circuit-class
         string-format-class
         write-deviations
         (struct-out audit)
         (contract-out
          [recorder-verdict
           (-> (listof (list/c pair? (or/c symbol? #f) pair?)) (hash/c pair? (list/c symbol? pair?))
               boolean?
               (or/c (list/c 'unclassified (listof (list/c pair? #f pair?)))
                     (list/c 'unaccepted (listof unaccepted-row/c))
                     (list/c 'record (listof (list/c pair? symbol? pair?)))))]
          [unaccepted-report (-> (listof unaccepted-row/c) (hash/c pair? pair?) string?)]))

;; run-row gives a row's outcome and its error message where that names no operator, or #f;
;; classes holds a (list name reason holds?) each.
(struct audit (rows recorded-classes deviations deviations-path run-row classes))

(define (read-outcomes path)
  (match-define `((python-polars ,version) (series ,series-outcomes ...) (rows ,rows ...))
    (file->value path))
  (values version series-outcomes rows))

(define (read-deviations path)
  (match-define `((classes ,classes ...) (deviations ,rows ...)) (file->value path))
  (values classes
          (for/hash ([d (in-list rows)])
            (match-define (list op label side operand class got) d)
            (values (list op label side operand) (list class got)))))

(define (write-deviations path classes rows)
  (with-output-to-file path #:exists 'truncate
    (lambda ()
      (displayln "((classes")
      (for ([c (in-list classes)]) (printf "  ~s\n" c))
      (displayln " )")
      (displayln " (deviations")
      (for ([r (in-list rows)]) (printf "  ~s\n" r))
      (displayln " ))"))))

(define (audit-row-key row)
  (match-define (list op label side operand _ ...) row)
  (list op label side operand))

(define (decode v)
  (match v
    ['null polars-null]
    [(list 'date y m d) (date y m d)]
    [(list 'datetime y mo d h mi s ns) (datetime y mo d h mi s ns)]
    [(list 'moment y mo d h mi s ns zone) (moment y mo d h mi s ns #:tz zone)]
    [(list 'time h m s ns) (time h m s ns)]
    [(list 'duration-us n) (microseconds n)]
    [(list 'struct (list names vs) ...)
     (for/hash ([name (in-list names)] [x (in-list vs)])
       (values (string->immutable-string name) (decode x)))]
    [_ v]))

(define (encode v)
  (match v
    [(? polars-null?) 'null]
    [(? date?) (list 'date (->year v) (->month v) (->day v))]
    [(? moment?) (append (clock 'moment v) (list (->timezone v)))]
    [(? datetime?) (clock 'datetime v)]
    [(? time?) (list 'time (->hours v) (->minutes v) (->seconds v) (->nanoseconds v))]
    [(? hash?) (cons 'struct (for/list ([(name x) (in-hash v #t)]) (list name (encode x))))]
    [(? period?)
     (define ns (period->nanoseconds v))
     (if (zero? (remainder ns 1000)) (list 'duration-us (quotient ns 1000)) (list 'duration-ns ns))]
    [_ v]))

(define (clock tag v)
  (list tag (->year v) (->month v) (->day v) (->hours v) (->minutes v) (->seconds v)
        (->nanoseconds v)))

(define (encode-cell v dt)
  (match* (v dt)
    [((? polars-null?) _) 'null]
    [(_ (list 'list inner)) (for/list ([x (in-list v)]) (encode-cell x inner))]
    [(_ (list 'array inner _)) (for/list ([x (in-vector v)]) (encode-cell x inner))]
    [(_ (list 'struct (list names dtypes) ...))
     (for/list ([name (in-list names)] [field (in-list dtypes)])
       (list name (encode-cell (hash-ref v name) field)))]
    [(_ _) (encode v)]))

(define (series-outcome s)
  (define dt (dtype s))
  (list 'series (series-name s) dt (for/list ([v (in-list (series->list s))]) (encode-cell v dt))))

(define leaked #rx"operation failed|Resolved plan|/raw|->C|ptr|panicked")

(define (run-outcome whos thunk)
  (define names (map (compose1 regexp-quote symbol->string) whos))
  (define prefix (regexp (format "^(?:~a): " (string-join names "|"))))
  (with-handlers ([exn:fail?
                   (lambda (e)
                     (define message (exn-message e))
                     (values (list 'raises (if (exn:fail:contract? e) 'contract 'polars))
                             (and (not (and (regexp-match? prefix message)
                                            (not (regexp-match? leaked message))))
                                  message)))])
    (define result (thunk))
    (values (if (series? result) (series-outcome result) (list 'value (encode result))) #f)))

(define contract-classes '(TypeError ValueError OverflowError AttributeError))

(define python-outcome
  (match-lambda
    [(list 'raises class) (list 'raises (if (memq class contract-classes) 'contract 'polars))]
    [other other]))

(define (first-outcome row)
  (match-define (list _ _ _ _ (list _ out) _ ...) row)
  out)

(define (python-alternatives row)
  (match-define (list _ _ _ _ _ alternatives ...) row)
  (for/list ([a (in-list alternatives)])
    (match-define (list name out) a)
    (list name (python-outcome out))))

(define (python-row-outcome row)
  (python-outcome (first-outcome row)))

(define (alternative? row names got)
  (for/or ([a (in-list (python-alternatives row))])
    (match-define (list name outcome) a)
    (and (memq name names) (equal? outcome got))))

(define (raised? outcome)
  (match outcome
    [(list 'raises _) #t]
    [_ #f]))

(define (series-outcome? outcome)
  (match outcome
    [(list 'series _ _ _) #t]
    [_ #f]))

(define error-kind-class
  (list 'error-kind
        (string-append
         "both raise, but ours raises a polars error where Python raises a TypeError, ValueError, "
         "OverflowError or AttributeError, or the reverse")
        (lambda (row python got) (and (raised? python) (raised? got) (not (equal? python got))))))

(define string-format-class
  (list 'python-string-format
        "Python's str % x is printf-style formatting, so the series' __rmod__ never runs; ours raises"
        (lambda (row python got)
          (match* (row python)
            [((list 'mod _ 'left (or (? string?) (? symbol?)) _ ...) (list 'value (? string?)))
             (raised? got)]
            [(_ _) #f]))))

(define (short-circuit-class fixture-outcome)
  (list 'racket-short-circuit
        "and / or with a plain value on the left evaluate as Racket's and / or"
        (lambda (row python got) (equal? got (racket-logical row fixture-outcome)))))

(define (racket-logical row fixture-outcome)
  (match row
    [(list (or 'and 'or) _ 'left 'null _ ...) #f]
    [(list 'and _ 'left #f _ ...) '(value #f)]
    [(list 'and label 'left _ _ ...) (fixture-outcome label)]
    [(list 'or label 'left #f _ ...) (fixture-outcome label)]
    [(list 'or _ 'left operand _ ...) (list 'value operand)]
    [_ #f]))

(define (renamed? _row python got)
  (match* (python got)
    [((list 'series "literal" dtype cells) (list 'series "n" dtype cells)) #t]
    [(_ _) #f]))

(define (expected-outcome row deviations)
  (match (hash-ref deviations (audit-row-key row) #f)
    [(list _ got) got]
    [#f (python-row-outcome row)]))

(define (classify classes row got)
  (define python (python-row-outcome row))
  (for/or ([c (in-list classes)])
    (match-define (list name _ holds?) c)
    (and (holds? row python got) name)))

(define (class-reasons a)
  (for/list ([c (in-list (audit-classes a))])
    (match-define (list name reason _) c)
    (list name reason)))

(define (deviating-rows a)
  (match-define (audit rows _ _ _ run-row classes) a)
  (for*/list ([row (in-list rows)]
              [got (in-value (let-values ([(outcome _) (run-row row)]) outcome))]
              #:unless (equal? got (python-row-outcome row)))
    (list (audit-row-key row) (classify classes row got) got)))

(define (check-audit a)
  (match-define (audit rows recorded-classes deviations _ run-row classes) a)
  (define rows-by-key (for/hash ([row (in-list rows)]) (values (audit-row-key row) row)))
  (check-equal? (hash-count rows-by-key) (length rows))
  (check-equal? recorded-classes (class-reasons a))
  (for ([(key deviation) (in-hash deviations)])
    (match-define (list class got) deviation)
    (match (hash-ref rows-by-key key #f)
      [#f (fail (format "deviation ~s names no row" key))]
      [row
       (check-not-equal? got (python-row-outcome row)
                         (format "~s: the recorded outcome is Python's" key))
       (check-equal? (classify classes row got) class (format "~s: recorded as ~a" key class))]))
  (for*/list ([row (in-list rows)]
              [stray (in-value
                      (let-values ([(got stray) (run-row row)])
                        (check-equal? got (expected-outcome row deviations)
                                      (format "~s" (audit-row-key row)))
                        stray))]
              #:when stray)
    (list (audit-row-key row) stray)))

(define unaccepted-row/c
  (or/c (list/c pair? symbol? pair? (or/c #f pair?)) (list/c pair? #f #f (list/c symbol? pair?))))

(define (recorder-verdict deviating recorded accept?)
  (define unclassified (filter (match-lambda [(list _ class _) (not class)]) deviating))
  (define (unrecorded d)
    (match d
      [(list _ #f _) #f]
      [(list key class got)
       (define was (hash-ref recorded key #f))
       (and (not (equal? was (list class got))) (append d (list was)))]))
  (define now-deviating
    (for/hash ([d (in-list deviating)])
      (match-define (list key _ _) d)
      (values key #t)))
  (define vanished
    (for/list ([(key was) (in-hash recorded)]
               #:unless (hash-ref now-deviating key #f))
      (list key #f #f was)))
  (define moved (append (filter-map unrecorded deviating) vanished))
  (cond
    [(pair? unclassified) (list 'unclassified unclassified)]
    [(and (pair? moved) (not accept?)) (list 'unaccepted moved)]
    [else (list 'record deviating)]))

(define (unaccepted-report rows python-by-key)
  (define (report r)
    (match r
      [(list key #f #f was)
       (match (hash-ref python-by-key key #f)
         [#f (format "no longer an audit row: ~s\n  was: ~s\n" key was)]
         [python
          (format "no longer deviates: ~s\n  now: Python's ~s\n  was: ~s\n" key python was)])]
      [(list key class got was)
       (format "not recorded: ~s\n  now: ~s ~s\n  was: ~s\n" key class got was)]))
  (string-append*
   (append (map report rows)
           (list (format "~a rows differ from the record; rerun with --accept to update the record\n"
                         (length rows))))))
