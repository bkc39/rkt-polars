#lang racket/base

(require (for-syntax racket/base)
         (only-in file/gzip gzip-through-ports)
         (only-in gregor/private/moment-base make-moment)
         (only-in json write-json)
         (only-in polars/private/compat-dtype dtype-short-names)
         (only-in polars/private/native-location
                  current-native-platform library-file manifest-jsexpr)
         (only-in polars/private/resource with-release)
         (only-in racket/contract contract-name exn:fail:contract:blame?)
         (only-in racket/file
                  delete-directory/files display-to-file file->bytes make-directory*
                  make-temporary-directory)
         (only-in racket/list shuffle take)
         (only-in racket/match match-define)
         (only-in racket/path path-has-extension?)
         (only-in racket/port with-output-to-string)
         (only-in racket/runtime-path define-runtime-path)
         (only-in racket/string string-contains? string-prefix?)
         (only-in scribble/reader read-inside)
         syntax/parse/define)

(provide apply-keywords arity-refused-by contains-all? contract-refused-by contract-violation-of
         drops-during drops-once explain-failure gzip-file keyword-rejected? make-moment
         make-native-package! message-of
         module-text native-package-main not-utf-8-expected not-utf-8-names polars-dir
         nested-dtype-samples polars-sources read-manual read-source refusal refusal-misses refused
         raised-by scratch-file settle! staging-files
         who-prefix
         with-default-polars-format with-environment-variable with-native-collections
         with-planted-sources)

(define-runtime-path polars-dir "..")

(define (polars-sources [root polars-dir] #:dirs [dirs '("private" "tests")])
  (for*/list ([dir (in-list dirs)]
              [file (in-directory (build-path root dir))]
              #:when (path-has-extension? file #".rkt"))
    (simplify-path file)))

(define (read-source file)
  (parameterize ([read-accept-reader #t]
                 [read-accept-lang #t])
    (call-with-input-file file read)))

(define (read-manual path)
  (call-with-input-file path
    (lambda (in)
      (read-line in 'any)
      (read-inside in))))

(define (call-with-planted-sources files proc)
  (with-release ([root (make-temporary-directory "rkt-polars-audit-~a") delete-directory/files])
    (for ([dir (in-list '("private" "tests"))])
      (make-directory (build-path root dir)))
    (for ([file (in-list files)])
      (display-to-file (cdr file) (build-path root (car file))))
    (proc root)))

(define (call-with-environment-variable name value thunk)
  (define env (current-environment-variables))
  (define before (environment-variables-ref env name))
  (dynamic-wind (lambda () (environment-variables-set! env name value))
                thunk
                (lambda () (environment-variables-set! env name before))))

(define-syntax-parser with-environment-variable
  [(_ name:expr value:expr body:expr ...+)
   (syntax/loc this-syntax
     (call-with-environment-variable name value (lambda () body ...)))])

(define (call-with-default-polars-format thunk)
  (define env (current-environment-variables))
  (define saved
    (for/list ([name (in-list (environment-variables-names env))]
               #:when (regexp-match? #rx#"^POLARS_(?:FMT_|TABLE_WIDTH$)" name))
      (cons name (environment-variables-ref env name))))
  (dynamic-wind (lambda ()
                  (for ([pair (in-list saved)])
                    (environment-variables-set! env (car pair) #f)))
                thunk
                (lambda ()
                  (for ([pair (in-list saved)])
                    (environment-variables-set! env (car pair) (cdr pair))))))

(define-syntax-parser with-default-polars-format
  [(_ body:expr ...+)
   (syntax/loc this-syntax
     (call-with-default-polars-format (lambda () body ...)))])

(define (module-text #:lang [lang "racket/base"] . forms)
  (with-output-to-string
    (lambda ()
      (printf "#lang ~a\n" lang)
      (for-each writeln forms))))

(define-syntax-parser with-planted-sources
  [(_ (root:id [path:expr text:expr] ...) body:expr ...+)
   (syntax/loc this-syntax
     (call-with-planted-sources (list (cons path text) ...) (lambda (root) body ...)))])

(define (scratch-file dir name text)
  (define path (build-path dir name))
  (display-to-file text path #:exists 'replace)
  path)

(define ((contract-violation-of who) e)
  (and (exn:fail:contract:blame? e)
       (regexp-match? (regexp (format "^~a: contract violation" (regexp-quote (symbol->string who))))
                      (exn-message e))))

(define ((contract-refused-by who . parts) e)
  (and ((contract-violation-of who) e)
       (contains-all? (exn-message e) (cons "blaming: top-level" parts))))

(define ((arity-refused-by who) e)
  (and (exn:fail:contract:arity? e)
       (regexp-match? (who-prefix who) (exn-message e))))

(define (who-prefix who)
  (string-append "^" (regexp-quote (format "~a: " who))))

(define ((raised-by who . parts) e)
  (and (regexp-match? (who-prefix who) (exn-message e))
       (contains-all? (exn-message e) parts)))

(define (explain-failure who column)
  (regexp (string-append (who-prefix who) "not found: unable to find column "
                         (regexp-quote (format "~s" column)) "; valid columns: [[][^\n]*[]]$")))

(define (refused who given #:expected [expected "[^\n]*"])
  (regexp (string-append "^" (regexp-quote (format "~a: contract violation\n  expected: " who))
                         expected "\n  given: " (regexp-quote (format "~e" given)) "\n")))

(define not-utf-8-names (list (bytes 255) (bytes->path (bytes 255))))

(define not-utf-8-expected "[^\n]*utf-8\\?[^\n]*")

(define ((keyword-rejected? kw) e)
  (regexp-match? (regexp (string-append "does not expect an argument with given keyword\n"
                                        ".*given keyword: #:" (regexp-quote (keyword->string kw))
                                        "(?m:$)"))
                 (exn-message e)))

(define (message-of thunk)
  (with-handlers ([exn:fail? exn-message]) (thunk) #f))

(define (contains-all? text parts)
  (for/and ([part (in-list parts)])
    (string-contains? text part)))

(define (apply-keywords proc kvs . args)
  (define sorted (sort kvs keyword<? #:key car))
  (keyword-apply proc (map car sorted) (map cdr sorted) args))

(define (staging-files dir)
  (filter (lambda (name) (path-has-extension? name #".partial")) (directory-list dir)))

(define (gzip-file from to)
  (call-with-output-file to #:exists 'replace
    (lambda (out) (gzip-through-ports (open-input-bytes (file->bytes from)) out #f 0))))

(define (settle!)
  (for ([_ (in-range 4)])
    (collect-garbage)
    (sleep 0.1)))

(define (drops-once count drop make)
  (settle!)
  (define before (count))
  (drop (make))
  (settle!)
  (- (count) before))

(define (drops-during count thunk)
  (settle!)
  (define before (count))
  (thunk)
  (- (count) before))

(define-syntax-parse-rule (refusal who:expr contract:expr given:expr call:expr
                            (~optional (~and #:unblamed (~bind [blamed? #'#f]))
                                       #:defaults ([blamed? #'#t])))
  (list who contract given (lambda () call) blamed?))

(define (refusal-miss row)
  (match-define (list who contract given thunk blamed?) row)
  (define-values (refused? matches? end)
    (if blamed?
        (values exn:fail:contract:blame? string-prefix? "\n")
        (values exn:fail:contract? string=? "")))
  (define expected
    (format "~a: contract violation\n  expected: ~s\n  given: ~e~a"
            who (contract-name contract) given end))
  (define message (with-handlers ([refused? exn-message]) (thunk) #f))
  (and (not (and message (matches? message expected)))
       (list who given message)))

(define (refusal-misses rows)
  (filter values (map refusal-miss rows)))

(define (call-with-native-collections proc)
  (with-release ([root (make-temporary-directory "rkt-polars-native-~a") delete-directory/files])
    (parameterize ([current-library-collection-links (list #f)]
                   [current-library-collection-paths (cons root (current-library-collection-paths))]
                   [current-native-platform "x86_64-linux"])
      (proc root))))

(define-syntax-parser with-native-collections
  [(_ root:id body:expr ...+)
   (syntax/loc this-syntax
     (call-with-native-collections (lambda (root) body ...)))])

(define native-package-main
  (module-text '(require racket/runtime-path)
               '(provide native-libs-dir)
               '(define-runtime-path native-libs-dir "native-libs")))

(define (make-native-package! collects
                              #:package [package "polars-x86_64-linux"]
                              #:version [version "0.3"]
                              #:info-text [info-text (module-text #:lang "info"
                                                                  `(define version ,version))]
                              #:library [library "native bytes"]
                              #:manifest? [manifest? #t]
                              #:manifest-text [manifest-text #f]
                              #:main [main native-package-main])
  (define root (build-path collects package))
  (define libs (build-path root "native-libs"))
  (define manifest (build-path root "manifest.json"))
  (make-directory* libs)
  (display-to-file info-text (build-path root "info.rkt"))
  (display-to-file main (build-path root "main.rkt"))
  (when library
    (display-to-file library (build-path libs library-file)))
  (cond
    [manifest-text (display-to-file manifest-text manifest)]
    [manifest?
     (call-with-output-file* manifest
       (lambda (out) (write-json (manifest-jsexpr libs version "tree" "commit") out)))]
    [else (void)])
  root)

(define nested-dtype-leaves
  (append
   (for*/list ([short (in-list (sort (hash-keys dtype-short-names) symbol<?))]
               [spelling (in-list (list short (hash-ref dtype-short-names short)))])
     (cons spelling (hash-ref dtype-short-names short)))
   (for*/list ([unit (in-list '(nanoseconds microseconds milliseconds))]
               [pair (in-list `(((duration ,unit) . (duration ,unit))
                                ((duration ,unit #f) . (duration ,unit))
                                ((datetime ,unit) . (datetime ,unit #f))
                                ((datetime ,unit #f) . (datetime ,unit #f))
                                ((datetime ,unit "UTC") . (datetime ,unit "UTC"))
                                ((datetime ,unit "Europe/London")
                                 . (datetime ,unit "Europe/London"))))])
     pair)
   '((binary . binary) (date . date) (time . time) (null . null) (categorical . categorical)
     (duration . (duration microseconds)) (datetime . (datetime microseconds #f))
     ((datetime #f) . (datetime microseconds #f)) ((datetime none #f) . (datetime microseconds #f))
     ((enum a b) . (enum a b)))))

(define nested-field-names
  '("a" "b" "first name" "" "\u0000" "λ" "\U1F600" "\"" "\\" "x\ny"))

(define (field-spelling name)
  (define sym (string->symbol name))
  (define round-trips?
    (equal? sym (read (open-input-string (format "~s" sym)))))
  (if (and round-trips? (zero? (random 2))) sym name))

(define (random-element depth)
  (cond
    [(or (zero? depth) (zero? (random 3)))
     (match-define (cons spelling canonical)
       (list-ref nested-dtype-leaves (random (length nested-dtype-leaves))))
     (values spelling canonical)]
    [else (random-nested-dtype depth)]))

(define (random-nested-dtype depth)
  (case (random 3)
    [(0)
     (define-values (spelling canonical) (random-element (sub1 depth)))
     (values (list 'list spelling) (list 'list canonical))]
    [(1)
     (define width (random 5))
     (define-values (spelling canonical) (random-element (sub1 depth)))
     (values (list 'array spelling width) (list 'array canonical width))]
    [else
     (define names (take (shuffle nested-field-names) (random 4)))
     (define-values (spellings canonicals)
       (for/lists (spellings canonicals) ([name (in-list names)])
         (define-values (spelling canonical) (random-element (sub1 depth)))
         (values (list (field-spelling name) spelling) (list name canonical))))
     (values (cons 'struct spellings) (cons 'struct canonicals))]))

(define (nested-dtype-samples count)
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed 408)
    (for/list ([_ (in-range count)])
      (define-values (spelling canonical) (random-nested-dtype (add1 (random 4))))
      (list spelling canonical))))
