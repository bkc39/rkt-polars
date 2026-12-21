#lang racket/base

(module+ test
  (require rackunit
           (for-syntax racket/base)
           racket/match
           (only-in racket/file file->string file->value find-files)
           (only-in racket/format ~s)
           (only-in racket/list append-map filter-not flatten remove-duplicates take)
           (only-in racket/path file-name-from-path find-relative-path path-only simple-form-path)
           (only-in racket/string non-empty-string?)
           (only-in setup/getinfo get-info/full)
           (only-in threading ~>)
           (only-in ffi/unsafe _fun _int64 _pointer _void cast function-ptr ptr-ref ptr-set!)
           (only-in polars/private/resource
                    _str _str-list _str/null with-raw-buffer with-release with-release-pool
                    with-releases)
           (only-in (submod polars/private/resource internal)
                    str-block->string str-block->strings string->str-block strings->str-block)
           (only-in polars/tests/gc-pressure call-with-collections)
           (only-in polars/tests/generic/test-fixtures nul-names)
           (only-in polars/tests/test-helpers
                    module-text polars-dir polars-sources read-source with-planted-sources))

  (define released '())
  (define (release! tag) (set! released (cons tag released)))

  (set! released '())
  (check-equal? (with-release ([a 'a release!] [b 'b release!]) (list a b)) '(a b))
  (check-equal? released '(a b))

  (set! released '())
  (check-exn #rx"boom"
             (lambda () (with-release ([a 'a release!]) (error 'test "boom"))))
  (check-equal? released '(a))

  (set! released '())
  (check-equal? (let/ec k (with-release ([a 'a release!]) (k 'escaped) 'not-reached))
                'escaped)
  (check-equal? released '(a))

  (set! released '())
  (check-equal? (with-release ([a #f release!] [b 'b release!]) (list a b)) '(#f b))
  (check-equal? released '(b))

  (set! released '())
  (check-equal? (let ([v 1]) (with-release ([v (add1 v) release!]) v)) 2)
  (check-equal? released '(2))

  (check-equal? (let ([words 3])
                  (with-raw-buffer ([words words _int64])
                    (ptr-set! words _int64 2 7)
                    (ptr-ref words _int64 2)))
                7)

  (set! released '())
  (check-equal? (with-release ([a 'a release!]) (set! a 'z) a) 'z)
  (check-equal? released '(a))

  (set! released '())
  (check-equal? (with-release ([a 'a (lambda (v) (release! (list a v)))]) 'ok) 'ok)
  (check-equal? released '((a a)))

  (set! released '())
  (check-equal? (with-release ([a 1 release!] [b (add1 a) release!]) b) 2)
  (check-equal? released '(1 2))

  (set! released '())
  (check-exn #rx"^test: b$"
             (lambda () (with-release ([a 'a release!] [b (error 'test "b") release!]) 'not-reached)))
  (check-equal? released '(a))

  (define (check-one-shot who expected-value expected-released run)
    (set! released '())
    (define re-enter #f)
    (match-define (cons value read-name)
      (call-with-continuation-prompt
       (lambda ()
         (run (lambda () (call-with-composable-continuation (lambda (k) (set! re-enter k))))))))
    (check-equal? value expected-value)
    (check-equal? (read-name) #f)
    (check-equal? released expected-released)
    (check-exn (regexp (format "^~a: cannot re-enter the extent after its release$" who))
               (lambda () (call-with-continuation-prompt (lambda () (re-enter #f)))))
    (check-equal? released expected-released))

  (check-one-shot 'with-release 'a '(a)
                  (lambda (pause)
                    (with-release ([a 'a release!])
                      (pause)
                      (cons a (lambda () a)))))

  (set! released '())
  (check-equal? (let ([tags 10])
                  (with-releases ([tags ([i (in-range 2)]) (+ tags i) release!]) tags))
                '(10 11))

  (set! released '())
  (check-equal? (with-releases ([tags ([i (in-range 3)]) (* 10 i) release!]) tags) '(0 10 20))
  (check-equal? released '(0 10 20))

  (set! released '())
  (check-exn #rx"at 2"
             (lambda ()
               (with-releases ([tags ([i (in-range 3)])
                                     (if (= i 2) (error 'test "at ~a" i) i)
                                     release!])
                 tags)))
  (check-equal? released '(0 1))

  (set! released '())
  (check-exn #rx"boom"
             (lambda () (with-releases ([tags ([i (in-range 2)]) i release!]) (error 'test "boom"))))
  (check-equal? released '(0 1))

  (set! released '())
  (check-equal? (let/ec k (with-releases ([tags ([i (in-range 2)]) i release!]) (k 'escaped)))
                'escaped)
  (check-equal? released '(0 1))

  (set! released '())
  (check-equal? (with-releases ([tags ([i (in-list '())]) i release!]) tags) '())
  (check-equal? released '())

  (define ((release-raising-on n) tag)
    (release! tag)
    (when (eqv? tag n) (error 'test "release ~a" tag)))

  (set! released '())
  (check-exn #rx"release 2"
             (lambda ()
               (with-releases ([tags ([i (in-range 4)]) i (release-raising-on 2)]) tags)))
  (check-equal? released '(0 1 2 3))

  (set! released '())
  (check-equal? (with-releases ([pairs ([i (in-range 4)] #:when (even? i) [j (in-range 1)])
                                       (cons i j)
                                       release!])
                  pairs)
                '((0 . 0) (2 . 0)))
  (check-equal? released '((0 . 0) (2 . 0)))

  (set! released '())
  (check-equal? (with-release-pool ([own release!]) (list (own 'a) (own 'b))) '(a b))
  (check-equal? released '(a b))

  (set! released '())
  (check-exn #rx"boom"
             (lambda () (with-release-pool ([own release!]) (own 'a) (error 'test "boom"))))
  (check-equal? released '(a))

  (set! released '())
  (check-exn #rx"release 1"
             (lambda ()
               (with-release-pool ([own (release-raising-on 1)])
                 (for ([i (in-range 3)]) (own i)))))
  (check-equal? released '(0 1 2))

  (check-one-shot 'with-releases '(0 1) '(0 1)
                  (lambda (pause)
                    (with-releases ([tags ([i (in-range 2)]) i release!])
                      (pause)
                      (cons tags (lambda () tags)))))

  (check-one-shot 'with-release-pool 'b '(a b)
                  (lambda (pause)
                    (with-release-pool ([own release!])
                      (own 'a)
                      (pause)
                      (cons (own 'b) (lambda () own)))))

  (set! released '())
  (define escaped-own (with-release-pool ([own release!]) (own 'a) own))
  (check-equal? released '(a))
  (check-exn #rx"^with-release-pool: cannot own a value after its extent's release$"
             (lambda () (escaped-own 'b)))
  (check-equal? released '(a))

  (check-equal? (with-raw-buffer ([words 3 _int64])
                  (for ([i (in-range 3)]) (ptr-set! words _int64 i (* 10 i)))
                  (for/list ([i (in-range 3)]) (ptr-ref words _int64 i)))
                '(0 10 20))
  (check-equal? (with-raw-buffer ([empty 0 _int64]) 'zero-length-ok) 'zero-length-ok)

  (define str-lists
    (list '() '("") nul-names '("é" "東京 😀" "" "abcdefgh" "abcdefghi")
          (for/list ([i (in-range 300)]) (format "column ~a é 東京 😀" i))))
  (define-values (str-blocks block-collections)
    (call-with-collections
     (lambda ()
       (for*/list ([_ (in-range 200)] [xs (in-list str-lists)])
         (cons (strings->str-block xs) (map string->str-block xs))))))
  (check > block-collections 0)
  (collect-garbage)
  (check-equal? (for/list ([built (in-list str-blocks)])
                  (cons (str-block->strings (car built)) (map str-block->string (cdr built))))
                (for*/list ([_ (in-range 200)] [xs (in-list str-lists)]) (cons xs xs)))

  (define called-back '())
  (define ((call-back read) block)
    (collect-garbage)
    (set! called-back (cons (and block (read block)) called-back)))
  (define read-strings (function-ptr (call-back str-block->strings) (_fun _pointer -> _void)))
  (define read-string (function-ptr (call-back str-block->string) (_fun _pointer -> _void)))
  (define call-with-str-list (cast read-strings _pointer (_fun _str-list -> _void)))
  (define call-with-str (cast read-string _pointer (_fun _str -> _void)))
  (define call-with-str/null (cast read-string _pointer (_fun _str/null -> _void)))
  (for ([xs (in-list str-lists)])
    (call-with-str-list xs)
    (for-each call-with-str xs))
  (define (list-block-read xs)
    (match xs
      ['() #f]
      [_ xs]))
  (check-equal? (reverse called-back)
                (for*/list ([xs (in-list str-lists)]
                            [read (in-list (cons (list-block-read xs) xs))])
                  read))
  (set! called-back '())
  (call-with-str-list (list #"bytes" (string->path "a/path") "東京"))
  (call-with-str #"a\0b")
  (call-with-str/null #f)
  (call-with-str/null "x")
  (check-equal? (reverse called-back) '(("bytes" "a/path" "東京") "a\0b" #f "x"))
  (check-exn #rx"^_str-list: contract violation\n  expected: utf-8-name/c\n  given: 'b"
             (lambda () (call-with-str-list '("a" b))))
  (check-exn #rx"^_str-list: contract violation\n  expected: \\(listof utf-8-name/c\\)"
             (lambda () (call-with-str-list 'b)))
  (check-exn #rx"^_str: contract violation\n  expected: utf-8-name/c\n  given: #\"\\\\377\""
             (lambda () (call-with-str #"\377")))
  (check-exn #rx"^_str: contract violation" (lambda () (call-with-str/null 'b)))
  (check-equal? (reverse called-back) '(("bytes" "a/path" "東京") "a\0b" #f "x"))

  (define resource-module (simplify-path (build-path polars-dir "private" "resource.rkt")))
  (define raw-allocation #px"\\((?:malloc|free)\\s")
  (define (offenders pattern sources)
    (for/list ([f (in-list sources)]
               #:unless (equal? f resource-module)
               #:when (regexp-match? pattern (file->string f)))
      f))
  (check-equal? (offenders raw-allocation (polars-sources)) '()
                "raw malloc/free outside polars/private/resource.rkt: use with-raw-buffer")

  (define (forms-in datum)
    (cond
      [(and (pair? datum) (eq? (car datum) 'quote)) '()]
      [(list? datum) (cons datum (append-map forms-in datum))]
      [(pair? datum) (append-map forms-in (let spread ([p datum])
                                            (if (pair? p) (cons (car p) (spread (cdr p))) (list p))))]
      [(vector? datum) (append-map forms-in (vector->list datum))]
      [else '()]))

  (define (pointer-ctype? type aliases)
    (match type
      [(? symbol?)
       (or (memq type aliases)
           (regexp-match? #px"^_(?:string|bytes|path|file|symbol|gcpointer|racket|scheme)(?:[*/]\\S*)?$"
                          (symbol->string type)))]
      [(list* 'make-ctype base _) (pointer-ctype? base aliases)]
      [_ #f]))

  (define (pointer-aliases forms [ctype? pointer-ctype?])
    (let grow ([aliases '()])
      (define more
        (for/list ([form (in-list forms)]
                   #:when (match form
                            [(list 'define (? symbol? name) type)
                             (and (not (memq name aliases)) (ctype? type aliases))]
                            [_ #f]))
          (cadr form)))
      (if (null? more) aliases (grow (append more aliases)))))

  (define (pointer-stores forms aliases)
    (define (pointer? type) (pointer-ctype? type aliases))
    (for/list ([form (in-list forms)]
               #:when (match form
                        [(list* (or '_list '_vector '_ptr) (or 'i 'io) type _) (pointer? type)]
                        [(list* (or '_array '_array/list '_array/vector '_box) type _) (pointer? type)]
                        [(list* '_list-struct types) (ormap pointer? types)]
                        [(list* 'define-cstruct _ (? list? fields) _)
                         (for/or ([field (in-list fields)])
                           (match field
                             [(list* _ type _) (pointer? type)]
                             [_ #f]))]
                        [(list* (or 'define-series-constructors 'define-compat-opt) _ type _)
                         (pointer? type)]
                        [_ #f]))
      form))

  (define (offending-forms data)
    (define forms (append-map forms-in data))
    (pointer-stores forms (pointer-aliases forms)))
  (check-equal? (offending-forms
                 '((define _name _string/utf-8) (define _held (make-ctype _name #f #f))
                   (_list i _held) (_vector io _bytes) (_ptr i _path) (_array _file 2)
                   (_box _symbol) (_list-struct _int _gcpointer)
                   (define-cstruct _S ((n _int) (s _string)))
                   (define-cstruct _T ([r _racket]))
                   (define-series-constructors str _string* "")
                   (define-compat-opt Name _held #:datum values)))
                '((_list i _held) (_vector io _bytes) (_ptr i _path) (_array _file 2) (_box _symbol)
                  (_list-struct _int _gcpointer) (define-cstruct _S ((n _int) (s _string)))
                  (define-cstruct _T ((r _racket))) (define-series-constructors str _string* "")
                  (define-compat-opt Name _held #:datum values)))
  (check-equal? (offending-forms
                 '((_fun _string _bytes -> _void) (_list i _Expr-ptr) (_list o _string 3)
                   (_list i _string-list) (define-cstruct _P ((p _pointer)))
                   (define-compat-opt YMD _YMD #:datum ymd->date)
                   (define (f _string) (_list i _int)) '(_list i _string)))
                '())

  (define (source-forms sources)
    (for/list ([f (in-list sources)])
      (cons f (forms-in (read-source f)))))
  (define (pointer-store-offenders file-forms)
    (define aliases (pointer-aliases (append-map cdr file-forms)))
    (for*/list ([file+forms (in-list file-forms)]
                [form (in-list (pointer-stores (cdr file+forms) aliases))])
      (list (car file+forms) form)))
  (define polars-forms (source-forms (polars-sources)))
  (check > (length polars-forms) 30)
  (check-equal? (pointer-store-offenders polars-forms)
                '()
                "a string or Racket object stored by address in Racket memory: use _str-list")

  (define c-string-blocks '(_c-string _c-string/null))
  (define c-string-ctype-name
    #px"^_(?:string(?:[*/]\\S*)?|bytes/nul-terminated|path|file|symbol)$")
  (define (c-string-ctype? type aliases)
    (match type
      [(? symbol?)
       (and (not (memq type c-string-blocks))
            (or (memq type aliases)
                (memq type '(_rsstring _c-string-result _string-list))
                (regexp-match? c-string-ctype-name (symbol->string type))))]
      [(list* 'make-ctype base _) (c-string-ctype? base aliases)]
      [_ #f]))
  (define (c-string-types datum aliases)
    (remove-duplicates (filter (lambda (type) (c-string-ctype? type aliases)) (flatten datum))))
  (define (c-string-crossing form aliases)
    (match form
      [(list* (or '_fun 'define-series-constructors) _) (c-string-types form aliases)]
      [(list* 'define-compat _ (and (cons (not '_fun) _) type) _) (c-string-types type aliases)]
      [_ '()]))
  (define (c-string-crossings file-forms)
    (define aliases (pointer-aliases (append-map cdr file-forms) c-string-ctype?))
    (for*/list ([file+forms (in-list file-forms)]
                [form (in-list (cdr file+forms))]
                [type (in-list (c-string-crossing form aliases))])
      (list (car file+forms) type)))
  (check-equal? (c-string-crossings (source-forms (polars-sources #:dirs '("private"))))
                '()
                "a C string crosses: use _str, _str-list, _rsstr, _rsstr-list or _c-string")
  (with-planted-sources (root ["private/planted.rkt"
                               (module-text
                                '(define-compat x (_fun _pointer -> _rsstring))
                                '(define-compat y (_fun _pointer -> (r : _rsstring) -> r))
                                '(define-series-constructors s _rsstring "")
                                ''(_fun -> _rsstring)
                                '(define-compat z (_fun _pointer -> _string))
                                '(define-compat w (_fun _pointer -> (r : _string/utf-8) -> r))
                                '(define-compat v (_fun -> _string*/utf-8) #:c-id v)
                                '(define-compat u (_fun _Series-ptr _size -> _c-string-result))
                                '(define-compat t (_csv-fun -> _string/utf-8))
                                '(define-compat a (_fun _string -> _void))
                                '(define-syntax-parse-rule (_planted-fun)
                                   (_fun _c-string (n : _string/utf-8) -> _void))
                                '(define-compat c (_fun _string*/utf-8 _path -> _void))
                                '(define-series-constructors t _symbol "")
                                '(define-compat l
                                   (_fun _string/locale _string/latin-1 _bytes/nul-terminated
                                         -> _void))
                                '(define _name _string/utf-8)
                                '(define _held (make-ctype _name #f #f))
                                '(define-compat aliased (_fun _held -> _void))
                                '(define-compat listed (_fun _string-list -> _void))
                                '(define-reasoned in-reasoned
                                   (define-compat nested-reasoned (_csv-fun _string-list -> _void)))
                                '(begin (define-compat nested-begin (_fun _string-list -> _void)))
                                '(define-syntax-parser nested-parser
                                   [(_) #'(_fun _string-list -> _void)])
                                '(define-compat kept
                                   (_fun _c-string _c-string/null _str _str-list _bytes
                                         -> _void)))])
    (define planted (simplify-path (build-path root "private" "planted.rkt")))
    (check-equal? (c-string-crossings (source-forms (polars-sources root #:dirs '("private"))))
                  (for/list ([type '(_rsstring _rsstring _rsstring _string _string/utf-8
                                     _string*/utf-8 _c-string-result _string/utf-8 _string
                                     _string/utf-8 _string*/utf-8 _path _symbol _string/locale
                                     _string/latin-1 _bytes/nul-terminated _held _string-list
                                     _string-list _string-list _string-list)])
                    (list planted type))))

  (define planted-text
    (format "#lang racket/base\n(define (planted-buffer) (~a 16))\n~s"
            'malloc '(define planted-type (_list i _string))))
  (with-planted-sources (root ["tests/planted.rkt" planted-text]
                              ["tests/resource.rkt" (format "#lang racket/base\n(~a 16)" 'malloc)])
    (define planted-sources (polars-sources root))
    (define (planted name) (simplify-path (build-path root "tests" name)))
    (check-equal? (sort (offenders raw-allocation planted-sources) path<?)
                  (sort (list (planted "planted.rkt") (planted "resource.rkt")) path<?))
    (check-equal? (pointer-store-offenders (source-forms planted-sources))
                  (list (list (planted "planted.rkt") '(_list i _string)))))

  (define (test-submodules forms)
    (for/list ([form (in-list forms)]
               #:when (match form
                        [(list* (or 'module 'module* 'module+) 'test _) #t]
                        [_ #f]))
      form))
  (define (inline-test-offenders sources)
    (for/list ([f (in-list sources)]
               #:unless (null? (test-submodules (forms-in (read-source f)))))
      f))
  (check-equal? (inline-test-offenders (polars-sources #:dirs '("private")))
                '()
                "a test submodule under polars/private: move it to the mirrored file under polars/tests")
  (with-planted-sources (root ["private/bracket.rkt" "#lang racket/base\n[module+ test 1]"]
                              ["private/spaced.rkt" "#lang racket/base\n( module+ test 2)"]
                              ["private/split.rkt" "#lang racket/base\n(module+\n  test 3)"]
                              ["private/star.rkt" "#lang racket/base\n(module* test #f 4)"]
                              ["private/nested.rkt"
                               "#lang racket/base\n(module+ internal (module test racket/base 5))"]
                              ["private/mentions.rkt"
                               (string-append "#lang racket/base\n;; (module+ test)\n"
                                              "#| (module+ test) |#\n#;(module+ test)\n"
                                              "(define s \"(module+ test)\")\n(module+ test-x 6)")])
    (check-equal? (map (lambda (f) (let-values ([(_dir name _must-be-dir?) (split-path f)])
                                     (path->string name)))
                       (sort (inline-test-offenders (polars-sources root #:dirs '("private")))
                             path<?))
                  '("bracket.rkt" "nested.rkt" "spaced.rkt" "split.rkt" "star.rkt")))

  (define (internal-submodule? form)
    (match form
      [(list* 'module+ 'internal _) #t]
      [_ #f]))
  (define (early-internal-offenders sources)
    (for/list ([f (in-list sources)]
               #:when (match (read-source f)
                        [`(module ,_ ,_ (#%module-begin ,before ... ,_))
                         (ormap internal-submodule? before)]
                        [_ #f]))
      f))
  (check-equal? (early-internal-offenders (polars-sources))
                '()
                "(module+ internal ...) is not the module's last form: move it to the end")
  (with-planted-sources (root ["private/early.rkt"
                               (module-text '(module+ internal (provide f)) '(define (f) 1))]
                              ["private/last.rkt"
                               (module-text '(define (f) 1) '(module+ internal (provide f)))]
                              ["private/none.rkt" (module-text '(define (f) 1))]
                              ["private/empty.rkt" (module-text)])
    (check-equal? (map (lambda (f) (path->string (file-name-from-path f)))
                       (early-internal-offenders (polars-sources root #:dirs '("private"))))
                  '("early.rkt")))

  (define (spec-inner spec)
    (match spec
      [(list 'prefix-in _ inner) (list inner)]
      [(list (or 'rename-in 'only-in 'except-in) inner _ ...) (list inner)]
      [(list (or 'for-syntax 'for-template 'for-label 'combine-in) specs ...) specs]
      [(list (or 'for-meta 'for-space 'only-meta-in 'only-space-in 'relative-in) _ specs ...) specs]
      [_ #f]))
  (define (spec-modules spec)
    (match (spec-inner spec)
      [#f (list spec)]
      [inners (append-map spec-modules inners)]))
  (define (required-modules form)
    (match form
      [(list (or 'require 'local-require) specs ...) (append-map spec-modules specs)]
      [(list (or 'lazy-require 'lazy-require-syntax) (list mods _) ...) mods]
      [(list 'dynamic-require (or (list 'quote mod) (? string? mod)) _ ...) (list mod)]
      [_ '()]))
  (define (collection-file name)
    (match name
      ["polars" "main.rkt"]
      [(regexp #rx"^polars/(.+?)(?:\\.rkt)?$" (list _ file)) (string-append file ".rkt")]
      [_ #f]))
  (define (package-file mod dir root)
    (match mod
      [(? symbol?) (collection-file (symbol->string mod))]
      [(list 'lib (? string? name)) (collection-file name)]
      [(or (? string? file) (list 'file (? string? file)))
       (~> (build-path dir file) simplify-path (find-relative-path root _) path->string)]
      [(list* 'submod inner _) (package-file inner dir root)]
      [_ #f]))
  (define (layer-3-file? file)
    (and file (regexp-match? #rx"^(?:private/generic(?:/|\\.rkt$)|main\\.rkt$)" file)))
  (define (layer-1-sources root)
    (define private (~> root (build-path "private") simple-form-path path->directory-path))
    (for/list ([f (in-list (polars-sources root #:dirs '("private")))]
               #:when (~> f simple-form-path path-only (equal? private))
               #:unless (equal? (file-name-from-path f) (string->path "generic.rkt")))
      f))
  (define (layer-3-requires file root)
    (define dir (~> file simple-form-path path-only))
    (for*/list ([form (in-list (forms-in (read-source file)))]
                [mod (in-list (required-modules form))]
                #:when (layer-3-file? (package-file mod dir (simple-form-path root))))
      mod))
  (define (layering-offenders root)
    (for/list ([f (in-list (layer-1-sources root))]
               #:unless (null? (layer-3-requires f root)))
      (path->string (file-name-from-path f))))
  (check-not-false (member "foreign.rkt" (map (lambda (f) (path->string (file-name-from-path f)))
                                              (layer-1-sources polars-dir))))
  (check-equal? (layering-offenders polars-dir)
                '()
                "a module directly under polars/private requires polars/private/generic")
  (with-planted-sources
      (root ["private/generic.rkt" (module-text '(require polars/private/generic/core))]
            ["private/plain.rkt" (module-text '(require polars/private/generic/dtype))]
            ["private/only.rkt"
             (module-text '(require (only-in polars/private/generic/dtype dtype-spec?)))]
            ["private/relative.rkt" (module-text '(require (prefix-in g: "generic/dtype.rkt")))]
            ["private/up.rkt" (module-text '(require "../private/generic/dtype.rkt"))]
            ["private/submodule.rkt"
             (module-text '(module+ internal
                             (require (only-in (submod polars/private/generic/dtype internal) x))))]
            ["private/local.rkt"
             (module-text '(define (f) (local-require (for-syntax "./generic/x.rkt")) 1))]
            ["private/aggregator.rkt" (module-text '(require polars/private/generic))]
            ["private/aggregator-file.rkt" (module-text '(require "generic.rkt"))]
            ["private/lib.rkt" (module-text '(require (lib "polars/private/generic.rkt")))]
            ["private/main.rkt" (module-text '(require polars))]
            ["private/main-path.rkt" (module-text '(require polars/main))]
            ["private/main-file.rkt" (module-text '(require (file "../main.rkt")))]
            ["private/lazy.rkt"
             (module-text '(require racket/lazy-require)
                          '(lazy-require [polars/private/generic/core (series)]))]
            ["private/dynamic.rkt"
             (module-text '(define (f) (dynamic-require 'polars/private/generic/core 'series)))]
            ["private/dynamic-file.rkt"
             (module-text '(define (f) (dynamic-require "generic/core.rkt" 'series)))]
            ["private/comment.rkt"
             "#lang racket/base\n;; polars/private/generic/dtype\n(require polars/private/foreign)"]
            ["private/mentions.rkt"
             (module-text '(require polars/private/foreign polars/private/generics
                                    (submod "." internal) "generic-util.rkt")
                          '(define m 'polars/private/generic/dtype)
                          '(define s "generic/dtype.rkt")
                          '(define (f name) (dynamic-require name 'series)))])
    (check-equal? (sort (layering-offenders root) string<?)
                  '("aggregator-file.rkt" "aggregator.rkt" "dynamic-file.rkt" "dynamic.rkt"
                    "lazy.rkt" "lib.rkt" "local.rkt" "main-file.rkt" "main-path.rkt" "main.rkt"
                    "only.rkt" "plain.rkt" "relative.rkt" "submodule.rkt" "up.rkt")))

  (define (facade-option form key)
    (match (member key form)
      [(list _ value _ ...) value]
      [#f '()]))
  (define (part-module part)
    (match part
      [(list 'except-in mod _ ...) mod]
      [mod mod]))
  (define (part-hidden part)
    (match part
      [(list 'except-in _ names ...) names]
      [_ '()]))
  (define (export-names mod [hidden '()])
    (module-declared? mod #t)
    (define-values (variables syntaxes) (module->exports mod))
    (for*/list ([phase (in-list (append variables syntaxes))]
                [export (in-list (cdr phase))]
                #:unless (and (eqv? (car phase) 0) (memq (car export) hidden)))
      (cons (car phase) (car export))))
  (define (sorted-exports exports)
    (sort (remove-duplicates exports) string<? #:key ~s))
  (for ([facade (in-list '(foreign expr))])
    (define mod (string->symbol (format "polars/private/~a" facade)))
    (define form
      (for/first ([form (in-list (forms-in (read-source
                                            (build-path polars-dir "private"
                                                        (format "~a.rkt" facade)))))]
                  #:when (match form
                           [(cons 'define-facade _) #t]
                           [_ #f]))
        form))
    (define hidden (facade-option form '#:hide))
    (check-equal? (sorted-exports (export-names mod))
                  (sorted-exports
                   (for*/list ([part (in-list (facade-option form '#:parts))]
                               [export (in-list (export-names (part-module part)
                                                              (append (part-hidden part) hidden)))])
                     export))
                  (format "~a.rkt does not export its parts' names" facade))
    (define hidden-internal (facade-option form '#:hide-internal))
    (check-equal? (sorted-exports (export-names `(submod ,mod internal)))
                  (sorted-exports
                   (for*/list ([part (in-list (facade-option form '#:internal-parts))]
                               [export (in-list (export-names `(submod ,part internal)
                                                              hidden-internal))])
                     export))
                  (format "~a.rkt's internal does not export its parts' internal names" facade)))

  (define package-dir (simple-form-path polars-dir))
  (define (package-relative path)
    (path->string (find-relative-path package-dir (simple-form-path path))))
  (define (included-sections in)
    (define form
      (parameterize ([read-accept-reader #t] [read-accept-lang #t])
        (read in)))
    (let walk ([datum form])
      (match datum
        [(list 'include-section (? string? section)) (list section)]
        [(cons head tail) (append (walk head) (walk tail))]
        [_ '()])))
  (define (manual-chapters file)
    (define-values (dir _name _must-be-dir?) (split-path file))
    (cons (package-relative file)
          (append-map (lambda (included) (manual-chapters (build-path dir included)))
                      (call-with-input-file file included-sections))))
  (check-equal? (included-sections
                 (open-input-string (string-append "#lang scribble/manual\n"
                                                   "@;@include-section[\"off.scrbl\"]\n"
                                                   "@include-section[\"on.scrbl\"]\n")))
                '("on.scrbl")
                "a commented-out include is not part of the manual")
  (match-define (cons manual-root manual-included)
    (manual-chapters (build-path package-dir "scribblings" "polars.scrbl")))
  (check-equal? (sort (map package-relative
                           (find-files (lambda (p) (regexp-match? #rx"[.]scrbl$" p))
                                       (build-path package-dir "scribblings")))
                      string<?)
                (sort (cons manual-root manual-included) string<?)
                "a .scrbl outside the manual's include tree, whose examples raco test would not run")
  (check-equal? (sort ((get-info/full package-dir) 'test-omit-paths (lambda () '())) string<?)
                (sort manual-included string<?)
                "test-omit-paths is not every chapter polars.scrbl includes: an example runs twice")

  (define (definition-name spec)
    (match spec
      [(cons head _) (definition-name head)]
      [_ spec]))
  (define dynamic-wind-name (string->symbol "dynamic-wind"))
  (define (prefixed prefix name)
    (string->symbol (string-append (symbol->string prefix) (symbol->string name))))
  (define (import-names spec)
    (match spec
      [(list 'prefix-in (? symbol? prefix) inner)
       (map (lambda (name) (prefixed prefix name)) (import-names inner))]
      [(list 'rename-in inner renames ...)
       (for/list ([name (in-list (import-names inner))])
         (match (assq name (filter pair? renames))
           [(list _ (? symbol? new)) new]
           [_ name]))]
      [(list 'only-in inner picks ...)
       (for*/list ([name (in-list (import-names inner))]
                   [pick (in-list picks)]
                   #:when (match pick
                            [(== name) #t]
                            [(list (== name) (? symbol?)) #t]
                            [_ #f]))
         (match pick
           [(list _ new) new]
           [_ name]))]
      [(app spec-inner (? list? inners)) (append-map import-names inners)]
      [_ (list dynamic-wind-name)]))
  (define (dynamic-wind-names datum)
    (define (requires datum)
      (match datum
        [(list (or 'require 'local-require) specs ...) (append-map import-names specs)]
        [(? list?) (append-map requires datum)]
        [_ '()]))
    (remove-duplicates (cons dynamic-wind-name (requires datum))))
  (define (quoted? form)
    (match form
      [(list 'quote _) #t]
      [_ #f]))
  (define (without-planted-modules datum)
    (match datum
      [(list 'module-text forms ...)
       (cons 'module-text (map without-planted-modules (filter-not quoted? forms)))]
      [(? list?) (map without-planted-modules datum)]
      [_ datum]))
  (define (dynamic-wind-owners datum)
    (define names (dynamic-wind-names datum))
    (define (walk datum owner)
      (match datum
        [(? symbol? name) #:when (memq name names) (list owner)]
        [(list* 'define spec body) (walk-all (cons spec body) (or owner (definition-name spec)))]
        [(cons _ _) (walk-all datum owner)]
        [(box content) (walk content owner)]
        [(? hash?) (walk-all (for*/list ([(key value) (in-hash datum)]
                                         [part (in-list (list key value))])
                               part)
                             owner)]
        [(? vector?) (walk-all (vector->list datum) owner)]
        [(? prefab-struct-key) (walk-all (cdr (vector->list (struct->vector datum))) owner)]
        [_ '()]))
    (define (walk-all data owner)
      (match data
        [(cons head tail) (append (walk head owner) (walk-all tail owner))]
        ['() '()]
        [_ (walk data owner)]))
    (walk datum #f))
  (define (dynamic-wind-sites-in root)
    (define (under-root file) (simplify-path (build-path root file)))
    (define (audited-source f)
      (if (equal? f (under-root "tests/resource.rkt"))
          (without-planted-modules (read-source f))
          (read-source f)))
    (for*/list ([f (in-list (polars-sources root))]
                #:unless (equal? f (under-root "private/resource.rkt"))
                [owner (in-list (dynamic-wind-owners (audited-source f)))])
      (list (path->string (find-relative-path root f)) owner)))
  (define (well-formed-entry? entry)
    (match entry
      [(list (? string?) (? symbol?) (? non-empty-string?)) #t]
      [_ #f]))
  (define (malformed-dynamic-wind-entries entries)
    (filter-not well-formed-entry? entries))
  (define (entry-sites entries)
    (map (lambda (entry) (take entry 2)) (filter well-formed-entry? entries)))
  (define (sites-less sites less)
    (for/fold ([sites sites]) ([site (in-list less)])
      (remove site sites)))
  (define (unlisted-dynamic-winds sites entries)
    (sites-less sites (entry-sites entries)))
  (define (stale-dynamic-wind-entries sites entries)
    (sites-less (entry-sites entries) sites))
  (define (in-site-order sites)
    (sort sites string<? #:key (lambda (site) (format "~s" site))))

  (define dynamic-wind-entries
    (file->value (build-path polars-dir "tests" "dynamic-wind-sites.rktd")))
  (define polars-dynamic-winds (dynamic-wind-sites-in (simplify-path polars-dir)))
  (check-equal? (malformed-dynamic-wind-entries dynamic-wind-entries) '()
                "an entry of dynamic-wind-sites.rktd is (file definition reason)")
  (check-equal? (unlisted-dynamic-winds polars-dynamic-winds dynamic-wind-entries) '()
                (string-append "dynamic-wind outside polars/private/resource.rkt: pair the resource "
                               "with with-release, with-releases, with-raw-buffer or "
                               "with-release-pool, or list the site in dynamic-wind-sites.rktd"))
  (check-equal? (stale-dynamic-wind-entries polars-dynamic-winds dynamic-wind-entries) '()
                "an entry of dynamic-wind-sites.rktd names no dynamic-wind of its own")
  (define planted-entries
    '(("tests/listed.rkt" call-with-x "a reason")
      ("tests/twice.rkt" twice "a reason")
      ("tests/applied.rkt" applied "a reason")
      ("tests/duplicate.rkt" once "a reason")
      ("tests/duplicate.rkt" once "the same site again")
      ("tests/stale.rkt" gone "a reason")
      ("tests/top.rkt" #f "outside any definition")
      ("tests/listed.rkt" "other" "a string for a definition")))
  (with-planted-sources
      (root ["private/hit.rkt" (module-text '(define (f) (dynamic-wind void void void)))]
            ["private/resource.rkt" (module-text '(define (f) (dynamic-wind void void void)))]
            ["tests/resource.rkt"
             (module-text '(define (f) (dynamic-wind void void void))
                          '(define planted (module-text '(dynamic-wind void void void)))
                          '(define (h t)
                             ((dynamic-require (quote racket/base) (quote dynamic-wind)) void t void))
                          '(define (u) (module-text (list (quote dynamic-wind)))))]
            ["tests/prefixed.rkt"
             (module-text '(require (prefix-in base: racket/base))
                          '(define (f t) (base:dynamic-wind void t void)))]
            ["tests/local-require.rkt"
             (module-text '(define (f t)
                             (local-require (prefix-in r- racket/base))
                             (r-dynamic-wind void t void)))]
            ["tests/meta-space.rkt"
             (module-text '(require (only-meta-in 0 (prefix-in m- racket/base))
                                    (for-space s (prefix-in s- racket/base))
                                    (only-space-in s (prefix-in o- racket/base)))
                          '(define (m t) (m-dynamic-wind void t void))
                          '(define (s t) (s-dynamic-wind void t void))
                          '(define (o t) (o-dynamic-wind void t void)))]
            ["tests/renamed.rkt"
             (module-text '(require (rename-in racket/base [dynamic-wind dw]))
                          '(define (f t) (dw void t void)))]
            ["tests/only-renamed.rkt"
             (module-text '(require (only-in racket/base [dynamic-wind wind]))
                          '(define (f t) (wind void t void)))]
            ["tests/nested-prefix.rkt"
             (module-text '(require (prefix-in a: (rename-in racket/base [dynamic-wind dw])))
                          '(define (f t) (a:dw void t void)))]
            ["tests/top.rkt" (module-text '(dynamic-wind void void void))]
            ["tests/reference.rkt"
             (module-text '(define g (lambda () (apply dynamic-wind (list void void void)))))]
            ["tests/nested.rkt"
             (module-text '(module+ test (define ((h) x) (let () (dynamic-wind void x void)))))]
            ["tests/listed.rkt"
             (module-text '(define (call-with-x x) (define r (dynamic-wind void x void)) r)
                          '(define (other) (dynamic-wind void void void))
                          '(define (defaulted [w dynamic-wind]) w)
                          '(define (keyworded #:w [w dynamic-wind]) w)
                          '(define ((curried [w dynamic-wind]) x) x))]
            ["tests/literals.rkt"
             (module-text '(define boxed #&(dynamic-wind void void void))
                          '(define hashed #hash((k . (dynamic-wind void void void))))
                          '(define hash-keyed #hash(((dynamic-wind void void void) . v)))
                          '(define prefab #s(key (dynamic-wind void void void))))]
            ["tests/twice.rkt"
             (module-text '(define (twice x) (dynamic-wind void x void) (dynamic-wind void x void)))]
            ["tests/applied.rkt"
             (module-text '(define (applied x)
                             (dynamic-wind void x void)
                             (apply dynamic-wind (list void x void))))]
            ["tests/quoted.rkt" (module-text '(define program '(dynamic-wind void void void)))]
            ["tests/duplicate.rkt" (module-text '(define (once x) (dynamic-wind void x void)))]
            ["tests/stale.rkt" (module-text '(define (gone) 1))]
            ["tests/mentions.rkt"
             (string-append (module-text '(define s "(dynamic-wind void void void)")
                                         '(define dynamic-winds 1))
                            ";; (dynamic-wind void void void)\n"
                            "#| (dynamic-wind void void void) |#\n"
                            "#;(dynamic-wind void void void)\n")])
    (define planted-sites (dynamic-wind-sites-in root))
    (check-equal? (in-site-order (unlisted-dynamic-winds planted-sites planted-entries))
                  '(("private/hit.rkt" f) ("tests/applied.rkt" applied)
                    ("tests/listed.rkt" curried) ("tests/listed.rkt" defaulted)
                    ("tests/listed.rkt" keyworded) ("tests/listed.rkt" other)
                    ("tests/literals.rkt" boxed) ("tests/literals.rkt" hash-keyed)
                    ("tests/literals.rkt" hashed) ("tests/literals.rkt" prefab)
                    ("tests/local-require.rkt" f) ("tests/meta-space.rkt" m)
                    ("tests/meta-space.rkt" o) ("tests/meta-space.rkt" s)
                    ("tests/nested-prefix.rkt" #f) ("tests/nested-prefix.rkt" f)
                    ("tests/nested.rkt" h) ("tests/only-renamed.rkt" #f)
                    ("tests/only-renamed.rkt" #f) ("tests/only-renamed.rkt" f)
                    ("tests/prefixed.rkt" f) ("tests/quoted.rkt" program) ("tests/reference.rkt" g)
                    ("tests/renamed.rkt" #f) ("tests/renamed.rkt" #f) ("tests/renamed.rkt" f)
                    ("tests/resource.rkt" f) ("tests/resource.rkt" h) ("tests/resource.rkt" u)
                    ("tests/top.rkt" #f) ("tests/twice.rkt" twice)))
    (check-equal? (in-site-order (stale-dynamic-wind-entries planted-sites planted-entries))
                  '(("tests/duplicate.rkt" once) ("tests/stale.rkt" gone)))
    (check-equal? (malformed-dynamic-wind-entries planted-entries)
                  '(("tests/top.rkt" #f "outside any definition")
                    ("tests/listed.rkt" "other" "a string for a definition"))))

  (define (who-variant-plain-names file)
    (define root `(file ,(path->string file)))
    (for*/list ([mod (in-list (list root `(submod ,root internal)))]
                #:when (module-declared? mod #t)
                [phase+exports (in-list (call-with-values (lambda () (module->exports mod)) append))]
                [export (in-list (cdr phase+exports))]
                [name (in-value (symbol->string (car export)))]
                #:when (regexp-match? #rx"/who$" name))
      (string->symbol (regexp-replace #rx"/who$" name ""))))
  (define (plain-uses form names)
    (match form
      [(list (or 'require 'provide 'quote) _ ...) '()]
      [(? symbol? name) (if (memq name names) (list name) '())]
      [(cons head rest) (append (plain-uses head names) (plain-uses rest names))]
      [_ '()]))
  (define (module-exports file)
    (define root `(file ,(path->string file)))
    (for*/list ([mod (in-list (list root `(submod ,root internal)))]
                #:when (module-declared? mod #t)
                [phase+exports (in-list (call-with-values (lambda () (module->exports mod)) append))]
                [export (in-list (cdr phase+exports))])
      (car export)))
  (define reasoned-families
    `((define-group-by-agg . ,(lambda (agg) (string->symbol (format "dataframe-group-by-~a" agg))))
      (define-series-scalar-op . ,values)))
  (define (reasoned-names form)
    (define own
      (match form
        [(list* (or 'call/foreign-error 'call/polars-reason) (list 'quote (? symbol? who)) _)
         (list who)]
        [(list* 'define-reasoned (cons (? symbol? name) _) _) (list name)]
        [(list* (? symbol? (app (lambda (head) (assq head reasoned-families)) (cons _ named)))
                (? symbol? arg)
                _)
         (list (named arg))]
        [_ '()]))
    (append own
            (match form
              [(? list?) (append-map reasoned-names form)]
              [(cons head rest) (append (reasoned-names head) (reasoned-names rest))]
              [_ '()])))
  (define (exported-reasoned-names file)
    (define exports (module-exports file))
    (for/list ([name (in-list (reasoned-names (read-source file)))]
               #:when (memq name exports))
      name))
  (define generic-sources (polars-sources #:dirs '("private/generic")))
  (define low-level-sources
    (for/list ([file (in-list (polars-sources #:dirs '("private")))]
               #:unless (member file generic-sources))
      file))
  (check-equal? (reasoned-names '(define (series-frob s)
                                   (call/foreign-error 'series-frob (lambda () s) "x")))
                '(series-frob))
  (check-equal? (reasoned-names '((define-group-by-agg median)
                                  (define-series-scalar-op series-add-i32 _int32)
                                  (define-syntax-parse-rule (define-group-by-agg agg:id)
                                    (define (name df) (call/polars-reason 'name df)))))
                '(dataframe-group-by-median series-add-i32 dataframe-group-by-agg:id name))
  (check-not-false (memq 'dataframe-group-by-sum
                         (exported-reasoned-names
                          (build-path polars-dir "private" "dataframe-ops.rkt"))))
  (check-not-false (memq 'series-add-i32
                         (exported-reasoned-names
                          (build-path polars-dir "private" "series-ops.rkt"))))
  (check-equal? (reasoned-names '((define-reasoned (series-twiddle s) #:who-variant t/who)
                                  (call/polars-reason who (lambda () s))
                                  (f call/foreign-error 'series-not-a-call)))
                '(series-twiddle))
  (define who-plain-names
    (remove-duplicates (append (append-map who-variant-plain-names (polars-sources #:dirs '("private")))
                               (append-map exported-reasoned-names low-level-sources))))
  (check-not-false (memq 'series-head who-plain-names))
  (check-not-false (memq 'series-std who-plain-names))
  (check-equal? (plain-uses '(define (spread s op)
                               (if (eq? op 'std) series-std (series-var s)))
                            '(series-std series-var))
                '(series-std series-var))
  (check-equal? (plain-uses '((require series-std) (provide series-var) 'series-std (f 'series-var))
                            '(series-std series-var))
                '())
  (check-not-false (memq 'series-sort who-plain-names))
  (for ([blind-spot (in-list '((rename-in ((require (rename-in m [series-std sd])) (sd s)))
                               (prefix-in ((require (prefix-in m: m)) (m:series-std s)))
                               (literal-who ((define (sd s) (call/polars-reason 'sd s)) (sd s)))))])
    (match-define (list spot program) blind-spot)
    (check-equal? (plain-uses program '(series-std)) '() (format "the law is blind to ~a" spot)))
  (check-true (module-declared? 'polars #t))
  (check-equal? (for*/list ([phase+exports (in-list (call-with-values
                                                     (lambda () (module->exports 'polars))
                                                     append))]
                            [export (in-list (cdr phase+exports))]
                            #:when (regexp-match? #rx"/who$" (symbol->string (car export))))
                  (car export))
                '())
  (check-equal? (for*/list ([file (in-list generic-sources)]
                            [name (in-list (plain-uses (read-source file)
                                                       (remq* (module-exports file)
                                                              who-plain-names)))])
                  (list (path->string (file-name-from-path file)) name))
                '()))
