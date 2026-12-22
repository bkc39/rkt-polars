#lang racket/base

(require (for-syntax racket/base)
         (only-in racket/file file->value)
         (only-in racket/list append-map remove-duplicates splitf-at)
         (only-in racket/match == match match-define match-lambda)
         (only-in racket/path path-has-extension?)
         (only-in racket/runtime-path define-runtime-path)
         (only-in rackunit check-exn)
         (only-in polars column-names dataframe? dtype ref series->list series-name)
         (only-in polars/tests/generic/nested-fixtures record-value)
         (only-in polars/tests/test-helpers
                  contract-refused-by raised-by read-manual read-source))

(provide columns-of contract-refusal-checker make-runner manual-definitions manual-examples
         manual-runner read-record recorded-columns refusal-checker source-forms)

(define-runtime-path reference-path "../../scribblings/reference.scrbl")

(define (columns-of x)
  (define (column name s)
    (list name (dtype s) (series->list s)))
  (if (dataframe? x)
      (for/list ([name (in-list (column-names x))]) (column name (ref x name)))
      (list (column (series-name x) x))))

(define (read-record path)
  (make-immutable-hasheq (file->value path)))

(define (recorded-columns recorded name)
  (match (hash-ref recorded name)
    [(list (list names dtypes cells) ...)
     (for/list ([name (in-list names)] [d (in-list dtypes)] [vs (in-list cells)])
       (list name d (for/list ([v (in-list vs)]) (record-value v d))))]
    [_ #f]))

(define ((refusal-checker run) form who carried)
  (check-exn (raised-by who carried)
             (lambda () (run form))
             (format "~s" form)))

(define ((contract-refusal-checker run) form . parts)
  (match-define (cons who _) form)
  (check-exn (apply contract-refused-by who parts)
             (lambda () (run form))
             (format "~s" form)))

(define-namespace-anchor anchor)

(define (make-runner fixtures #:require [specs '()])
  (define namespace
    (parameterize ([current-namespace (namespace-anchor->empty-namespace anchor)])
      (namespace-require 'racket/base)
      (namespace-require 'polars)
      (for-each namespace-require specs)
      (for ([fixture (in-list fixtures)])
        (eval `(define ,@fixture)))
      (current-namespace)))
  (lambda (form) (eval form namespace)))

(define (source-forms path)
  (if (path-has-extension? path #".scrbl")
      (read-manual path)
      (match (read-source path)
        [(list 'module _ _ (list '#%module-begin forms ...)) forms])))

(define (definitions-in form)
  (match form
    [(list 'define (? symbol? name) value) (list (list name value))]
    [(list 'define (cons (? symbol? name) formals) body ...)
     (list (list name `(lambda ,formals ,@body)))]
    [(list 'define-enum name _ ...) (list (list name #f))]
    [(list parts ...) (append-map definitions-in parts)]
    [_ '()]))

(define (manual-definitions path [names #f])
  (define definitions (definitions-in (source-forms path)))
  (if names
      (filter (match-lambda [(list name _) (memq name names)]) definitions)
      definitions))

(define (example-body body)
  (match body
    [(list* (? keyword?) _ rest) (example-body rest)]
    [forms (map (match-lambda [(list 'eval:error form) form] [form form]) forms)]))

(define (manual-examples path)
  (let examples ([form (source-forms path)])
    (match form
      [(cons 'examples body) (example-body body)]
      [(list parts ...) (append-map examples parts)]
      [_ '()])))

;; A name the reference binds before the section stays bound, to #f: the manual's evaluator
;; cannot read it as a bare dataframe clause.
(define (manual-runner anchor first-column kept)
  (define-values (earlier section)
    (splitf-at (manual-definitions reference-path)
               (match-lambda
                 [(list (== anchor) (list 'dataframe (list (== first-column) _ ...) _ ...)) #f]
                 [_ #t])))
  (make-runner
   (append (map (match-lambda [(list name _) (list name #f)]) earlier)
           (filter (match-lambda [(list name _) (memq name kept)])
                   (remove-duplicates section #:key car)))))
