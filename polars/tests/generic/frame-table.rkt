#lang racket/base

(require (for-syntax racket/base)
         (only-in racket/file file->value)
         (only-in racket/list append-map remove-duplicates splitf-at)
         (only-in racket/match == match match-lambda)
         (only-in racket/runtime-path define-runtime-path)
         (only-in racket/string string-contains?)
         (only-in rackunit check-exn)
         (only-in polars column-names dataframe? dtype ref series->list series-name)
         (only-in polars/tests/generic/nested-fixtures record-value)
         (only-in polars/tests/test-helpers read-manual who-prefix))

(provide columns-of make-runner manual-definitions manual-runner read-record recorded-columns
         refusal-checker)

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
  (check-exn (lambda (e)
               (and (regexp-match? (who-prefix who) (exn-message e))
                    (string-contains? (exn-message e) carried)))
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

(define (manual-definitions path)
  (let definitions ([form (read-manual path)])
    (match form
      [(list 'define (? symbol? name) value) (list (list name value))]
      [(list 'define-enum name _ ...) (list (list name #f))]
      [(list parts ...) (append-map definitions parts)]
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
