#lang racket/base

(module+ test
  (require rackunit
           (only-in racket/contract/base contract)
           (only-in racket/match match-define)
           (only-in polars/private/compat-dtype
                    ->compat-dtype CompatDType->list compat-dtype->datum datetime-zone/c
                    enum-dtype? make-CompatDType zoned-datetime-dtype?))

  (for ([tag (in-list '(20 21 22))])
    (check-eq? (compat-dtype->datum (make-CompatDType tag 0 0 3)) 'nested))

  (define (zone-refusal v)
    (with-handlers ([exn:fail:contract? exn-message])
      (contract datetime-zone/c v 'positive 'negative)
      #f))
  (for ([case (in-list '(((list (datetime microseconds "")) . "")
                          ((array (list (datetime milliseconds "a\u0000b")) 2) . "a\u0000b")
                          ((struct [a i64] [b (struct ["c" (datetime nanoseconds "")])]) . "")
                          ((struct [a (datetime microseconds "")]
                                   [b (datetime microseconds "a\u0000b")])
                           . "")))])
    (match-define (cons spelling zone) case)
    (check-regexp-match (regexp (string-append "time-zone-name/c\n  produced: "
                                               (regexp-quote (format "~e" zone)) "\n"))
                        (zone-refusal spelling)
                        (format "~s" spelling)))
  (for ([v (in-list '((list (datetime microseconds "UTC")) (struct) (struct (a)) (list) "x"
                      (array (datetime microseconds #f) 2) (struct [a (list i64)])))])
    (check-false (zone-refusal v) (format "~s" v)))

  (check-true (enum-dtype? '(enum)))
  (check-false (enum-dtype? '(enum a . b)))
  (check-exn #rx"^->compat-dtype: unsupported cast target '\\(datetime microseconds \"UTC\"\\)"
             (lambda () (->compat-dtype '(datetime microseconds "UTC"))))
  (for ([dtype (in-list '((duration milliseconds "UTC") (duration milliseconds x y z)))])
    (check-exn #rx"^->compat-dtype: unsupported cast target" (lambda () (->compat-dtype dtype))))
  (check-equal? (CompatDType->list (->compat-dtype '(duration milliseconds #f)))
                (CompatDType->list (->compat-dtype '(duration milliseconds))))
  (check-true (zoned-datetime-dtype? '(datetime nanoseconds "UTC")))
  (for ([v (list '(datetime nanoseconds "") '(datetime #f "UTC") '(datetime nanoseconds #f)
                 '(datetime nanoseconds UTC) '(datetime nanoseconds "UTC" x))])
    (check-false (zoned-datetime-dtype? v))))
