#lang racket/base

(module+ test
  (require rackunit
           (only-in racket/contract/base flat-contract-predicate)
           (only-in racket/match match-define)
           (only-in polars/private/compat-dtype dtype-short-names)
           (only-in polars/private/dtype-spelling
                    cast-target/c dtype-aliases dtype-spec? dtype-spec->text flat-dtype-spec?
                    nested-dtype-spec? normalize-dtype)
           (only-in polars/tests/test-helpers nested-dtype-samples))

  (for ([(short canonical) (in-hash dtype-short-names)])
    (check-equal? (hash-ref dtype-aliases short) canonical)
    (check-equal? (hash-ref dtype-aliases canonical) canonical)
    (check-equal? (normalize-dtype short) canonical)
    (check-equal? (normalize-dtype canonical) canonical))
  (for ([canonical (in-list '(date time datetime categorical null))])
    (check-equal? (normalize-dtype canonical) canonical))
  (for ([spec (in-list '((datetime nanoseconds) (datetime microseconds #f) (duration milliseconds)
                         (datetime milliseconds "Europe/Brussels") (enum a b) (enum)))])
    (check-true (dtype-spec? spec))
    (check-equal? (normalize-dtype spec) spec))
  (for ([v (in-list '(f65 binary (duration days) (datetime microseconds "")
                      (datetime microseconds "a\u0000b") (enum a a) "int32"))])
    (check-false (dtype-spec? v)))
  (check-exn #rx"^normalize-dtype: unsupported dtype 'f65$" (lambda () (normalize-dtype 'f65)))
  (check-exn #rx"^series: unsupported dtype 'f65$" (lambda () (normalize-dtype 'f65 'series)))
  (define cast-target? (flat-contract-predicate cast-target/c))
  (for ([dtype (in-list '(f64 float64 i32 str bool binary null duration date time categorical
                          datetime (datetime milliseconds) (datetime microseconds #f)
                          (duration nanoseconds) (enum a b) (datetime microseconds "Nope/Zone")
                          (decimal 10 2) (decimal 1 0) (decimal 38 38) (list (decimal 10 2))
                          (struct [a (array (decimal 38 0) 2)])))])
    (check-true (cast-target? dtype) (format "~s" dtype)))
  (for ([dtype (in-list '(f65 float decimal (decimal 0 0) (decimal 39 0) (decimal 5 6) (decimal 5 -1)
                          (decimal 5.0 2) (decimal 5) (decimal 5 2 1) (enum a a) "f64"
                          (datetime microseconds todo-timezone) nope (duration milliseconds "UTC")
                          (duration ms x y z) (datetime microseconds "a\u0000b")))])
    (check-false (cast-target? dtype) (format "~s" dtype)))

  (check-false (dtype-spec? '(decimal 10 2)))
  (check-true (dtype-spec? '(list (decimal 10 2))))
  (check-true (dtype-spec? '(list int32)))
  (check-true (cast-target? '(list int32)))
  (check-false (flat-dtype-spec? '(list int32)))
  (check-false (nested-dtype-spec? 'int32))
  (check-true (dtype-spec? '(list binary)))
  (check-true (dtype-spec? '(list duration)))
  (check-true (dtype-spec? '(struct [a i64] [b (list str)])))
  (check-false (dtype-spec? '(struct [a i64] ["a" str])))
  (for ([v (in-list '((list i65) (array i64 -1) (array i64 1.5) (array i64)
                      (struct [a i64] ["a" str]) (struct (a)) (struct [5 i64]) (list) (list i64 i64)
                      (list (datetime microseconds ""))
                      (struct [a (list (datetime microseconds "a\u0000b"))])
                      (list (enum a a)) (list (decimal 5 6)) (list decimal)
                      (list binary-offset) (list unknown)
                      (struct ["a" i64 i64]) (array i64 18446744073709551616) (list . i64)))])
    (check-false (dtype-spec? v) (format "~s" v))
    (check-false (cast-target? v) (format "~s" v))
    (check-exn (regexp (string-append "^cast: unsupported dtype "
                                      (regexp-quote (format "~v" v)) "$"))
               (lambda () (normalize-dtype v 'cast))))
  (check-equal? (normalize-dtype '(list (datetime microseconds "+01:00")))
                '(list (datetime microseconds "+01:00")))
  (check-equal? (normalize-dtype '(struct [a i64] ["b" (array (duration #f) 0)] [|c d| datetime]))
                '(struct ("a" int64) ("b" (array (duration microseconds) 0))
                         ("c d" (datetime microseconds #f))))
  (check-equal? (normalize-dtype '(list (datetime nanoseconds))) '(list (datetime nanoseconds #f)))
  (check-equal? (normalize-dtype '(list (enum a b))) '(list (enum a b)))
  (check-equal? (normalize-dtype '(struct)) '(struct))

  (for ([sample (in-list (nested-dtype-samples 300))])
    (match-define (list spelling canonical) sample)
    (check-true (nested-dtype-spec? spelling) (format "~s" spelling))
    (check-true (cast-target? spelling) (format "~s" spelling))
    (check-equal? (normalize-dtype spelling) canonical (format "~s" spelling))
    (check-equal? (normalize-dtype (normalize-dtype spelling)) canonical (format "~s" spelling))
    (check-true (dtype-spec? canonical) (format "~s" canonical)))

  (test-case "dtype-spec->text spells every cast target canonically"
    (for ([row (in-list '([i64 "int64"]
                          [datetime "(datetime microseconds #f)"]
                          [duration "(duration microseconds)"]
                          [(list duration) "(list (duration microseconds))"]
                          [binary "binary"]
                          [(decimal 10 2) "(decimal 10 2)"]
                          [(struct [a (list (decimal 38 0))])
                           "(struct (\"a\" (list (decimal 38 0))))"]
                          [(datetime milliseconds) "(datetime milliseconds #f)"]
                          [(datetime nanoseconds "UTC") "(datetime nanoseconds \"UTC\")"]
                          [(enum a b) "(enum \"a\" \"b\")"]
                          [(list (struct [a str] ["b" datetime]))
                           "(list (struct (\"a\" string) (\"b\" (datetime microseconds #f))))"]))])
      (match-define (list spec text) row)
      (check-equal? (dtype-spec->text spec) text (format "~s" spec)))))
