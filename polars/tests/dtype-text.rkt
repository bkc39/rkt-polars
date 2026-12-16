#lang racket/base

(module+ test
  (require rackunit
           (only-in racket/match match-define)
           (only-in polars/private/dtype-text dtype->text dtype-datum? text->dtype)
           (only-in polars/tests/test-helpers nested-dtype-samples))

  (define flat-datums
    `(boolean int8 int16 int32 int64 uint8 uint16 uint32 uint64 float32 float64 string binary
      binary-offset date time null categorical unknown
      (datetime nanoseconds #f) (datetime microseconds "Europe/London") (duration milliseconds)
      (decimal 10 2) (decimal 38 0) (enum) (enum a b)
      (enum ,@(map string->symbol '("x y" "\"" "\\" "" "\u0000"))) (struct)))

  (for ([datum (in-list flat-datums)])
    (check-true (dtype-datum? datum) (format "~s" datum))
    (check-equal? (text->dtype (dtype->text datum) 'series-dtype) datum (format "~s" datum)))

  (for ([sample (in-list (nested-dtype-samples 300))])
    (match-define (list spelling canonical) sample)
    (check-true (dtype-datum? canonical) (format "~s" canonical))
    (check-equal? (text->dtype (dtype->text canonical) 'series-dtype) canonical
                  (format "~s" spelling)))

  (define texts
    '("int64"
      "binary-offset"
      "unknown"
      "(list int64)"
      "(array (array int64 3) 2)"
      "(array int64 0)"
      "(struct)"
      "(struct (\"a\" int64) (\"first name\" (list string)))"
      "(struct (\"\" null) (\"\u0000\" boolean) (\"x\r\ny\" date) (\"\\\"\\\\\" time))"
      "(struct (\"λ😀\" (datetime microseconds \"Europe/London\")))"
      "(list (datetime nanoseconds #f))"
      "(list (duration microseconds))"
      "(list (decimal 10 2))"
      "(list (enum))"
      "(list (enum \"a\" \"b c\" \"\\\"\" \"\u0000\"))"
      "(list (struct (\"k\" (list int32))))"))
  (for ([text (in-list texts)])
    (check-equal? (dtype->text (text->dtype text 'series-dtype)) text text))

  (check-equal? (dtype->text `(struct ("a\"b\\c"
                                        (enum ,(string->symbol "\"") ,(string->symbol "\\")))))
                "(struct (\"a\\\"b\\\\c\" (enum \"\\\"\" \"\\\\\")))")
  (check-equal? (text->dtype "(list (enum \"a\" \"b c\"))" 'series-dtype)
                `(list (enum a ,(string->symbol "b c"))))
  (check-equal? (text->dtype "(struct (\"a\" (list (enum \"x\"))))" 'series-dtype)
                '(struct ("a" (list (enum x)))))

  (for ([text (in-list '("" "(list int64" "(list  int64)" "(list int64) " "(list i64)"
                         "(array int64 -1)" "(array int64 01)" "(struct (a int64))" "(enum a)"
                         "(datetime microseconds zoned)" "(list . int64)" "#0=(list #0#)"
                         "(struct (\"a\\nb\" int64))" "#t" "(list int64)(list int64)"
                         "(array int64 1.5)" "|int64|" "(decimal 10 2 3)" "(list #&int64)"))])
    (check-exn (regexp (string-append "^cast: libcompat sent a malformed dtype text: "
                                      (regexp-quote (format "~s" text)) "$"))
               (lambda () (text->dtype text 'cast))
               text))

  (for ([v (in-list '(i64 (list i64) (struct (a int64)) (struct ("a")) (array int64 -1)
                      (datetime microseconds zoned) (datetime weeks #f) (enum "a") (list)))])
    (check-false (dtype-datum? v) (format "~s" v))))
