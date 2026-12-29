#lang racket/base

(module+ test
  (require rackunit
           (only-in gregor date)
           (only-in threading ~>)
           (only-in polars
                    cast col collect concat-list dataframe implode is-in lazy ref select
                    series series->list str->date)
           (only-in polars/private/warnings respell-warning))

  (define frame (dataframe [day '("2024-01-02" "2024-01-03")] [n '(0 1)]))

  (define (warned thunk)
    (define err (open-output-string))
    (parameterize ([current-error-port err]) (thunk))
    (get-output-string err))

  (define-check (check-warns thunk expected)
    (define actual (warned thunk))
    (with-check-info (['actual actual] ['expected expected])
      (unless (equal? actual expected) (fail-check))))

  (define to-date
    (string-append "casting a string to a date is deprecated and will be removed in Polars 2.0:"
                   " use str->date"))
  (define flat-is-in
    (string-append "is-in a column of the same dtype is ambiguous and deprecated:"
                   " wrap the column in implode"))

  (test-case "a warning names the verb and the Racket spelling, on the current error port"
    (check-warns (lambda () (cast (ref frame "day") 'date))
                 (format "cast: warning: ~a\n" to-date))
    (check-warns (lambda () (select frame (cast "day" 'date)))
                 (format "select: warning: ~a\n" to-date))
    (check-warns (lambda () (~> (lazy frame) (select (cast "day" 'date)) collect))
                 (format "collect: warning: ~a\n" to-date))
    (check-warns (lambda () (select frame (is-in "n" (col "n"))))
                 (format "select: warning: ~a\n" flat-is-in))
    (check-warns (lambda () (select frame (cast "n" '(list int64))))
                 (string-append "select: warning: casting from Int64 to list type is deprecated:"
                                " use concat-list to turn the Int64 column into one-element"
                                " lists\n"))
    (check-warns (lambda () (select frame (cast "n" 'categorical)))
                 "select: warning: casting from Int64 to Categorical is deprecated\n")
    (check-warns (lambda () (select frame (cast (cast "day" 'categorical) 'int64)))
                 "select: warning: casting from Categorical to Int64 is deprecated\n"))

  (test-case "a warning is printed once, and before the error of the call it came from"
    (check-warns (lambda ()
                   (select frame (cast "day" 'date))
                   (select frame "n"))
                 (format "select: warning: ~a\n" to-date))
    (check-warns (lambda ()
                   (check-exn #rx"^select: "
                              (lambda ()
                                (select frame (cast (cast "n" 'string) 'date) (col "nope")))))
                 "")
    (check-warns (lambda ()
                   (check-exn #rx"^select: "
                              (lambda ()
                                (select frame (~> "day" (cast 'date) (cast 'string)
                                                  (cast '(enum a)))))))
                 (format "select: warning: ~a\n" to-date)))

  (test-case "the spellings the warnings name give no warning"
    (check-warns (lambda ()
                   (check-equal? (series->list (str->date (ref frame "day")))
                                 (list (date 2024 1 2) (date 2024 1 3)))
                   (select frame (is-in "n" (implode "n")))
                   (select frame (concat-list "n")))
                 ""))

  (test-case "the reference's deprecated cast"
    (check-warns (lambda ()
                   (check-equal? (series->list (cast (series '("2024-01-02")) 'date))
                                 (list (date 2024 1 2))))
                 (format "cast: warning: ~a\n" to-date)))

  (test-case "respell-warning"
    (check-equal? (respell-warning
                   (string-append "Casting from String to DateTime is deprecated and will be"
                                  " removed in Polars 2.0.\nUse `str.to_datetime()` instead."))
                  (string-append "casting a string to a datetime is deprecated and will be"
                                 " removed in Polars 2.0: use str->datetime"))
    (check-equal? (respell-warning
                   (string-append "Casting from String to DateTime is deprecated and will be"
                                  " removed in Polars 2.0.\nUse `str.to_datetime(...,"
                                  " \"time_zone=Asia/Tokyo\")` instead."))
                  (string-append "casting a string to a datetime is deprecated and will be"
                                 " removed in Polars 2.0: use str->datetime with"
                                 " #:time-zone \"Asia/Tokyo\""))
    (check-equal? (respell-warning "a text of no rule") "a text of no rule")))
