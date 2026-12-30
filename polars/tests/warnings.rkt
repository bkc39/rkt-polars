#lang racket/base

(module+ test
  (require rackunit
           (only-in gregor date)
           (only-in racket/list make-list)
           (only-in threading ~>)
           (only-in polars
                    > and cast col collect concat-list dataframe head implode is-in lazy name-map
                    or ref select series series->list str->date str->datetime xor)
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
                                " use concat-list, in a verb, on the column cast to the element"
                                " dtype\n"))
    (check-warns (lambda () (select frame (cast "day" '(list string))))
                 (string-append "select: warning: casting from String to list type is deprecated:"
                                " use concat-list, in a verb, on the column cast to the element"
                                " dtype\n"))
    (check-warns (lambda () (select frame (cast "n" 'categorical)))
                 "select: warning: casting from Int64 to Categorical is deprecated\n")
    (check-warns (lambda () (select frame (cast (cast "day" 'categorical) 'int64)))
                 "select: warning: casting from Categorical to Int64 is deprecated\n"))

  (test-case "and, or and xor of a boolean and a number"
    (define flag (> (col "n") 0))
    (for ([combined (in-list (list (and flag (col "n")) (or flag (col "n")) (xor flag (col "n"))))]
          [name (in-list '(and or xor))])
      (check-warns (lambda () (select frame combined))
                   (format (string-append "select: warning: ~a on Boolean and Int64 is deprecated"
                                          " and will be an error in Polars 2.0:"
                                          " cast the Boolean to Int64\n")
                           name)))
    (check-warns (lambda () (select frame (and flag 1)))
                 (string-append "select: warning: and on Boolean and a number is deprecated and"
                                " will be an error in Polars 2.0: cast the Boolean to Int32\n")))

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
    (define output
      (warned (lambda ()
                (with-handlers ([exn:fail? (lambda (e) (eprintf "raised ~a" (exn-message e)))])
                  (select frame (~> "day" (cast 'date) (cast 'string) (cast '(enum a))))))))
    (check-regexp-match
     (string-append "^" (regexp-quote (format "select: warning: ~a\n" to-date)) "raised select: ")
     output))

  (test-case "a name-map procedure that calls a verb or raises leaves the warning to its own call"
    (define warning (format "select: warning: ~a\n" flat-is-in))
    (define (mapped procedure)
      (select frame (name-map (is-in "n" (col "n")) procedure)))
    (check-warns (lambda () (mapped (lambda (name) (head frame 1) name))) warning)
    (check-warns (lambda ()
                   (check-exn #rx"boom" (lambda () (mapped (lambda (name) (error "boom")))))
                   (head frame 1))
                 warning))

  (test-case "threads each print their own warnings"
    (define (outputs thunk) (for/list ([_ (in-range 50)]) (warned thunk)))
    (define quiet '())
    (define other
      (thread (lambda () (set! quiet (outputs (lambda () (sleep 0) (head frame 1)))))))
    (define loud (outputs (lambda () (sleep 0) (cast (ref frame "day") 'date))))
    (thread-wait other)
    (check-equal? quiet (make-list 50 ""))
    (check-equal? loud (make-list 50 (format "cast: warning: ~a\n" to-date))))

  (test-case "a warning that cannot be written is lost, not the result"
    (define closed (open-output-string))
    (close-output-port closed)
    (check-equal? (parameterize ([current-error-port closed])
                    (series->list (cast (ref frame "day") 'date)))
                  (list (date 2024 1 2) (date 2024 1 3))))

  (test-case "the spellings the warnings name give no warning"
    (for ([replacement
           (in-list
            (list (lambda () (str->date (ref frame "day")))
                  (lambda () (str->datetime (ref frame "day") #:format "%Y-%m-%d"))
                  (lambda () (select frame (is-in "n" (implode "n"))))
                  (lambda () (select frame (concat-list (cast "n" 'float64))))
                  (lambda () (select frame (and (cast (> (col "n") 0) 'int64) (col "n"))))))])
      (check-warns replacement "")))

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
