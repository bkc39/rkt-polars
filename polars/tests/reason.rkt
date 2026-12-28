#lang racket/base

(module+ test
  (require rackunit
           (only-in polars/private/reason respell))

  (check-equal? (respell (string-append "is ambiguous. Please use `ambiguous` to tell how it"
                                        " should be localized. You may be able to use"
                                        " `non_existent='null'` to return `null`"))
                (string-append "is ambiguous. Please use #:ambiguous to tell how it should be"
                               " localized. You may be able to use dt-replace-time-zone's"
                               " #:non-existent 'null to return `null`"))
  (check-equal? (respell "try renaming the columns with `.alias(\"new_name\")` to avoid")
                "try renaming the columns with `(alias expr \"new-name\")` to avoid")
  (check-equal? (respell "`pl.field()` called outside of struct context")
                "`field` called outside of struct-with-fields")
  (check-equal? (respell (string-append "using `value_counts` on a column/series named 'c' would"
                                       " lead to duplicate column names; change `name` to fix"))
                (string-append "using `value-counts` on a column or series named 'c' would"
                               " lead to duplicate column names; change #:name to fix"))
  (for ([hint (list (string-append ", hint: specify this field in the schema, or pass"
                                   " cast_options=pl.ScanCastOptions(extra_struct_fields='ignore')")
                    ", hint: pass cast_options=pl.ScanCastOptions(integer_cast='upcast')")])
    (check-equal? (respell (string-append "encountered extra struct field: x" hint))
                  "encountered extra struct field: x"))
  (for ([(python racket)
         (in-hash
          (hash "`window_size` must be strictly positive" "the window must be strictly positive"
                "expected `half_life` to be a constant duration"
                "expected #:half-life to be a constant duration"
                (string-append "in `rolling_*_by` operation, `by` argument of dtype `time` is not"
                               " supported (expected `Date/Datetime/Int64/Int32/UInt64/UInt32`)")
                (string-append "a #:by column of dtype `time` is not supported"
                               " (expected `Date/Datetime/Int64/Int32/UInt64/UInt32`)")))])
    (check-equal? (respell python) racket))
  (check-equal? (respell "a `.` and a \\1 and a & survive") "a `.` and a \\1 and a & survive"))
