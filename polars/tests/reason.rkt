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
                (string-append "`every` duration must be a parsed integer (i.e. use '2i', not '2d')"
                               " when working with a numeric column")
                (string-append "#:every must be a parsed integer (i.e. use '2i', not '2d')"
                               " when working with a numeric column")
                "`period` duration may not be a parsed integer"
                "#:period may not be a parsed integer"
                "`offset` duration may not be a parsed integer"
                "#:offset may not be a parsed integer"
                (string-append "argument in operation 'group_by_dynamic' is not sorted, please"
                               " sort the 'expr/series/column' first")
                "the index of group-by-dynamic is not sorted: sort the frame by it first"
                (string-append "argument in operation 'rolling' is not sorted, please sort the"
                               " 'expr/series/column' first")
                "the index of rolling is not sorted: sort the frame by it first"
                "input data is not sorted"
                "the index is not sorted within each group: sort the frame by it first"
                "null values in dynamic group_by not supported, fill nulls."
                "the index of group-by-dynamic has nulls: fill or drop them"
                "null values in `rolling` not supported, fill nulls."
                "the index of rolling has nulls: fill or drop them"
                (string-append "argument in operation 'upsample' is not sorted, please sort the"
                               " 'expr/series/column' first")
                "the index of upsample is not sorted: sort the frame by it first"
                "cannot determine upsample boundaries: all elements are null"
                "the index of upsample, or that of a group, has no values"
                (string-append "in `rolling_*_by` operation, `by` argument of dtype `time` is not"
                               " supported (expected `Date/Datetime/Int64/Int32/UInt64/UInt32`)")
                (string-append "a #:by column of dtype `time` is not supported"
                               " (expected `Date/Datetime/Int64/Int32/UInt64/UInt32`)")))])
    (check-equal? (respell python) racket))
  (check-equal? (respell "a `.` and a \\1 and a & survive") "a `.` and a \\1 and a & survive"))
