#lang racket/base

(require (only-in ffi/unsafe -> _fun _pointer _uint32 ptr-ref)
         (only-in racket/dict in-dict)
         (only-in polars/private/compat-ffi _rsstr-list define-compat))

(provide report-warnings respell-warning)

(define-compat warnings-keep (_fun -> _pointer))

(define-compat warnings-take (_fun -> _rsstr-list))

(define waiting (warnings-keep))

(define issue-link "\n+See https://github.com/pola-rs/polars/issues/22149 for more information\\.")

(define warning-spellings
  `((#rx"^Casting from String to Date is" . "casting a string to a date is")
    (#rx"^Casting from String to DateTime is" . "casting a string to a datetime is")
    (#rx"\\.\nUse `str\\.to_date\\(\\)` instead\\.$" . ": use str->date")
    (#rx"\\.\nUse `str\\.to_datetime\\(\\)` instead\\.$" . ": use str->datetime")
    (#rx"\\.\nUse `str\\.to_datetime\\(\\.\\.\\., \"time_zone=([^\"]*)\"\\)` instead\\.$"
     . ": use str->datetime with #:time-zone \"\\1\"")
    (#rx"( is deprecated)\\.\nInstead of `\\.cast\\(.*$" . "\\1")
    (#rx"\nHint: Use pl\\.list\\(expr\\) to turn the (.*) column into a column of .*$"
     . ": use concat-list to turn the \\1 column into one-element lists")
    (#rx"^`is_in` with a collection of the same datatype is" . "is-in a column of the same dtype is")
    (,(regexp (string-append "\\.\n[Pp]lease use `implode` to return to previous behavior\\."
                             issue-link "$"))
     . ": wrap the column in implode")))

(define (respell-warning text)
  (for/fold ([text text]) ([(python racket) (in-dict warning-spellings)])
    (regexp-replace python text racket)))

;; Prints what polars has warned of since the last call, as `who`'s.
(define (report-warnings who)
  (unless (eqv? (ptr-ref waiting _uint32) 0)
    (for ([text (in-list (warnings-take))])
      (eprintf "~a: warning: ~a\n" who (respell-warning text)))))
