#lang scribble/manual
@(require "../utils.rkt"
          racket/runtime-path
          (for-label (only-in plot/pict plot)
                     (only-in plot points)))

@(define ev (make-polars-eval))
@(define-runtime-path iris-csv-path "iris.csv")
@(ev `(define iris-csv ,(path->string iris-csv-path)))
@(define-runtime-path nested-ndjson-path "../data/nested.ndjson")
@(ev `(define nested (read-ndjson ,(path->string nested-ndjson-path))))

@title[#:tag "interop" #:style 'toc]{Interoperability}

@see-reference["ref-series-convert"]{every conversion used here}

Handing Polars data to Racket code that is not Polars: a loop, a numeric
routine, a foreign solver, a plot. The chapter mirrors upstream's
@hyperlink["https://docs.pola.rs/user-guide/misc/arrow/"]{Arrow producer/consumer}
and @hyperlink["https://docs.pola.rs/user-guide/misc/visualization/"]{Visualization}
pages, with the Python export calls those pages lean on: @tt{Series.to_list},
@tt{Series.to_numpy}, @tt{DataFrame.to_dict} and @tt{DataFrame.to_numpy}.

@local-table-of-contents[]

@section[#:tag "interop-values"]{Series to Racket values}

@racket[series->list] is @tt{Series.to_list()}, and @racket[series->vector] its
vector twin. The column is copied out in one foreign call into a buffer Racket
owns, not one call per element; that buffer is the conversion's only memory
beyond its result. A null comes out as @racket[polars-null], or as the
@racket[#:null] value.

@examples[#:eval ev #:label #f
(define df
  (dataframe [foo '(1 2 3)]
             [bar '("ham" "spam" "jam")]))
(~> df (ref "foo") series->list)
(~> df (ref "bar") series->vector)
(define gappy (series (list 1 polars-null 3) #:name "value"))
(series->list gappy)
(series->list gappy #:null 0)
]

Every element is what @racket[ref] returns: exact integers, flonums, booleans,
strings, and gregor values for the temporal dtypes.

@examples[#:eval ev #:label #f
(define people
  (~> (dataframe
       [name '("Alice Archer" "Ben Brown")]
       [birthdate (list (datetime 1997 1 10 8 30 0 250000000) (datetime 1985 2 15 17 0 0))]
       [weight '(57.9 72.5)]
       [parent '(#t #f)])
      (with-columns (alias (cast "birthdate" 'date) "birthday")
                    (alias (cast "birthdate" 'time) "clock"))))
(for/list ([name (column-names people)])
  (~> people (ref name) series->list))
]

A datetime keeps its column's full precision, down to the nanosecond, where
@tt{to_list} stops at the microsecond.

API gap: a @racket['binary] column has no Racket value.

A list, array or struct column converts recursively, as @tt{to_list} gives
lists and dicts: a list, a fresh vector, and an immutable hash from each
field's name to its value, with the @racket[#:null] value for a null at any
depth.

@examples[#:eval ev #:label #f
(series->list (ref nested "deep"))
]

@section[#:tag "interop-iterating"]{Iterating}

A series is a sequence, so @racket[for] walks it directly, as Python's
@tt{for x in s} does; @racket[in-series] adds @racket[#:null]. Rows are
converted 4096 at a time, so the loop streams: it never holds the whole
column's buffer, and one that stops early converts little more than it reads.
A list or array cell comes out as a series, as Python's loop gives a
@tt{Series}; @racket[series->list] and the other bulk readers give plain values.
@racket[in-dataframe-columns] walks a frame's columns as series, as
@tt{DataFrame.iter_columns()} does.

@examples[#:eval ev #:label #f
(for/list ([word (ref df "bar")]) (string-upcase word))
(for/sum ([v (in-series gappy #:null 0)]) v)
(for/first ([v (in-series (series (build-list 1000000 values)))]
            #:when (> v 41))
  v)
(for/list ([tags (ref nested "tags")])
  (if (polars-null? tags) 0 (len tags)))
(for/list ([column (in-dataframe-columns df)])
  (cons (series-name column) (dtype column)))
]

@racket[in-dataframe-rows] walks a frame's rows, as
@tt{DataFrame.iter_rows()} does: a vector per row, or with
@racket[#:named?] a hash from column name to value, as @tt{named=True} gives a
dict. It converts @racket[#:buffer-size] rows at a time (512, as
@tt{buffer_size}), with one bulk copy per column, so it streams as
@racket[in-series] does. @racket[dataframe->rows] is @tt{DataFrame.rows()}:
every row, in a list.

@examples[#:eval ev #:label #f
(for/list ([row (in-dataframe-rows df)]) row)
(for/list ([row (in-dataframe-rows df #:named? #t)]) (hash-ref row "bar"))
(for/list ([row (in-dataframe-rows people #:columns '("name" "weight"))])
  (define-values (name weight) (vector->values row))
  (format "~a: ~a kg" name weight))
(dataframe->rows df #:columns '("bar" "foo"))
]

@section[#:tag "interop-columns"]{Columns as Racket data}

@racket[dataframe->hash] is @tt{DataFrame.to_dict(as_series=False)}: a hash
from each column name to a vector of its values. @racket[dataframe->columns]
gives the same pairs as an association list, in column order or in the order
of @racket[#:columns].

@examples[#:eval ev #:label #f
(dataframe->hash df)
(hash-ref (dataframe->hash df) "bar")
(dataframe->columns df)
(dataframe->columns people #:columns '("weight" "name"))
]

@section[#:tag "interop-numeric"]{Numeric buffers}

@racket[series->f64vector] is @tt{Series.to_numpy()} for a numeric column: an
@racket[f64vector] from @racketmodname[ffi/vector], the type foreign code
takes. Integers and booleans are cast while copying. A null becomes
@racket[+nan.0] or the @racket[#:null] value, and @racket['error] refuses
nulls.

@examples[#:eval ev #:label #f
(require ffi/vector)
(~> df (ref "foo") series->f64vector f64vector->list)
(f64vector->list (series->f64vector gappy))
(f64vector->list (series->f64vector gappy #:null -1))
(eval:error (series->f64vector gappy #:null 'error))
]

@racket[dataframe->f64vector] is @tt{DataFrame.to_numpy()}: one buffer for the
selected columns, returned with its row and column counts. It is column-major
by default (@racket['fortran], numpy's @tt{order="F"}) and row-major with
@racket['c].

@examples[#:eval ev #:label #f
(define xy (dataframe [a (list 1 2 polars-null)]
                      [b '(0.5 1.5 2.5)]))
(define-values (m nrows ncols) (dataframe->f64vector xy))
(list nrows ncols (f64vector->list m))
(define-values (m/c rows/c cols/c) (dataframe->f64vector xy #:order 'c))
(f64vector->list m/c)
(define-values (b rows/b cols/b) (dataframe->f64vector xy #:columns '("b") #:null 'error))
(f64vector->list b)
(eval:error (dataframe->f64vector xy #:null 'error))
(eval:error (dataframe->f64vector df))
]

A null becomes NaN here, as in @tt{to_numpy}, although Polars keeps the two
apart (upstream's
@hyperlink["https://docs.pola.rs/user-guide/expressions/missing-data/"]{Missing data}
page). Pass @racket['error] where a NaN would be taken for data.

API gaps: no Arrow export (@tt{to_arrow}, the Arrow C Data Interface); no
integer native vectors; a string or temporal column is refused where
@tt{to_numpy} builds an object or @tt{datetime64} array. The buffer is
garbage-collected memory that Racket CS may move, so hand it only to a foreign
call that is not @racket[#:blocking?].

@section[#:tag "interop-visualization"]{Data for a plot}

Upstream's Visualization page hands two iris columns to a plotting library.
The @racketmodname[plot] library's @racket[points] renderer takes a list of
vectors, which is two conversions away.

@examples[#:eval ev #:label #f
(define iris (read-csv iris-csv))
(define sepals
  (map vector
       (~> iris (ref "sepal_width") series->list)
       (~> iris (ref "sepal_length") series->list)))
(length sepals)
(for/list ([p sepals] [_ 3]) p)
(require plot/pict)
(plot (points sepals) #:x-label "sepal_width" #:y-label "sepal_length")
]

Plotting is a non-goal: rkt-polars will not bind a @tt{df.plot} namespace or
ship a plotting adapter (#121). @racketmodname[plot] takes the lists and
vectors that @racket[series->list] and @racket[series->vector] return, so the
step @tt{df.plot} hides is client code here, as above; @secref["nycflights"]
plots a density the same way. An @racket[f64vector] is not a sequence: pass a
@racket[series->f64vector] result through @racket[f64vector->list] first.
