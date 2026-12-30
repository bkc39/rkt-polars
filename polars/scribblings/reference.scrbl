#lang scribble/manual
@(require "utils.rkt"
          racket/runtime-path
          syntax/parse/define
          (for-syntax racket/base syntax/strip-context))

@(define-runtime-path data-dir "data")
@(define ev (make-polars-eval #:directory data-dir))

@(require (only-in polars/private/csv
                   csv-read-arguments csv-scan-arguments csv-write-arguments)
          (only-in polars/private/json ndjson-arguments ndjson-writer-arguments)
          (only-in polars/private/parquet
                   parquet-read-arguments parquet-scan-arguments parquet-write-arguments))

@(define-syntax json-arguments
   (quote-syntax
    ([#:schema schema (or/c json-schema/c #f) #f]
     [#:schema-overrides schema-overrides json-schema/c '()]
     [#:infer-schema-length infer-schema-length (or/c positive-size/c #f) 100])))

@(define-syntax-parser defproc/arguments
   [(_ arguments:id (name leading ... result) body ...)
    #:with (argument ...) (replace-context #'name (syntax-local-value #'arguments))
    #'(defproc (name leading ... argument ...) result body ...)])

@title[#:tag "reference"]{Reference}

@racketmodname[polars] is written to read as ordinary Racket. The operators
you already know --- @racket[+], @racket[*], @racket[>], @racket[and],
@racket[filter], @racket[sort], @racket[first] --- are overloaded to work on
@tech{series} and @tech{expression}s, dispatching at runtime on what they are
given and falling back to their @racketmodname[racket/base] behaviour on
plain values. @secref["ref-fluent"] documents that surface and comes first
because it is the one to learn.

Underneath sits a monomorphic, dtype-suffixed layer (@racket[series-new-i32],
@racket[series-sum-f64], @racket[expr-add] and friends), exported by
@racketmodname[polars/ffi] and documented in @secref["ref-ffi"]; the generic
spelling is the preferred one throughout.

A count, position or option that Polars holds in a fixed-width integer is
contracted by its @deftech{integer range}, which the signatures name:
@racket[uint8/c], @racket[uint16/c], @racket[uint32/c] and @racket[uint64/c]
are the unsigned 8-, 16-, 32- and 64-bit integers, @racket[int32/c] and
@racket[int64/c] the signed 32- and 64-bit ones, @racket[nonnegative-int64/c]
an @racket[int64/c] from @racket[0], @racket[size/c] a native size (an
unsigned 64-bit integer) and @racket[positive-size/c] one from @racket[1].
@racket[row-index/c] is a @racket[uint32/c] and @racket[column-index/c] an
@racket[int64/c]. A value outside its range is a contract error that names
the range.

@section[#:tag "ref-fluent"]{Operators and pipelines}

This is the surface to write @racketmodname[polars] in. An
@deftech{expression} describes a column computation without running it, and
the operators below are the ordinary Racket ones --- @racket[+], @racket[*],
@racket[>], @racket[and], @racket[filter], @racket[sort] --- overloaded to
build expressions when an operand is one, while behaving exactly as
@racketmodname[racket/base] does on plain numbers and lists. Nothing about a
pipeline needs a Polars-specific spelling.

Every operation takes the frame --- or the expression --- as its first
argument, so it chains with thread-first @racket[~>] (re-provided from
@racketmodname[threading], so @racket[(require polars)] is enough):

@racketblock[
(~> df
    (filter (> (col "value") 15))
    (group-by "group")
    (agg (alias (sum (col "value")) "sum_value")))
]

A @racket[utf-8-name/c] in a signature below is a column name, or for a
@racket[#:format] a format: a string, or a
byte string or path whose bytes are UTF-8. Any other byte string or path is a
contract error. A @racket[utf-8-names/c] is a list of them. A
@racket[col-expr/c] is @racket[(or/c Expr-ptr? string?)]: an expression, or
a column name, which the verb lifts with @racket[col]. A
@racket[literal-value/c], in @racket[lit]'s errors, is the value its
signature below spells out.

@defproc[(Expr-ptr? [v any/c]) boolean?]{
  Returns @racket[#t] if @racket[v] is an @tech{expression}.}

@deftogether[(@defproc[(col [spec (or/c string? regexp? dtype-spec?)] ...+) Expr-ptr?]
              @defproc[(lit [v (or/c boolean?
                                     (integer-in (- (expt 2 63)) (sub1 (expt 2 64)))
                                     (and/c real? (not/c exact-integer?)) string? symbol?
                                     polars-null? #,(tt "gregor-value")
                                     list? vector? (and/c hash? immutable?))])
                       Expr-ptr?]
              @defproc[(dtype-spec? [v any/c]) boolean?])]{
  The leaves every other operation builds on. @racket[col] refers to one
  column or to several at once, by the shape of each @racket[spec], which
  must be all names and patterns or all dtypes:

  @itemlist[
    @item{A string is the column of that name (@tt{pl.col("name")}). A
      string of the form @tt{^...$} is a Polars regex, in the syntax of
      Rust's regex crate, as in Python.}
    @item{A dtype is every column of that dtype (@tt{pl.col(pl.Float64)}).
      @racket[dtype-spec?] is any spelling @racket[series]'
      @racket[#:dtype] accepts, so @racket['float64] and @racket['f64]
      alike. A bare @racket['datetime] means microseconds: the unit
      @racket[#:try-parse-dates] gives parsed datetimes, and the unit
      @racket[series] gives gregor datetimes unless one carries a
      sub-microsecond part and a nanosecond column holds them all, which
      makes the column nanoseconds (@secref["ref-temporal-values"]). Match
      another unit with its @racket[dtype]. A datetime dtype without a zone
      matches only naive columns, and @racket['(datetime unit "Zone/Name")]
      only the columns of that unit in exactly that zone, as
      @tt{pl.col(pl.Datetime("us", "Europe/Brussels"))} does;
      @racket[cs:datetime] selects datetimes of any unit or zone.
      @racket['categorical] is every categorical column, and an
      @racket['(enum ....)] dtype the columns of exactly that Enum
      (@secref["ref-categorical"]). Given a @tech{nested dtype},
      @racket[dtype-spec?] holds and @racket[col] selects the columns of
      exactly that dtype (@secref["ref-nested"]); @racket['binary],
      @racket['duration] and @racket['(decimal precision scale)] are
      spellings only as a nested dtype's leaves.}
    @item{A regexp is every column whose name matches
      (@tt{pl.col("^sepal_.*$")}), keeping the regexp's Racket meaning:
      @racket[(col rx)] selects exactly the names
      @racket[(regexp-match? rx name)] accepts, in @litchar{#rx} and
      @litchar{#px} syntax alike. There are two exceptions. A
      @litchar{\p{...}} property class follows each side's own version of
      the Unicode tables. And Racket's own matcher misjudges some classes
      containing characters above U+00FF; there the selection follows
      the class as written. The crate has no
      lookaround, backreferences, atomic groups or conditionals, so
      @racket[col] (and @racket[exclude]) rejects a regexp using them with
      a contract violation naming the construct. To select by such a regexp, match
      @racket[column-names] in Racket and select the names, as in the
      last example below.}]

  A multi-column @racket[col] expands inside any expression to one output
  per matched column, each keeping the matched column's name, in the frame's
  column order; several plain names keep the order given. A plain name the
  frame lacks raises, and a pattern or dtype with no match yields no
  columns. @secref["ref-selectors"] has selectors that combine.

  @racket[lit] lifts a Racket scalar to a literal expression: booleans,
  exact integers (32-bit when they fit, 64-bit otherwise, and from
  @racket[(expt 2 63)] to @racket[(sub1 (expt 2 64))] unsigned 64-bit, as
  @tt{pl.lit(2**63)} is; one outside that range is a contract error),
  other reals (as @racket['float64]) and strings. A symbol is the string of its name, so a
  categorical column compares with the symbols it reads back as. A
  @tt{gregor-value} is a gregor @tt{date}, @tt{time}, @tt{datetime},
  @tt{moment} or @tt{period}, and becomes a literal of the dtype
  @racket[series] infers for it (@secref["ref-temporal-values"]), so a
  temporal column compares with gregor values as Python's compares with
  @tt{date}, @tt{time}, @tt{datetime} and @tt{timedelta}. A moment is a
  zoned literal: in its named zone, or in UTC for a fixed offset. A zoned
  column compares only with a literal in its own zone, as in Python.
  @racket[polars-null] is a null of dtype @racket['null], as
  @tt{pl.lit(None)} is: it broadcasts to a @racket['null] column and
  compares as null, so @racket[(= (col "x") polars-null)] is null on every
  row (test with @racketid[is-null] instead). In arithmetic it takes a
  numeric operand's dtype, and with a temporal operand it raises, as in
  Python. A list or vector is a List literal and an immutable hash a Struct
  literal, the one row @racket[series] builds (@secref["ref-nested"]),
  broadcast to the frame's height. A Struct literal's fields are in
  @racket[string<?] order, where Python keeps a dict's. Every operator below lifts a
  non-expression operand with @racket[lit] automatically, so it is rarely
  needed explicitly.

  @examples[#:eval ev
(define people
  (dataframe [id '(1 2 3) #:dtype 'i32]
             [weight '(57.9 72.5 53.6)]
             ["height" '(1.56 1.77 1.65)]))
(select people (* (col 'float64) 1.1))
(select people (* (col "weight" "id") 2))
(select people (col 'i32 'f64))
(eval:error (col "id" 'f64))
(list (dtype-spec? 'f64) (dtype-spec? 'float))
(dtype-spec? '(struct [a i64] [b (list str)]))
(dtype-spec? '(struct [a i64] ["a" str]))
(select people (col "^.*ght$"))
(select people (col #rx"^he"))
(select people (col #px"^\\w+t$"))
(select people (~> (col "id") (* 10) (alias "id10"))
               (alias (lit 0) "zero"))
(lit (date 2013 6 1))
(select people (alias (lit (datetime 2013 6 1 12 30)) "noon"))
(select people (alias (lit (moment 2013 6 1 12 30 #:tz "Europe/Paris")) "noon"))
(select people (alias (lit polars-null) "nothing") (= (col "id") polars-null)
        (+ (col "weight") polars-null))
(eval:error (col #px"^(?!id)"))
(select people (filter (lambda (name) (regexp-match? #px"^(?!id)" name))
                       (column-names people)))
(define counters
  (dataframe [u (list (sub1 (expt 2 64)) 1) #:dtype 'u64]))
(select counters (alias (lit (sub1 (expt 2 64))) "top")
        (= (col "u") (lit (sub1 (expt 2 64)))))
(eval:error (lit (expt 2 64)))
(select people (col "id") (lit '(1 2)))
(select people (lit (hash "unit" "kg" "scale" 2)))
(~> (dataframe [pair '((1 2) (3 4))])
    (select (+ (col "pair") '(10 20))))
(eval:error (lit (list 1 #\a)))]}

@deftogether[(@defproc[(all) Expr-ptr?]
              @defproc[(exclude [e multi-column-expr?] [spec (or/c string? regexp? dtype-spec?)] ...+)
                       Expr-ptr?]
              @defproc[(multi-column-expr? [v any/c]) boolean?])]{
  @racket[(all)] is every column (@tt{pl.all()}); inside @racket[agg] it is
  every column that is not a group key. @racket[exclude] removes columns
  from a multi-column expression --- @racket[(all)], a dtype or regexp
  @racket[col], a selector, or any expression built over one --- by name, by regexp or
  by dtype (@tt{.exclude}), each read as @racket[col] reads it, so a name of
  the form @tt{^...$} is a Polars regex; names and dtypes do not mix, and
  @racket[cs:exclude] takes both. A name the frame does not have is
  ignored, and chained @racket[exclude]s accumulate. @racket[multi-column-expr?] recognises the
  expressions @racket[exclude] accepts: those that expand to one output
  per matched column. To drop columns from a frame eagerly, @racket[drop]
  is the direct spelling.

  @examples[#:eval ev
(select people (all))
(select people (exclude (all) "id"))
(select people (exclude (all) #rx"^w" "id"))
(select people (exclude (all) "^h.*$"))
(select people (exclude (all) 'f64 'string))
(eval:error (exclude (all) "id" 'f64))
(select people (~> (col 'float64) (exclude "height") (* 2)))
(select people (~> (all) (exclude "id") (exclude "weight")))
(~> people
    (with-columns (~> (col "height") (> 1.6) (alias "tall")))
    (group-by "tall")
    (agg (~> (all) (exclude "id") mean))
    (sort "tall"))
(multi-column-expr? (col "id"))
(~> (col 'float64) (* 2) multi-column-expr?)
(eval:error (exclude (col "id") "weight"))]}

@defproc[(expr->string [e Expr-ptr?]) string?]{
  Renders @racket[e] as its plan, in the notation Polars itself uses:
  @tt{col("v")} for a column, @tt{[(a) + (b)]} for a binary operation,
  @tt{.alias("n")} and @tt{.sum()} as method suffixes. This is also what an
  expression prints as at the REPL and throughout this manual, so an
  expression is a value you can read, not an opaque pointer. A regexp
  @racket[col] prints as the Polars pattern it is translated to. When
  Polars cannot print the plan, as for a literal date outside chrono's
  years, @racket[expr->string] raises with Polars' reason and the
  expression prints as a placeholder.

  @examples[#:eval ev
(col "weight")
(alias (* (col "v") 10) "v10")
(expr->string (> (col "v") 2))
(~> (col "v") sum (over "k"))
(exclude (all) "id")
(col 'float64)
(col #rx"^he")
(define far-date (cast (series '(2000000000) #:dtype 'i32 #:name "d") 'date))
(is-in "d" far-date)
(eval:error (expr->string (is-in "d" far-date)))]}

@defproc[(expr-drop [e Expr-ptr?]) void?]{
  Releases the native expression @racket[e] holds now, as
  @racket[series-drop] releases a series. A dropped expression still
  answers to @racket[Expr-ptr?] and prints as
  @racketresultfont{#<expr: dropped>}, and any later use raises
  @racket[exn:fail:contract]: dropping it again names @racket[expr-drop],
  and any other use names the expression, as
  @racketerror{expr: expression has been dropped}. As for a series, a drop
  must not run while another thread uses the same expression.

  @examples[#:eval ev
(define threshold (> (col "v") 2))
(expr-drop threshold)
threshold
(eval:error (filter (dataframe [v '(1 3)]) threshold))
(eval:error (expr-drop threshold))]}

@deftogether[(@defproc[(meta-output-name [e col-expr/c]) string?]
              @defproc[(meta-root-names [e col-expr/c]) (listof string?)]
              @defproc[(meta-eq? [a col-expr/c] [b col-expr/c]) boolean?])]{
  Polars' @tt{.meta} namespace: what an expression will do, read off the plan
  without running it. @racket[meta-output-name] is the column the expression
  produces --- the alias if it has one, else its first column, else
  @racket["literal"]; it raises when that cannot be known without a frame.
  @racket[meta-root-names] lists the columns the expression reads, in tree
  order, duplicates included. @racket[meta-eq?] is structural equality of two
  plans; @racket[equal?] on expressions is identity. A column name is lifted
  with @racket[col] wherever an expression is expected.

  A multi-column expression is read off the plan too, before any frame
  says which columns it will match, so a regexp or dtype @racket[col] or
  @racket[(all)] has no root names and no output name, as in Python.

  @examples[#:eval ev
(define total (alias (sum (+ (col "a") (col "b"))) "total"))
total
(meta-output-name total)
(meta-root-names total)
(meta-eq? total (alias (sum (+ (col "a") (col "b"))) "total"))
(meta-eq? total (col "a"))
(equal? total (~> (+ (col "a") (col "b")) sum (alias "total")))
(meta-output-name (+ (col "a") (col "b")))
(meta-output-name (lit 25))
(meta-root-names "a")
(meta-root-names (col #rx"^he"))
(eval:error (meta-output-name (col #rx"^he")))
(~> (col 'float64) (* 2) meta-root-names)
(meta-eq? (col 'float64) (col 'f64))
(eval:error (meta-output-name (col 'float64)))
(eval:error (meta-output-name "*"))
(eval:error (meta-output-name 5))]}

@deftogether[(@defproc[(> [a any/c] [b any/c] ...) any/c]
              @defproc[(< [a any/c] [b any/c] ...) any/c]
              @defproc[(>= [a any/c] [b any/c] ...) any/c]
              @defproc[(<= [a any/c] [b any/c] ...) any/c]
              @defproc[(= [a any/c] [b any/c] ...) any/c]
              @defproc[(!= [a any/c] [b any/c] ...) any/c])]{
  Overloaded comparison operators. If an operand is an expression, they build a
  comparison @emph{expression} (scalars are lifted automatically), so
  @racket[(> (col "value") 15)] reads like @tt{col("value") > 15}. If an operand
  is a series, they build an eager boolean-mask series — element-wise over every
  numeric dtype, including @racket['int64] — so @racket[(> (ref df #:columns "value") 15)]
  is a mask. Otherwise they fall back to the numeric @racketmodname[racket/base]
  operator and stay variadic, so @racket[(> 3 2)] and @racket[(< 1 2 3)] still
  work. @racket[!=] has no @racketmodname[racket/base] spelling; on numbers it is
  @racket[(not (= _a _b))]. A plain operand beside a series follows
  @secref["promotion"], and dtypes Polars cannot compare raise with its reason
  under the operator's name. These shadow the @racketmodname[racket/base]
  comparisons; see @secref["fluent-shadowing"]. @racket[=] and @racket[!=]
  compare two List or Array columns row by row, or one with
  @racket[polars-null] or, in an expression, a list; ordering them, or
  comparing one with a number, raises.

  @examples[#:eval ev #:label #f
(= (series (list polars-null polars-null)) 1)
(> (series '(1 2)) 1.5)
(eval:error (> (series '(1 2)) "a"))
(= (series '((1 2) (3))) (series '((1 2) (4))))
(eval:error (< (series '((1 2))) (series '((3 4)))))]}

@deftogether[(@defform[(and expr ...)]
              @defform[(or expr ...)]
              @defproc[(not [x any/c]) any/c]
              @defproc[(xor [a any/c] [b any/c]) any/c])]{
  Overloaded boolean connectives. When an operand is an expression they build
  the element-wise expression (@racket[expr-and], @racket[expr-or],
  @racket[expr-not], @racket[expr-xor]), so
  @racket[(and (> (col "value") 15) (< (col "cost") 3.0))] is a predicate for
  @racket[filter]. Between two @tech{selector}s they are set operations, and
  @racket[not] of a selector is every other column. When an operand is a series they compute an eager boolean
  mask, beside another boolean series or a boolean or @racket[polars-null];
  a series of another dtype, @racket['null] included, raises with Polars'
  reason under the connective's name, where Python's @tt{& | ^} are bitwise
  on integers and raise on a Null series.
  Otherwise they behave as the @racketmodname[racket/base] forms:
  @racket[and] and @racket[or] short-circuit and return the deciding value, and
  @racket[not] negates. Note that once @racket[and] or @racket[or] meets an
  expression or series operand it evaluates its remaining operands eagerly to
  combine them. A @racket[polars-null] operand decides nothing: they evaluate
  the operands after it and combine it with an expression or series among
  them, as Python's @tt{pl.lit(None) & e} does. These shadow the
  @racketmodname[racket/base] bindings; see @secref["fluent-shadowing"].

  @examples[#:eval ev #:label #f
(and polars-null (series (list #t #f)))
(or polars-null (series (list #t #f)))
(xor (series '(#t #f)) #t)
(eval:error (not (series '(1 2))))]}

@deftogether[(@defform*[[(when condition) (when test body ...+)]]
              @defproc[(then [pending any/c] [value any/c]) any/c]
              @defproc[(else-when [chain any/c] [condition any/c]) any/c]
              @defproc[(otherwise [chain any/c] [default any/c]) Expr-ptr?])]{
  A conditional expression built by threading: @racket[(when condition)]
  starts a branch, @racket[then] gives its value, @racket[else-when] starts
  another, and @racket[otherwise] gives the value where no condition holds
  and returns the expression. A condition and a value are lifted with
  @racket[lit], so a string is a literal, not a column. Given a body,
  @racket[when] is @racketmodname[racket/base]'s. Out of order, a step raises
  under its own name.

  @examples[#:eval ev
(define climate (dataframe [c '(-5 12 31)]))
(~> climate
    (with-columns (alias (~> (when (< (col "c") 0)) (then "freezing")
                             (else-when (> (col "c") 25)) (then "hot")
                             (otherwise "mild"))
                         "feel")))
(when #t 'racket)
(eval:error (otherwise (when (< (col "c") 0)) "mild"))]}

@deftogether[(@defproc[(+ [v any/c] ...) any/c]
              @defproc[(- [v any/c] ...) any/c]
              @defproc[(* [v any/c] ...) any/c]
              @defproc[(/ [v any/c] ...) any/c]
              @defproc[(mod [a any/c] [b any/c] ...+) any/c])]{
  Overloaded arithmetic. When every argument is a number they are the
  @racketmodname[racket/base] operators, and @racket[mod] folds
  @racket[modulo] from the left.
  Otherwise they fold left over the arguments: an expression operand yields an
  expression (via @racket[expr-add], @racket[expr-sub], @racket[expr-mul],
  @racket[expr-div], @racket[expr-mod]), so @racket[(* (col "value") 2)] reads
  like @tt{col("value") * 2}, and a series operand yields an eagerly computed
  series. @racket[-] between two @tech{selector}s is their set difference. A plain operand beside a series follows @secref["promotion"], and
  dtypes Polars cannot combine raise with its reason under the operator's
  name. These shadow the @racketmodname[racket/base] bindings; see
  @secref["fluent-shadowing"].

  With one argument, @racket[-] negates (@racket[expr-neg]) and @racket[/] is
  @racket[(/ 1 _v)], each output keeping its own name; @racket[+] and
  @racket[*] return an expression or series operand unchanged, and
  @racket[mod] needs two arguments.

  On integer columns @racket[/] is integer division, rounding toward negative
  infinity, with a null where the divisor is 0: @racket[(/ (col "v") 2)] gives
  -4 for -7, unlike @racket[quotient], and the one-argument reciprocal of an
  integer column is 1, -1, 0 or null. Python's @tt{/} gives floats there;
  @racket[cast] an operand to @racket['f64] first for the same result. A
  signed integer series beside a @racket['uint64] one has no integer
  supertype, so the quotient is @racket['float64], floored, as Python's
  @tt{//} gives it. The expression form floors as the series form does:
  @racket[(/ (col "i") (col "u"))] of an Int64 and a UInt64 column, or of an
  integer column and an integer from @racket[(expt 2 63)], is the floored
  @racket['float64] quotient.

  On List and Array operands the operators work leaf by leaf, as Python's
  do: two series pair their rows, whose lists must match in length, and a
  number or a flat series goes into every element of its row. @racket[/] is
  true division, with float leaves. A List does not combine with an Array,
  nor an Array with one of another width, and @racket[-] of either raises.
  A number keeps the leaf dtype, as beside a flat column, where Python
  widens it to Int32 or Float64. Eagerly, @racket[+], @racket[-] or
  @racket[*] of an integer the leaf dtype cannot hold raises unless every
  result fits, as beside a flat series. A result past the leaf dtype wraps,
  as it does there.

  A Struct series or column combines with another, field by position.
  @racket[/] is true division, as Python's is: every field of the quotient is
  @racket['float64], whatever the operands' fields. In an expression a field
  that is neither a number nor a Struct makes @racket[/] raise, and so does a
  Struct field without a Struct field to divide it. A plain value
  beside a Struct series raises; in an expression a number goes to Polars,
  which casts it to the first field's dtype before it combines with each
  field, as in Python: beside an integer first field, 2.5 is 2.

  @examples[#:eval ev #:label #f
(- 5)
(/ 4)
(mod 10 4 3)
(- (col "delay"))
(/ (col "speed"))
(- (series '(1 -2 3) #:name "v"))
(/ (series '(1.0 2.0 4.0) #:name "v"))
(/ (series '(1 2 4)))
(/ (series '(1 -1 2 -2 0)))
(/ (series '(-7 7 1)) (series '(2 2 0)))
(/ (series '(10 -7) #:name "v") (series '(3 2) #:dtype 'u64))
(~> (dataframe [i '(10 -7)]
              [u '(3 2) #:dtype 'u64])
    (select (/ (col "i") (col "u"))
            (alias (/ (col "i") (expt 2 63)) "big")))
(/ (cast (series '(1 2 4)) 'f64))
(+ (series (list polars-null polars-null)) 1)
(+ (series '(1 2)) 2.5)
(+ (series '(1 2)) "a")
(eval:error (+ (series '(1 2)) (date 2024 1 1)))
(~> (dataframe [c1 '(1.0 2.0)] [c2 '(4.0 8.0)])
    (select (/ (col #rx"^c"))))
(eval:error (- (series '(1 2) #:dtype 'u8)))
(eval:error (/ (series '("a"))))
(eval:error (mod (col "v")))
(~> (dataframe [v '(10 25 7)])
    (with-columns (/ (col "v"))))
(+ (series '((1 2) (3)) #:name "l") (series '((10 20) (30))))
(* (series '((1 2) (3)) #:name "l") 2)
(/ (series '((1 2) (3)) #:name "l") 2)
(eval:error (+ (series '((1 2))) (series (list (vector 1 2)) #:dtype '(array i64 2))))
(eval:error (+ (series '((1 2))) (series '((1)))))
(~> (dataframe [u '((250)) #:dtype '(list u8)])
    (select (+ (col "u") (cast (lit 1) 'int32))))
(/ (series (list (hash "a" -7 "b" 1.5))) (series (list (hash "a" 2 "b" 0.5))))
(~> (dataframe [s (list (hash "a" -7 "b" 9))] [t (list (hash "a" 2 "b" 0))])
    (select (/ (col "s") (col "t"))))
(eval:error (~> (dataframe [s (list (hash "a" "x"))])
                (select (/ (col "s") 2))))]}

@defproc[(filter [d dataframe?] [predicate any/c]) dataframe?]{
  Keeps the rows of @racket[d] matching @racket[predicate], which may be a
  boolean expression — @racket[(filter df (> (col "value") 15))] — or a
  precomputed boolean-mask series. Returns a new dataframe. Applied to a
  non-dataframe it falls back to @racketmodname[racket/base]'s @racket[filter],
  so @racket[(filter even? '(1 2 3 4))] is @racket['(2 4)].}

@defproc*[([(sort [d dataframe?] [by (or/c col-expr/c (non-empty-listof col-expr/c))]
                  [#:descending descending (or/c boolean? (listof boolean?)) #f]
                  [#:nulls-last nulls-last (or/c boolean? (listof boolean?)) #f]
                  [#:maintain-order maintain-order boolean? #f])
            dataframe?]
           [(sort [lf lazyframe?] [by (or/c col-expr/c (non-empty-listof col-expr/c))]
                  [#:descending descending (or/c boolean? (listof boolean?)) #f]
                  [#:nulls-last nulls-last (or/c boolean? (listof boolean?)) #f]
                  [#:maintain-order maintain-order boolean? #f])
            lazyframe?]
           [(sort [s series?]
                  [#:descending descending boolean? #f]
                  [#:nulls-last nulls-last boolean? #f])
            series?]
           [(sort [e col-expr/c]
                  [#:descending descending boolean? #f]
                  [#:nulls-last nulls-last boolean? #f])
            Expr-ptr?]
           [(sort [lst list?] [less-than? (any/c any/c . -> . any/c)]
                  [#:descending descending boolean? #f]
                  [#:key extract-key (or/c #f (any/c . -> . any/c)) #f]
                  [#:cache-keys? cache-keys? boolean? #f])
            list?])]{
  Sorts a @tech{dataframe} or @tech{lazyframe} by @racket[by] (@tt{df.sort}):
  column names, expressions as long as the frame, or a list of both. Or sorts a series by its values (@tt{Series.sort}).
  Given an @tech{expression}, or a column name lifted with @racket[col], it
  builds the expression that sorts that one column (@tt{Expr.sort}), which
  prints as a @tt{sort}. Inside @racket[agg] or @racket[over] it sorts each
  group's values; a sort of one value per group, such as @racket[(sum "v")]
  or a literal, leaves that value as it is.

  Nulls come first, whatever the direction, unless @racket[nulls-last] is
  true; NaN sorts above every other float. For a frame, @racket[descending]
  and @racket[nulls-last] are each one boolean for every key or a list of one
  boolean per key. Rows that tie on every key keep their input order when
  @racket[maintain-order] is true, and are in no particular order otherwise.
  An expression that picks several columns, such as a selector, is one key.

  A sorted expression reorders its own column only, so in
  @racket[with-columns] it no longer lines up with the rest of its row. Use it
  in @racket[select] or @racket[agg], and @racket[sort-by] to reorder one
  column by others.

  On a list, @racket[sort] is @racketmodname[racket/base]'s, plus
  @racket[descending], which reverses the order and keeps equal elements in
  their input order, as Python's @tt{sorted(xs, reverse=True)} does. The
  other Polars keywords are a contract violation there.

  @examples[#:eval ev
(define flights
  (dataframe [carrier '("UA" "AA" "UA" "AA" "B6")]
             [delay (list 12 polars-null 340 -3 polars-null)]))
(sort flights "delay" #:descending #t)
(~> flights (sort "delay" #:descending #t #:nulls-last #t) (head 2))
(sort flights '("carrier" "delay")
      #:descending '(#f #t) #:nulls-last '(#f #t) #:maintain-order #t)
(sort flights (* (col "delay") -1) #:nulls-last #t #:maintain-order #t)
(sort flights (list "carrier" (abs (col "delay"))) #:descending '(#f #t) #:nulls-last #t)
(~> flights lazy (sort "delay" #:nulls-last #t) collect)
(sort (ref flights #:columns "delay") #:descending #t #:nulls-last #t)
(sort "delay" #:descending #t #:nulls-last #t)
(sort (max "delay") #:descending #t)
(sort (round (mean "delay")) #:descending #t)
(~> flights (group-by "carrier") (agg (sort (round (mean "delay")) #:descending #t)) (sort "carrier"))
(select flights (sort "delay" #:nulls-last #t))
(sort '(3 1 2) <)
(sort '(3 1 2) < #:descending #t)
(sort '((a . 1) (b . 2) (c . 1)) < #:key cdr #:descending #t)
(eval:error (sort flights (sum "delay")))
(eval:error (sort '(3 1 2) < #:nulls-last #t))]}

@defproc[(sort-by [x col-expr/c]
                  [#:by by (or/c col-expr/c (non-empty-listof col-expr/c))]
                  [#:descending descending (or/c boolean? (listof boolean?)) #f]
                  [#:nulls-last nulls-last (or/c boolean? (listof boolean?)) #f]
                  [#:maintain-order maintain-order boolean? #f])
         Expr-ptr?]{
  Builds the expression that reorders the column @racket[x] by the key or keys
  @racket[by] (@tt{Expr.sort_by}); a column name is lifted with @racket[col]
  in either place. The keywords mean what they mean for a frame
  @racket[sort]: one boolean, or one per key. The result keeps @racket[x]'s
  length and name. Inside @racket[agg] or @racket[over] it sorts each
  group's values, including when @racket[x] is itself computed per group,
  such as a @racketidfont{shift}.

  @examples[#:eval ev
(define scores
  (dataframe [name '("ann" "bob" "cy" "dee")]
             [score (list 3 polars-null 1 3)]))
(select scores (sort-by "name" #:by "score" #:descending #t #:nulls-last #t
                        #:maintain-order #t))
(select scores (sort-by "name" #:by '("score" "name") #:descending '(#t #f)))]}

@defproc[(arg-sort [x (or/c series? col-expr/c)]
                   [#:descending descending boolean? #f]
                   [#:nulls-last nulls-last boolean? #f])
         (or/c series? Expr-ptr?)]{
  The row numbers, from 0, that would put @racket[x] in order
  (@tt{Expr.arg_sort}), as @racket['uint32]s. @racket[gather] takes them.

  @examples[#:eval ev
(select scores (arg-sort "score" #:nulls-last #t))
(select scores (gather "name" (arg-sort "score" #:descending #t #:nulls-last #t)))
(arg-sort (series '("b" "a" "c")))
(eval:error (arg-sort scores))]}

@deftogether[(@defproc[(top-k [x (or/c dataframe? lazyframe? series? col-expr/c)]
                              [k (or/c uint32/c Expr-ptr?) 5]
                              [#:by by (or/c col-expr/c (non-empty-listof col-expr/c))]
                              [#:reverse reverse (or/c boolean? (listof boolean?)) #f])
                       (or/c dataframe? lazyframe? series? Expr-ptr?)]
              @defproc[(bottom-k [x (or/c dataframe? lazyframe? series? col-expr/c)]
                                 [k (or/c uint32/c Expr-ptr?) 5]
                                 [#:by by (or/c col-expr/c (non-empty-listof col-expr/c))]
                                 [#:reverse reverse (or/c boolean? (listof boolean?)) #f])
                       (or/c dataframe? lazyframe? series? Expr-ptr?)])]{
  The @racket[k] largest or smallest values (@tt{Expr.top_k},
  @tt{Expr.bottom_k}), in no promised order. Nulls are picked only when there
  are too few other values. The result has at most @racket[k] rows, so it
  belongs in @racket[select] or @racket[agg].

  On a frame, the @racket[k] rows that rank highest or lowest by the columns
  or expressions @racket[by], in that order, with null keys last (@tt{DataFrame.top_k}).
  @racket[#:by] is required there and refused elsewhere, and @racket[k] must
  be an integer, not an expression. @racket[#:reverse], one boolean or one
  per key, ranks a key the other way round. API gap: a column
  cannot be ranked by another one (@tt{top_k_by}); use @racket[sort-by] and
  @racket[head].

  @examples[#:eval ev
(top-k scores 2 #:by "score")
(bottom-k scores 2 #:by '("score" "name") #:reverse '(#t #f))
(top-k scores 1 #:by (~> (col "score") (- 3) abs))
(select scores (top-k "score" 2))
(bottom-k (series '(4 1 3 2)) 1)
(eval:error (top-k scores 2))]}

@deftogether[(@defproc[(select [d (or/c dataframe? lazyframe?)] [spec any/c] ...)
                       (or/c dataframe? lazyframe?)]
              @defproc[(with-columns [d (or/c dataframe? lazyframe?)] [spec any/c] ...)
                       (or/c dataframe? lazyframe?)])]{
  The @emph{select} and @emph{with_columns} contexts. Each @racket[spec] is a
  column name, a column index, an expression, a series, or a list of those
  (which is spliced); names and indices are lifted with @racket[col], and a
  series, as long as the frame, is the column of its name. @racket[select]
  returns a frame holding only the resulting columns; @racket[with-columns]
  adds them to (or replaces them in) the existing columns. Given a
  @tech{dataframe} they run eagerly and return a dataframe; given a
  @tech{lazyframe} they extend the plan and return a lazyframe.

  @examples[#:eval ev
(~> (dataframe [a '(1 2 3)]
               [b '(4 5 6)])
    (select "a" (alias (+ (col "a") (col "b")) "sum")))
(~> (dataframe [a '(1 2 3)])
    (with-columns (alias (* (col "a") 2) "double")))
(define stock (dataframe [item '("pen" "cup")] [sold '(4 7)]))
(with-columns stock (series '(5 7) #:name "sold") (series '(1.5 8.0) #:name "price"))
(eval:error (with-columns stock (series '(1 2 3) #:name "price")))]}

@defproc[(as-struct [input (or/c expr-input/c (listof expr-input/c))] ...+) Expr-ptr?]{
  One Struct column of the @racket[input]s (@tt{pl.struct}), in argument
  order and named after the first. An @racket[expr-input/c] is a column name,
  an expression, or any other value @racket[lit] takes but a symbol; a
  string is always a column, so @racket[(lit "x")] is the constant. A list is
  spliced, and an expression such as @racket[(all)] gives a field per column.
  @racket[alias] on an input names its field, and @racket[cast] gives the
  struct a schema. Two fields of one name raise when the plan runs.

  @examples[#:eval ev
(define points (dataframe [x '(1 2)] [y (list 3 polars-null)]))
(select points (alias (as-struct "x" "y") "pt"))
(select points (as-struct (alias "x" "a") (alias (+ (col "y") 1) "b")))
(dtype (ref (select points (cast (as-struct "x" "y") '(struct [x f64] [y i64]))) "x"))
(eval:error (select points (as-struct "x" (alias "y" "x"))))]}

@defproc[(concat-list [input (or/c expr-input/c (listof expr-input/c))] ...+) Expr-ptr?]{
  One List column that joins the @racket[input]s row by row
  (@tt{pl.concat_list}), named after the first. A list is joined and any
  other value is one element; a null list makes the row null, where a null
  scalar is a null element. The elements take the inputs' supertype, and
  inputs without one raise when the plan runs. An @racket[expr-input/c] is as
  for @racket[as-struct].

  @examples[#:eval ev
(with-columns points (alias (concat-list "x" "y" 0) "xs"))
(define list-pair (dataframe [a '((1 2) (3))] [b (list '(4) polars-null)]))
(select list-pair (concat-list "a" "b"))
(define arrays (dataframe [a '((1 2) (3 4)) #:dtype '(array i64 2)] [n '(5 6)]))
(eval:error (select arrays (concat-list "a" "n")))]}

@defproc[(cast [x (or/c Expr-ptr? series? string?)]
               [dtype (or/c dtype-spec? decimal-spec/c 'binary 'duration)])
         (or/c Expr-ptr? series?)]{
  Changes dtype. On an expression (or a column name, lifted with
  @racket[col]) it builds a cast expression, matching @tt{.cast}; on a series
  it converts eagerly and returns a series. @racket[dtype] takes the same
  spellings as @racket[series-cast], short (@racket['f64], @racket['i32],
  @racket['str]) or canonical (@racket['float64], @racket['int32],
  @racket['string]), as @racket[series]' @racket[#:dtype] does
  (@racket[dtype-spec?]), plus @racket['binary], @racket['duration] and
  @racket['(decimal precision scale)]. Any other value is a contract violation. A
  value that does not convert becomes null, except
  in a cast to an Enum, which raises as Python's default @tt{strict=True}
  does. On a series the error counts the column's values outside the
  categories and names the first ten distinct ones in sorted order, with
  the other distinct ones counted as @tt{, and K more}. On an expression it
  raises when the plan runs, under the verb that runs it, and counts what
  Polars' strict cast was given at once, as Python does. On a frame of
  several chunks, as @racket[vstack] makes, @racket[with-columns] and
  @racket[filter] count each chunk, and @racket[select] does once the frame
  is taller than twice Polars' thread count; otherwise @racket[select] and
  @racket[with-columns] count the whole column, and @racket[filter] the
  whole column of a frame narrower than the thread pool and each thread's
  part of one at least as wide. That holds when every expression the verb
  is given is elementwise; any other, such as @racket[count], makes it
  count the whole column. In
  @racket[agg] or @racket[over] it counts every group's values. That count includes nulls, and the message names no
  categories: it names the value of each of Polars' first missed rows in
  row order, repeats included, all of them up to three and otherwise the
  first two, and counts the other rows as @tt{, and K more rows}. A value holding a double quote or a NUL, a
  column name holding a single quote, or a @tt{POLARS_FMT_TABLE_CELL_LIST_LEN}
  other than Polars' default leaves the message as Polars' own text. A filter, @racket[head] or
  @racket[slice] before the cast, in a plan or a group, removes a row before
  the cast sees it.

  A cast to a zoned @racket['(datetime unit "Zone/Name")] keeps each
  instant: a naive datetime, or an integer count since the epoch, is read
  as UTC, as Python reads it. A cast from a zoned datetime to a naive one
  gives its UTC clock time; @racket[dt-replace-time-zone] keeps the local
  clock instead. A zone polars does not know raises, with the nearest name
  it does.

  @racket['(decimal precision scale)] has a precision from 1 to 38 and a
  scale from 0 to the precision. A value rounds to the scale, half to even,
  a string from its digits and a float once scaled as a double: 1.255 gives
  1.26 from a string and 1.25 from a float. One that needs more digits than
  the precision becomes null. A boolean or a temporal value does not cast to
  a Decimal and raises.

  Polars deprecates some casts, such as a string to a date. The call that runs
  one prints a warning to @racket[current-error-port], which names what to use
  instead if there is something.

  A cast can make a date or datetime outside the years -262143 to 262142,
  or a zoned one whose local clock is outside them, which @racket[series]
  and @racket[lit] refuse. @racket[ref], the
  conversions and a series' printing read it as the gregor value, but for a
  datetime in a zone other than UTC, whose local clock Polars cannot give:
  @racket[ref] and the conversions raise with Polars' reason, and the series
  prints that value as a placeholder. Polars cannot print one: a dataframe
  or expression holding one prints as a placeholder with Polars' reason, and
  @racket[display-dataframe], @racket[expr->string] and a cast to
  @racket['string] raise it.

  A @tech{nested dtype} target casts recursively. A target with an Enum
  anywhere is strict, as a cast to an Enum is; any other is non-strict.
  Polars has one strictness flag per cast, so an Enum leaf makes the
  target's other leaves strict too.

  @examples[#:eval ev
(~> (dataframe [v '(1 2 3)])
    (with-columns (cast "v" 'float64)))
(cast (series '("UA" "AA" "UA")) 'categorical)
(cast (series '(1 2 3)) 'f64)
(cast (series '("2024-01-02")) 'date)
(define prices (series '("1.25" "1.255" "soon" "123456789.12")))
(cast prices '(decimal 10 2))
(series->list (cast prices '(decimal 10 2)))
(cast (series '((1 2) (3))) '(list (decimal 6 1)))
(eval:error (cast prices '(decimal 5 6)))
(define-enum carriers UA AA)
(eval:error (cast (series '("UA" "B6")) carriers))
(eval:error (select (dataframe [c '("UA" "B6")]) (cast "c" carriers)))
(define repeated (series (for/list ([i 5]) "B6") #:name "c"))
(eval:error (cast repeated carriers))
(eval:error (select (dataframe repeated) (cast "c" carriers)))
(cast (series (list (datetime 2021 3 27 12))) '(datetime microseconds "Europe/Brussels"))
(eval:error (cast (series (list (datetime 2021 3 27 12)))
                  '(datetime microseconds "Europe/Brusels")))
(define far (cast (series '(2000000000) #:dtype 'i32 #:name "d") 'date))
(ref far 0)
(dataframe far)
(eval:error (cast far 'string))
(define far-zoned (cast (series '(9000000000000000000) #:dtype 'i64 #:name "k")
                        '(datetime microseconds "Europe/Brussels")))
far-zoned
(eval:error (ref far-zoned 0))
(define letter-lists
  (~> (dataframe ["g" '(1 1)] ["s" '("a" "z")])
      (group-by "g")
      (agg (col "s"))
      (ref "s")))
(dtype (cast letter-lists '(list categorical)))
(eval:error (cast letter-lists '(list (enum a b))))]}

@defproc[(vstack [top dataframe?] [bottom dataframe?]) dataframe?]{
  Stacks the rows of @racket[bottom] beneath those of @racket[top], which must
  have the same columns in the same order and dtypes (Polars' @tt{vstack});
  otherwise it raises with Polars' reason.

  @examples[#:eval ev
(define top (dataframe [v '(1 2)]))
(vstack top (dataframe [v '(3)]))
(eval:error (vstack top (dataframe [v '("3")])))]}

@defproc[(hstack [d dataframe?] [column series?] ...) dataframe?]{
  Appends each @racket[column] to @racket[d] (Polars' @tt{hstack}). A
  column must have @racket[d]'s height and a name @racket[d] lacks.

  @examples[#:eval ev
(hstack top (series '(10 20) #:name "w"))
(eval:error (hstack top (series '(10) #:name "w")))]}

@defproc[(with-column [d dataframe?] [column series?]) dataframe?]{
  Adds @racket[column] to @racket[d], or replaces the column of its name
  (@tt{df.with_columns(s)}). A one-row @racket[column] is repeated to
  @racket[d]'s height; any other length must equal it (a frame with no
  columns takes any length).

  @examples[#:eval ev
(with-column top (series '(10 20) #:name "w"))
(with-column top (series '(0) #:name "v"))
(shape (with-column (dataframe '()) (series '(1 2) #:name "w")))
(eval:error (with-column top (series '(1 2 3) #:name "w")))]}

@deftogether[(@defproc[(head [x (or/c series? dataframe? lazyframe? Expr-ptr?)] [n size/c])
                       any/c]
              @defproc[(tail [x (or/c series? dataframe? lazyframe? Expr-ptr?)] [n size/c])
                       any/c]
              @defproc[(slice [x (or/c series? dataframe? lazyframe? Expr-ptr?)]
                              [offset int64/c]
                              [length size/c]) any/c])]{
  The first @racket[n] rows, the last @racket[n] rows, or @racket[length] rows
  starting at @racket[offset], of the same kind as @racket[x] (Polars'
  @tt{head}, @tt{tail}, @tt{slice}); a negative @racket[offset] counts from
  the end. On an expression they change the length and belong inside
  @racket[select]. The counts are unsigned and the offset signed 64-bit
  integers, as Polars takes them; a count past the end takes every row.

  @examples[#:eval ev
(define nums (dataframe [v '(1 2 3 4 5)]))
(head nums 2)
(tail nums 2)
(slice nums -2 (expt 2 40))
(~> nums (select (slice (col "v") (- (expt 2 63)) (sub1 (expt 2 64)))))
(eval:error (head nums -1))]}

@deftogether[(@defproc[(unique [x (or/c series? dataframe? col-expr/c)]
                               [#:maintain-order maintain-order boolean? #f])
                       (or/c series? dataframe? Expr-ptr?)]
              @defproc[(drop-nulls [x (or/c series? dataframe? Expr-ptr?)]) any/c])]{
  @racket[unique] keeps one of each distinct value of a column or a series, or
  one of each distinct row of a frame, in no promised order (Polars'
  @tt{unique}). @racket[#:maintain-order], which a frame does not take, keeps
  the order in which values first appear. On a column it changes the length,
  so it belongs in @racket[select] or @racket[agg], where each group gets a
  list. @racket[drop-nulls] removes a series' nulls, or every row of a
  frame that holds a null (@tt{drop_nulls}); on an expression it changes the
  length and belongs inside @racket[select]. API gap: on a frame @racket[unique]
  takes no @tt{subset}, @tt{keep} or @tt{maintain_order}, and @racket[drop-nulls]
  no @tt{subset} (#134).

  @examples[#:eval ev
(define dups
  (dataframe [v (list 1 1 2 polars-null)]
             [w '("a" "a" "b" "c")]))
(sort (unique dups) "v")
(select dups (unique "v" #:maintain-order #t))
(~> dups (group-by "w") (agg (unique "v")) (sort "w"))
(unique (ref dups "w") #:maintain-order #t)
(eval:error (unique dups #:maintain-order #t))
(series->list (drop-nulls (ref dups "v")))
(drop-nulls dups)
(eval:error (unique '(1 1 2)))]}

@defproc[(reverse [x (or/c series? Expr-ptr? list?)]) (or/c series? Expr-ptr? list?)]{
  The values of a series or an expression in reverse order, or,
  on a list, @racketmodname[racket/base]'s @racket[reverse]. A column
  name is not lifted: write @racket[(col name)].

  @examples[#:eval ev
(reverse (series '(1 2 3) #:name "r"))
(~> (dataframe [c '(-5 12 31)]) (select (reverse (col "c"))))
(reverse '(1 2 3))
(eval:error (reverse "c"))]}

@defproc[(drop [d dataframe?] [names column-names/c]) dataframe?]{
  Removes the named column(s) (@tt{df.drop}), where a
  @racketidfont{column-names/c} is a name, a @tech{selector}, or a list of
  them. A name @racket[d] lacks, or one
  given twice, raises. Applied to a list it falls back to
  @racketmodname[racket/list]'s @racketid[drop].

  @examples[#:eval ev
(define pair (dataframe [a '(1)] [b '(2)]))
(drop pair "a")
(drop pair (cs:ends-with "b"))
(eval:error (drop pair '("a" "nope")))
(drop '(1 2 3) 1)]}

@defproc[(pivot [d dataframe?]
                [#:on on column-names/c]
                [#:index index column-names/c]
                [#:values values column-names/c]
                [#:agg agg (or/c #f 'none 'first 'sum 'min 'max 'mean 'count) 'first])
         dataframe?]{
  Spreads @racket[d] wide (@tt{df.pivot}): one row per distinct key of the
  @racket[index] columns (@racket['()] takes every column outside
  @racket[on] and @racket[values]), and one column per distinct value of
  @racket[on], sorted by value as Python's @tt{sort_columns=True}, holding the
  @racket[values] of that cell under @racket[agg]. As in Python, a
  @racket['sum] of an empty cell is 0 and @racket['count] is @tt{len};
  @racket[#f] and @racket['none] raise when a cell holds more than one value.
  A column @racket[d] lacks raises with Polars' reason.

  @examples[#:eval ev
(define sales
  (dataframe [store '("a" "a" "b")]
             [quarter '("q1" "q2" "q1")]
             [sales '(10 20 30)]))
(define by-quarter
  (sort (pivot sales #:on '("quarter") #:index '("store") #:values '("sales") #:agg 'sum)
        "store"))
by-quarter
(eval:error (pivot sales #:on '("nope") #:index '("store") #:values '("sales")))]}

@defproc[(unpivot [d dataframe?]
                  [#:on on column-names/c]
                  [#:index index column-names/c])
         dataframe?]{
  Melts @racket[d] long (@tt{df.unpivot}): each @racket[on] column becomes
  rows of a @racket["variable"] and a @racket["value"] column beside the
  @racket[index] columns; @racket[#:on '()] takes every column outside
  @racket[index], as Python's @tt{on=None}, and a selector that matches no
  column takes none. A column @racket[d] lacks raises with Polars' reason.

  @examples[#:eval ev
(unpivot by-quarter #:on '("q1" "q2") #:index '("store"))
(unpivot by-quarter #:on (cs:numeric) #:index "store")
(eval:error (unpivot by-quarter #:on '("nope") #:index '("store")))]}

@defproc[(explode [x (or/c dataframe? lazyframe? series? col-expr/c)]
                  [column (or/c string? exact-nonnegative-integer? Expr-ptr? list?)] ...
                  [#:empty-as-null empty-as-null boolean? #t]
                  [#:keep-nulls keep-nulls boolean? #t])
         (or/c dataframe? lazyframe? series? Expr-ptr?)]{
  One row per element of a List or Array column (@tt{df.explode}). A frame
  needs at least one @racket[column], given as to @racket[select] (an index
  on a @tech{dataframe} only); several explode together, must match in
  element count, and repeat the other columns. A series or an expression
  takes none, and a string is a column name, so @racket[(explode "v")] is an
  expression; there a flat column is unchanged.

  An empty row gives a null, or nothing with @racket[#:empty-as-null #f]; a
  null row gives a null, or nothing with @racket[#:keep-nulls #f]. Polars 2.0
  changes the first default to @racket[#f], and this one will follow it.
  Several columns must give each row the same element count, so with one of
  the two @racket[#f] a null beside an empty list raises.

  @examples[#:eval ev
(define posts
  (dataframe [id '("a" "b" "c")]
             [tags (list '("x" "y") '() polars-null)]))
(explode posts "tags")
(explode posts "tags" #:empty-as-null #f #:keep-nulls #f)
(~> posts (select (~> (col "tags") explode)))
(explode (series (list '(1 2) '() polars-null)))
(eval:error (explode posts "id"))]}

@defproc[(unnest [x (or/c dataframe? lazyframe?)]
                 [column (or/c string? exact-nonnegative-integer? Expr-ptr? list?)] ...
                 [#:separator separator (or/c #f string?) #f])
         (or/c dataframe? lazyframe?)]{
  Puts the fields of each Struct @racket[column] in its place
  (@tt{df.unnest}), one level deep. No @racket[column] means every Struct
  column, and @racket['()] none. A field whose name the frame already has
  raises, unless @racket[#:separator] puts the column's name and
  @racket[separator] before every field's.

  @examples[#:eval ev
(define residents
  (dataframe [name '("Ann" "Bob")]
             [home (list (hash "city" "Oslo" "zip" 1) polars-null)]))
(unnest residents "home")
(unnest residents #:separator "_")
(eval:error
 (unnest (dataframe [zip '(2)] [home (list (hash "city" "Oslo" "zip" 1))]) "home"))]}

@defproc[(join [left (or/c dataframe? lazyframe?)]
               [right (or/c dataframe? lazyframe?)]
               [#:on on (or/c #f (non-empty-listof utf-8-name/c)) #f]
               [#:left-on left-on (or/c #f (non-empty-listof utf-8-name/c)) #f]
               [#:right-on right-on (or/c #f (non-empty-listof utf-8-name/c)) #f]
               [#:how how (or/c 'inner 'left 'outer 'full 'cross 'semi 'anti) 'inner])
         (or/c dataframe? lazyframe?)]{
  Joins @racket[right], of the same kind as @racket[left], onto it on the
  shared key columns @racket[#:on], or on @racket[#:left-on] /
  @racket[#:right-on] (@tt{left.join(right, ...)}). A @racket['cross] join
  takes no keys, and @racket['full] is @racket['outer]. Eager on a
  @tech{dataframe}, deferred on a @tech{lazyframe}. As in Python Polars, only
  a @racket['cross] join promises a row order; sort the result when order
  matters. Keys whose dtypes differ, a key a frame lacks, or key lists of
  different lengths raise with Polars' reason.

  @examples[#:eval ev
(define left (dataframe [k '("a" "b")]
                         [v '(1 2)]))
(define right (dataframe [k '("a" "c")]
                          [w '(10 30)]))
(~> (join left right #:on '("k") #:how 'left) (sort "k"))
(join left right #:on '("k") #:how 'inner)
(join left right #:on '(#"k") #:how 'inner)
(eval:error (join left (dataframe [k '(1 2)]) #:on '("k")))
(eval:error (join left right))]}

@defproc[(join-asof [left dataframe?]
                    [right dataframe?]
                    [#:on on (or/c #f utf-8-name/c) #f]
                    [#:left-on left-on (or/c #f utf-8-name/c) #f]
                    [#:right-on right-on (or/c #f utf-8-name/c) #f]
                    [#:by by (or/c #f utf-8-names/c) #f]
                    [#:left-by left-by (or/c #f utf-8-names/c) #f]
                    [#:right-by right-by (or/c #f utf-8-names/c) #f]
                    [#:strategy strategy (or/c 'backward 'forward 'nearest) 'backward]
                    [#:tolerance tolerance
                                 (or/c #f int64/c (and/c real? (not/c exact-integer?)))
                                 #f])
         dataframe?]{
  Matches each row of @racket[left] to the nearest row of @racket[right] by
  the sorted key column @racket[#:on], or @racket[#:left-on] /
  @racket[#:right-on] (@tt{left.join_asof(right, ...)}): the last one at or
  before it for @racket['backward], the first at or after it for
  @racket['forward]. @racket[#:by], or equally long @racket[#:left-by] and
  @racket[#:right-by], match within equal groups only, and a key further than
  @racket[#:tolerance] away matches nothing.

  @examples[#:eval ev
(define readings (dataframe [t '(1 3 5)]
                            [v '(100 300 500)]))
(define offsets (dataframe [t '(1 2 4)]
                           [o '(10 20 40)]))
(join-asof readings offsets #:on "t")
(join-asof readings offsets #:on "t" #:tolerance 0)
(eval:error (join-asof readings offsets #:on "t" #:left-by '("v")))]}

@defproc/arguments[csv-read-arguments (read-csv [path path-string?] dataframe?)]{
  Reads CSV into a @tech{dataframe} (@tt{pl.read_csv}). @racket[path] may be
  a glob pattern (@litchar{*}, @litchar{?}, @litchar{[...]}): every matching
  file is read, in sorted filename order, and the files must share a header;
  @racket[#:glob #f] takes the path literally, and @litchar{[[]} matches a
  literal @litchar{[} in a pattern. A relative @racket[path] is resolved
  against @racket[current-directory], whose own name is never read as a
  pattern. A directory is an error: name its files with a pattern. A
  staging file that a killed write left (@litchar{.rkt-polars-}@italic{pid}@litchar{-}@italic{n}@litchar{.partial})
  is skipped by an extension pattern such as @litchar{dir/*.csv} and read
  by a bare @litchar{dir/*}.

  A @racket[csv-char/c] is one ASCII character other than newline or
  return; the integer contracts are @tech{integer ranges}. A name, a marker
  or a comment prefix may hold any character, a NUL included, as in Python.
  @racket[separator] defaults to @racket[#\,]; @racket[quote-char] must
  differ from it, and @racket[#:quote-char #f] turns quoting off. An
  @racket[eol-char/c] is any ASCII character; @racket[eol-char] ends a line
  and must differ from both (a return before a newline is dropped, so
  @litchar{\r\n} files need no option).
  Lines that start with @racket[comment-prefix] are skipped. The first
  @racket[skip-rows] rows of each file are skipped, quoting respected;
  @racket[skip-lines] skips lines instead, ignoring quotes, and only one of
  the two may be set. @racket[skip-rows-after-header] skips rows after the
  header, and @racket[n-rows] caps the rows read.
  A field equal to one of @racket[null-values] reads as null; given as an
  association list of column names and markers, each marker applies to its
  column only, and naming a column the file lacks is
  an error. A missing field reads as null, or as @racket[""] in a string
  column with @racket[#:missing-utf8-is-empty-string #t]. Column types
  are inferred from the first @racket[infer-schema-length] rows: @racket[#f]
  reads every row, and @racket[0], or @racket[#:infer-schema #f], makes every
  column a string. A count whose reservation, 24 bytes a row, exceeds the
  host's memory (a container's cgroup limit where one is set, or
  @tt{POLARS_OVERRIDE_TOTAL_MEMORY} bytes, a malformed value counting as 0),
  or above the rows a local input could hold (one a byte, after the most its
  compression can expand), reads every row, as @racket[#f] does. Deciding the
  second stats the inputs when the read or scan is built, so a pipe, a
  device or a file created after @racket[scan-csv] never bounds the count,
  and a count past a file's size then reads every row even if the file
  grows (or reports a size of 0 though it has content). Polars reserves
  room for the count before it reads, so a smaller count that is still
  enormous can exhaust memory and abort the process.
  @racket[schema-overrides] fixes the named columns' types. A
  @racket[csv-dtype/c] is any spelling @racket[series]' @racket[#:dtype]
  accepts except a duration and @racket['null], which Polars cannot read
  from CSV, an Enum and a zoned datetime (#170), and a @tech{nested
  dtype}; API gap: read the column as
  @racket['categorical], @racket['string] or a naive datetime and
  @racket[cast] it. Each column
  appears at most once (@racket[distinct-names?]), and naming a column the
  file lacks is an error. With
  @racket[#:ignore-errors #t] a field that does not parse reads as null,
  but a quoted field left unclosed at the end of the file in a String,
  Categorical or Time column, or a header name left unclosed, is an error
  either way. @racket[#:try-parse-dates #t] reads ISO
  dates, times of day and datetimes as @racket['date], @racket['time] and
  @racket['datetime] columns, and datetimes with a UTC offset as
  @racket['(datetime microseconds "UTC")], as Python does.
  @racket[#:decimal-comma #t] reads
  @litchar{1,5} as @racket[1.5]. @racket['utf8-lossy] replaces invalid UTF-8 with
  U+FFFD. A line with more fields than the header is an error, unless
  @racket[#:truncate-ragged-lines #t] drops the extra fields; an empty file is
  an error, unless @racket[#:raise-if-empty #f] reads it as an empty frame.

  @racket[new-columns] renames the file's first columns, header or
  @racket["column_1"]-style names alike; more names than the file has
  columns, or a name that ends up twice, is an error.
  @racket[row-index-name] adds a first column, @racket['uint32], numbering
  the rows from @racket[row-index-offset]; a name the file already uses is an
  error, and so is a row number past @racket[#xFFFFFFFF]. Every keyword that names a
  column --- @racket[columns], @racket[schema-overrides], a per-column
  @racket[null-values] --- names it as @racket[new-columns] leaves it, and a
  marker so named also counts when the column's type is inferred.

  @racket[columns], a @racket[columns/c], is @racket[#f] for every column, or
  a list of distinct names or of distinct positions (@racket[column-index/c],
  zero-based, negative from the end). @racket[read-csv] returns them in the
  file's order, after any row index column, which positions do not count.
  @racket['()] reads no columns: the frame is empty, or holds the row index
  alone, and no field is parsed, so malformed quoting is not reported. Python's @tt{read_csv} reads every column for @tt{[]}, and refuses a
  negative index. A name is matched literally. A name the file lacks, a
  position out of range or a column picked twice, as by @racket['(2 -1)], is
  an error.

  A gzip, zlib or zstd file is decompressed as it is read, judged by its
  first four bytes, so a plain file that starts like a zlib stream (a header
  beginning @litchar{x^}) fails to read or reads as garbage; a UTF-8 byte
  order mark at the start of the file avoids it. API gaps: no
  @tt{schema}, @tt{with_column_names}, @tt{include_file_paths} or
  @tt{missing_columns}.

  For a regular file the result is @racket[(collect (scan-csv path ....))]
  with the same keywords but @racket[#:columns], which @racket[scan-csv]
  lacks: @racket[select] from the plan instead. A single file read without
  @racket[n-rows], @racket[comment-prefix] or an empty @racket[columns] is
  read eagerly rather than through a plan, which is faster. A path that is
  not a regular file, such as a named pipe, is read eagerly whatever the
  keywords, since a plan maps its file into memory; with @racket[columns],
  every column of it is parsed before the others are dropped. With
  @racket[comment-prefix], a regular file with a quote in a comment line
  reads, where Python's @tt{read_csv} fails on it. One check is
  @racket[read-csv]'s own. When @racket[separator] is @racket[#f],
  @racket[new-columns] is empty, @racket[columns] is @racket[#f] and the
  file reads as one column, a row index aside, whose header splits on a tab,
  @litchar{;} or @litchar{|}, @racket[read-csv] raises an error naming the separator to
  pass --- unless the first row is not a string, or splits into a different
  number of fields. Passing a @racket[separator], even @racket[#\,], turns
  the check off.

  A failure names the operation, the path and the cause: the operating
  system's for a file that cannot be opened, Polars' own for input it cannot
  parse.

  The examples read @filepath{flights.tsv}, 102 rows of the nycflights13 data
  with @litchar{NA} for a missing value. Without @racket[#:separator] the
  separator check stops the read; with it, the first @litchar{NA} fails to
  parse, and @racket[#:null-values] fixes that:

  @examples[#:eval ev
(eval:error (read-csv "flights.tsv"))
(eval:error (read-csv "flights.tsv" #:separator #\tab))
(define flights (read-csv "flights.tsv" #:separator #\tab #:null-values "NA"))
(shape flights)
(null-count (ref flights #:columns "dep_delay"))
(~> (read-csv "flights.tsv" #:separator #\tab #:null-values '("NA" ""))
    (ref #:columns "arr_delay")
    null-count)]

  Failures. A missing file or an unwritable path reports the operating
  system's reason; a file in the wrong format reports Polars':

  @examples[#:eval ev #:label #f
(eval:error (read-csv "/no/such/file.csv"))
(define small (dataframe [v '(1 2)]))
(eval:error (write-parquet small "/no/such/dir/out.parquet"))]

  Here @racket[not-parquet] is a path in the temporary directory:

  @examples[#:eval ev #:hidden
(require (only-in racket/file delete-directory/files make-temporary-directory))
(define doc-data-dir (current-directory))
(define doc-temp-dir (make-temporary-directory "polars-doc-~a"))
(current-directory doc-temp-dir)
(define not-parquet "not-parquet.csv")]

  @examples[#:eval ev #:label #f
(write-csv small not-parquet)
(eval:error (read-parquet not-parquet))
(eval:error (read-ndjson not-parquet))]

  @examples[#:eval ev #:hidden
(current-directory doc-data-dir)
(delete-directory/files doc-temp-dir)]

  Types. @racket[#:ignore-errors] turns what does not parse into nulls;
  @racket[#:infer-schema-length] widens or narrows the rows types are
  inferred from; @racket[#:schema-overrides] and @racket[#:try-parse-dates]
  set them outright. An override for a column the file lacks is an error:

  @examples[#:eval ev #:label #f
(~> (read-csv "flights.tsv" #:separator #\tab #:ignore-errors #t)
    (ref #:columns "dep_delay")
    null-count)
(~> (read-csv "flights.tsv" #:separator #\tab #:infer-schema-length #f)
    (ref #:columns "dep_delay")
    dtype)
(~> (read-csv "flights.tsv" #:separator #\tab #:infer-schema-length 0)
    (ref #:columns "year")
    dtype)
(~> (read-csv "flights.tsv" #:separator #\tab #:null-values "NA"
              #:try-parse-dates #t
              #:schema-overrides '(("dep_delay" . f64) ("flight" . int32)))
    (select "dep_delay" "flight" "time_hour")
    (tail 3))
(eval:error (read-csv "flights.tsv" #:separator #\tab
                      #:schema-overrides '(("dep_dealy" . f64))))]

  Layout. @filepath{notes.csv} has a comment line, @litchar{;} between fields
  and @litchar{'} around a field that holds one; @filepath{latin1.csv} is not
  UTF-8:

  @examples[#:eval ev #:label #f
(read-csv "notes.csv" #:separator #\; #:comment-prefix "#" #:quote-char #\')
(eval:error (read-csv "notes.csv" #:separator #\; #:comment-prefix "#"))
(read-csv "parts/part-1.csv" #:has-header #f #:skip-rows 1)
(~> (read-csv "flights.tsv" #:separator #\tab #:null-values "NA" #:n-rows 2)
    (select "carrier" "flight" "dep_delay"))
(eval:error (read-csv "latin1.csv"))
(read-csv "latin1.csv" #:encoding 'utf8-lossy)]

  Files. A pattern reads every match, in filename order; one that matches
  nothing, a literal path with @racket[#:glob #f], and a directory are
  errors:

  @examples[#:eval ev #:label #f
(read-csv "parts/*.csv")
(eval:error (read-csv "parts/*.tsv"))
(eval:error (read-csv "parts/part-?.csv" #:glob #f))
(eval:error (read-csv "parts"))]

  Columns. @racket[#:columns] picks columns by name or position, in the
  file's order; @racket[#:new-columns] renames the first ones, and
  @racket[#:row-index-name] numbers the rows:

  @examples[#:eval ev #:label #f
(read-csv "flights.tsv" #:separator #\tab #:null-values "NA"
          #:columns '("carrier" "flight" "dep_delay")
          #:row-index-name "row" #:row-index-offset 1 #:n-rows 3)
(read-csv "flights.tsv" #:separator #\tab #:columns '(9 10) #:n-rows 2)
(read-csv "flights.tsv" #:separator #\tab #:columns '(0 -1) #:n-rows 2)
(eval:error (read-csv "flights.tsv" #:separator #\tab #:columns '(42)))
(shape (read-csv "parts/part-1.csv" #:columns '()))
(read-csv "parts/part-1.csv" #:columns '() #:row-index-name "row")
(read-csv "parts/part-1.csv" #:has-header #f #:skip-rows 1
          #:new-columns '("from" "to" "delay"))
(eval:error (read-csv "parts/part-1.csv" #:new-columns '("a" "b" "c" "d")))
(eval:error (read-csv "parts/part-1.csv" #:row-index-name "origin"))]

  Messy files. @filepath{stations.csv} opens with a line that is not data
  and holds a quote, separates fields with @litchar{;}, writes decimals
  with a comma, marks a missing temperature @litchar{-} and missing rain
  @litchar{n/a}, and has a line with a field too many. The note
  @litchar{-} is text, so the markers are per column:

  @examples[#:eval ev #:label #f
(eval:error (read-csv "stations.csv" #:skip-lines 1 #:separator #\;))
(define stations
  (read-csv "stations.csv" #:skip-lines 1 #:separator #\; #:decimal-comma #t
            #:null-values '(("temp" . "-") ("rain" . "n/a"))
            #:truncate-ragged-lines #t #:try-parse-dates #t))
stations
(~> (read-csv "stations.csv" #:skip-lines 1 #:separator #\; #:decimal-comma #t
              #:null-values '(("temp" . "-") ("rain" . "n/a"))
              #:truncate-ragged-lines #t #:missing-utf8-is-empty-string #t)
    (select "station" "note"))
(eval:error (read-csv "stations.csv" #:skip-lines 1 #:separator #\;
                      #:null-values '(("temperature" . "-"))))
(read-csv "parts/part-1.csv" #:skip-rows-after-header 1)
(~> (read-csv "flights.tsv" #:separator #\tab #:infer-schema #f)
    (ref #:columns "year")
    dtype)]

  Line ends and empty files. @filepath{eol.csv} ends each line with
  @litchar{;}, and @racket[nothing] is an empty file in the temporary
  directory:

  @examples[#:eval ev #:label #f
(read-csv "eol.csv" #:eol-char #\;)
(collect (scan-csv "eol.csv" #:eol-char #\; #:row-index-name "row" #:row-index-offset 1))]

  @examples[#:eval ev #:hidden
(define doc-temp-dir (make-temporary-directory "polars-doc-~a"))
(current-directory doc-temp-dir)
(define nothing "nothing.csv")
(call-with-output-file nothing void)]

  @examples[#:eval ev #:label #f
(eval:error (read-csv nothing))
(read-csv nothing #:raise-if-empty #f)]

  @examples[#:eval ev #:hidden
(current-directory doc-data-dir)
(delete-directory/files doc-temp-dir)]}

@defproc/arguments[csv-scan-arguments (scan-csv [path path-string?] lazyframe?)]{
  Starts a @tech{lazyframe} plan from CSV without reading it
  (@tt{pl.scan_csv}); the keywords are @racket[read-csv]'s but
  @racket[#:columns], which @racket[select] replaces. @racket[collect]
  runs the plan, and that is where a file that cannot be read, or a glob
  pattern that matches no file, is reported, and so is a row number past
  @racket[#xFFFFFFFF]. A staging file that a killed write left in a
  directory makes a read of that directory fail (``different file
  extensions''). Two keywords read the header
  here instead, and so report a file that cannot be read at once:
  @racket[schema-overrides], to report a column it names that the header
  lacks, and @racket[new-columns], to rename the header, which also reports
  a @racket[row-index-name] that one of the new names takes. The separator
  check does not apply, and a directory reads every file in it.

  @examples[#:eval ev
(~> (scan-csv "flights.tsv" #:separator #\tab #:null-values "NA")
    (filter (> (col "dep_delay") 30))
    (select "carrier" "dep_delay")
    collect)
(~> (scan-csv "parts/*.csv") (group-by "origin") (agg (sum "dep_delay")) collect)
(shape (collect (scan-csv "flights.tsv")))
(define plan (scan-csv "/no/such/file.csv"))
(eval:error (collect plan))
(define no-match (scan-csv "parts/*.tsv"))
(eval:error (collect no-match))
(eval:error (scan-csv "flights.tsv" #:separator #\tab
                      #:schema-overrides '(("dep_dealy" . f64))))
(~> (scan-csv "parts/part-1.csv" #:new-columns '("from" "to") #:row-index-name "row")
    (filter (> (col "dep_delay") 3))
    collect)
(eval:error (scan-csv "/no/such/file.csv" #:new-columns '("from" "to")))]}

@defproc/arguments[csv-write-arguments (write-csv [frame dataframe?] [path path-string?] void?)]{
  Writes @racket[frame] to @racket[path] as CSV (@tt{df.write_csv}), replacing
  the file. The header row comes first unless @racket[#:include-header #f],
  after a UTF-8 byte order mark with @racket[#:include-bom #t].
  @racket[separator] and @racket[quote-char] are @racket[csv-char/c]s that
  must differ; @racket[line-terminator] ends every row; a null is written as
  @racket[null-value]. @racket[quote-style] quotes a field only when it
  holds the separator, the quote or a line end (@racket['necessary]),
  always, when it is not a number (@racket['non-numeric]), or never, which
  can write a file that does not read back. @racket[batch-size] is the rows
  each thread formats at a time; a batch larger than @racket[frame] writes
  it in one.

  @racket[datetime-format], @racket[date-format] and @racket[time-format]
  are @hyperlink["https://docs.rs/chrono/latest/chrono/format/strftime/index.html"]{chrono}
  format strings, by default ISO 8601 at the column's precision; a zoned
  datetime is written as its local time and UTC offset,
  @tt{2021-03-27T12:00:00.000000+0100}, as Python does. A format, the line
  terminator and the null value may hold any character, a NUL included, as
  in Python.
  @racket[float-precision] fixes the digits after the decimal point; a
  @racket[float-precision/c] is at most 65535, the most Rust formats;
  @racket[float-scientific] writes every float in scientific notation
  (@racket[#t]), none (@racket[#f]), or as Polars does by default
  (@racket['auto]): the shortest digits that read back
  exactly, in scientific notation for very small or large magnitudes.
  @racket[#:decimal-comma #t] writes @litchar{1,5}, quoting it when the
  separator is a comma.

  An existing file is replaced atomically, keeping its permission bits but
  not its owner, ACLs, extended attributes or hard links; the directory
  must be writable. A failure names the path and the cause, the operating
  system's for a path that cannot be created and Polars' for a value it
  cannot format, and leaves an existing file as it was. API gap: no
  compressed output (@tt{compression}).

  @examples[#:eval ev #:hidden
(require racket/file)
(define doc-temp-dir (make-temporary-directory "polars-doc-~a"))
(define out (build-path doc-temp-dir "out.csv"))]
  Here @racket[out] is a path in the temporary directory, and
  @racket[stations] the frame read above:

  @examples[#:eval ev #:label #f
(write-csv stations out #:separator #\; #:decimal-comma #t #:null-value "-"
           #:date-format "%d.%m.%Y" #:time-format "%H:%M")
(display (file->string out))
(write-csv (select stations "station" "note") out #:include-header #f
           #:quote-style 'always #:line-terminator "\r\n")
(file->string out)
(write-csv (select stations "station" "temp") out #:float-precision 2)
(display (file->string out))
(write-csv (select stations "station" "temp") out #:float-scientific #t)
(display (file->string out))
(write-csv (~> (read-csv "flights.tsv" #:separator #\tab #:null-values "NA"
                         #:try-parse-dates #t #:n-rows 2)
               (select "carrier" "flight" "time_hour"))
           out #:datetime-format "%Y-%m-%dT%H:%M" #:quote-style 'non-numeric
           #:include-bom #t #:batch-size 1)
(file->string out)]

  @examples[#:eval ev #:hidden
(current-directory doc-temp-dir)
(define out "out.csv")]

  @examples[#:eval ev #:label #f
(eval:error (write-csv stations out #:date-format "%H"))
(eval:error (write-csv stations "/no/such/dir/out.csv"))]

  @examples[#:eval ev #:hidden
(current-directory doc-data-dir)
(delete-directory/files doc-temp-dir)]}

@defproc/arguments[parquet-read-arguments (read-parquet [path path-string?] dataframe?)]{
  Reads Parquet into a @tech{dataframe} (@tt{pl.read_parquet}): it is
  @racket[(collect (scan-parquet path ....))] with the same keywords, then
  @racket[columns]. @racket[path] is a glob pattern: the matching files stack
  in sorted filename order, and one that matches nothing is an error;
  @racket[#:glob #f] takes it literally. A directory reads every file in it
  and adds its @litchar{key=value} subdirectory names as columns; a single
  file or a pattern adds none, and neither does a directory whose own path
  holds @litchar{[}, @litchar{*} or @litchar{?}. A relative @racket[path] is
  resolved against @racket[current-directory], whose own name is never read
  as a pattern. A staging file that a killed write left
  (@litchar{.rkt-polars-}@italic{pid}@litchar{-}@italic{n}@litchar{.partial})
  is skipped by an extension pattern such as @litchar{dir/*.parquet}, read
  by a bare @litchar{dir/*}, and makes a read of the directory fail.

  @racket[columns], a @racket[columns/c] as in @racket[read-csv], picks
  columns in the order given; @racket['()] picks none. A row index or file
  path column counts as a column: a position counts it, and it is dropped
  unless picked. A name the file lacks, a position out of range or a column
  picked twice is an error. A name is matched literally.
  @racket[n-rows] caps the rows read. @racket[row-index-name] adds a first
  column numbering the rows from @racket[row-index-offset]; a row number
  past @racket[#xFFFFFFFF] is an error.
  @racket[include-file-paths] adds a column of that name holding each row's
  file as a complete path. When the files a pattern matches differ, a file
  that lacks a column of the first is an error unless
  @racket[#:missing-columns 'insert], which fills it with nulls.
  @racket[parallel], a @racket[parquet-parallel/c] (@racket['auto],
  @racket['columns], @racket['row-groups], @racket['prefiltered] or
  @racket['none]), sets how the reader divides the work (over columns, row
  groups, both after evaluating a pushed-down filter, or not at all),
  @racket[#:use-statistics #f] stops it skipping row groups by their
  statistics,
  @racket[low-memory] trades speed for memory and @racket[rechunk] makes
  each column contiguous; none of the four changes the result.

  Categorical, Enum and Decimal columns keep their dtypes
  (@secref["ref-categorical"]), and a datetime column its unit and time
  zone. A file Polars cannot read raises
  @racket[exn:fail] with Polars' reason, even where Polars itself panics.
  API gaps: no @tt{schema}, @tt{extra_columns}, @tt{use_pyarrow} or hive
  options.

  @examples[#:eval ev #:hidden
(require racket/file)
(define parquet-dir (make-temporary-directory "polars-doc-~a"))
(for ([i '(1 2 3)])
  (write-parquet (read-csv (format "parts/part-~a.csv" i))
                 (build-path parquet-dir (format "part-~a.parquet" i))))
(define produce (read-parquet "produce.parquet"))
(define mixed-dir (build-path parquet-dir "mixed"))
(make-directory mixed-dir)
(write-parquet produce (build-path mixed-dir "a.parquet"))
(write-parquet (select produce "item") (build-path mixed-dir "b.parquet"))]
  @examples[#:eval ev
(read-parquet "produce.parquet")
(read-parquet (build-path parquet-dir "*.parquet"))
(read-parquet "flights.parquet" #:columns '("carrier" "dep_delay") #:n-rows 3)
(read-parquet "flights.parquet" #:columns '(0 1 -1) #:n-rows 2
              #:row-index-name "row" #:row-index-offset 1)
(shape (read-parquet "produce.parquet" #:columns '()))
(column-names (read-parquet "produce.parquet" #:include-file-paths "file"))
(shape (read-parquet "flights.parquet" #:parallel 'row-groups #:use-statistics #f
                     #:low-memory #t #:rechunk #t))
(shape (read-parquet "produce.parque?"))
(eval:error (read-parquet "produce.parque?" #:glob #f))
(eval:error (read-parquet "produce.parquet" #:columns '("item" "colour")))
(eval:error (parameterize ([current-directory parquet-dir])
               (read-parquet "mixed/*.parquet")))
(parameterize ([current-directory parquet-dir])
  (read-parquet "mixed/*.parquet" #:missing-columns 'insert))]}

@defproc/arguments[parquet-scan-arguments (scan-parquet [path path-string?] lazyframe?)]{
  Starts a @tech{lazyframe} plan from Parquet without reading it
  (@tt{pl.scan_parquet}); the keywords are @racket[read-parquet]'s, without
  @racket[#:columns] (@racket[select] instead) and with @racket[cache],
  which keeps what the scan reads for a plan that uses it more than once.
  @racket[collect] runs the plan, and that is where a file that cannot be
  read, a pattern that matches nothing, or a row number past
  @racket[#xFFFFFFFF] is reported. A staging file is treated as by
  @racket[read-parquet]. Polars reads only
  the columns the plan uses, and skips row groups its filter rules out;
  @racket[explain] shows both.

  @examples[#:eval ev
(~> (scan-parquet "flights.parquet")
    (filter (> (col "dep_delay") 20))
    (select "carrier" "dep_delay")
    collect)
(collect (scan-parquet (build-path parquet-dir "part-*.parquet") #:n-rows 3))
(collect (scan-parquet "produce.parquet" #:cache #f #:row-index-name "row"))
(eval:error (scan-parquet "flights.parquet" #:parallel 'row_groups))]}

@defproc/arguments[parquet-write-arguments (write-parquet [frame dataframe?] [path path-string?] void?)]{
  Writes @racket[frame] to Parquet (@tt{df.write_parquet}).
  @racket[compression], a @racket[parquet-compression/c] (@racket['uncompressed],
  @racket['snappy], @racket['gzip], @racket['brotli], @racket['lz4] or
  @racket['zstd]), picks the codec; @racket[compression-level] sets its
  level, within 0 to 9 for @racket['gzip] (default 6), 0 to 11 for
  @racket['brotli] (default 1) and 1 to 22 for @racket['zstd] (default 3),
  and the other codecs ignore it. @racket[statistics], a
  @racket[parquet-statistics/c], writes each column chunk's minimum, maximum
  and null count by default; @racket[#f] writes none, @racket['full] also
  writes the distinct count (for boolean columns), and a list names the ones
  to write, any of @racket['min], @racket['max], @racket['null-count] and
  @racket['distinct-count]. @racket[row-group-size] puts that many rows in
  each row group, the last taking the rest; by default, or with @racket[0],
  Polars picks it. @racket[data-page-size] sets the bytes a data
  page aims for (default 1 MiB). A datetime's time zone is kept in the
  column's type. It replaces a file as @racket[write-csv] does. API gaps: @tt{partition_by}, @tt{metadata}, @tt{mkdir}.

  @examples[#:eval ev
(define out (build-path parquet-dir "produce.parquet"))
(write-parquet produce out #:compression 'gzip #:compression-level 9 #:statistics #f)
(read-parquet out)
(write-parquet produce out #:compression 'lz4 #:row-group-size 2
               #:statistics '(min max null-count distinct-count) #:data-page-size 4096)
(read-parquet out)
(write-parquet produce out #:statistics '(null-count))
(read-parquet out)
(eval:error (write-parquet produce out #:compression-level 30))
(eval:error (write-parquet produce out #:statistics '(min median)))
(eval:error (write-parquet produce "/no/such/dir/out.parquet"))]}

@deftogether[(@defproc/arguments[json-arguments (read-json [path path-string?] dataframe?)]
              @defproc[(write-json [d dataframe?] [path path-string?]) void?])]{
  Read a file holding one JSON array of objects into a @tech{dataframe}
  (@tt{pl.read_json}), and write a dataframe as one (@tt{df.write_json}).
  A lone object reads as one row. @racket[path] is literal; a directory is
  an error. A gzip, zlib or zstd file is decompressed first, recognised by
  its first bytes.

  Column types are inferred from the first @racket[infer-schema-length]
  objects, or from all of them for @racket[#f]; a key first seen later is an
  error. A later value of another JSON type converts where Polars can (a
  float truncates to an integer, a boolean reads as 0 or 1, a number out of
  the type's range reads as null) and is an error otherwise.
  @racket[schema] gives the columns in order: other keys are skipped and a
  column the file lacks reads as nulls. @racket[schema-overrides] retypes
  columns of the file or of @racket[schema]; naming any other column is an
  error. A @racket[json-schema/c] is a list of @racket[(cons name dtype)]
  pairs with distinct names, a name a string, and a dtype any @racket[series]
  @racket[#:dtype] spelling but an Enum or a @tech{nested dtype}. A string
  reads as the date,
  datetime or time the schema asks for, and as null where it does not
  parse.

  @racket[write-json] writes temporal values as strings, Categorical and
  Enum values as their names, and NaN and the infinities as @tt{null}, so
  reading them back needs a schema; a binary column is an error. It
  replaces a file as @racket[write-csv] does.

  @racketmodname[json] provides a @racket[read-json] and @racket[write-json]
  too, so @racket[(require polars json)] fails with ``identifier already
  required''. Rename or leave out @racketmodname[json]'s pair:

  @racketblock[
  (require polars (prefix-in js: json))
  (require polars (except-in json read-json write-json))
  ]

  @examples[#:eval ev #:hidden
(require racket/file)
(define json-dir (make-temporary-directory "polars-doc-~a"))
(define path (build-path json-dir "frame.json"))]
  @examples[#:eval ev
(define df (dataframe [foo '(1 2 3)]
                      [bar (list polars-null "bak" "baz")]))
(write-json df path)
(file->string path)
(read-json path)
(read-json "stations.json")
(read-json "stations.json"
           #:schema '(("day" . date) ("station" . categorical) ("reading" . f32)))
(~> (read-json "stations.json" #:schema-overrides '(("day" . date)))
    (select "day" "reading"))
(~> (read-json "stations.json" #:schema '(("day" . datetime))) (head 1))
(~> (read-json "stations.json" #:schema-overrides '(("reading" . i64)))
    (select "station" "reading"))
(eval:error (read-json "stations.json" #:infer-schema-length 1))
(eval:error (read-json "stations.json" #:schema-overrides '(("dya" . date))))]
  @examples[#:eval ev #:hidden
(delete-directory/files json-dir)]}

@deftogether[(@defproc/arguments[ndjson-arguments (read-ndjson [path path-string?] dataframe?)]
              @defproc/arguments[ndjson-arguments (scan-ndjson [path path-string?] lazyframe?)])]{
  Read newline-delimited JSON, one object a line, into a @tech{dataframe}
  (@tt{pl.read_ndjson}), or start a @tech{lazyframe} plan from it
  (@tt{pl.scan_ndjson}); @racket[read-ndjson] is
  @racket[(collect (scan-ndjson path ....))]. @racket[path] is a glob
  pattern: the matching files stack in sorted filename order, and a pattern
  matching nothing is an error, which @racket[scan-ndjson] leaves to
  @racket[collect]. A directory reads every file in it, and they must share
  one extension. A literal @litchar{[}, @litchar{*} or @litchar{?} in a
  file name is spelled @litchar{[[]}, @litchar{[*]} or @litchar{[?]}.

  Column types are inferred from the first @racket[infer-schema-length]
  lines, or from all of them for @racket[#f]. A key first seen later is
  left out, and a value that does not parse as its column's type is an
  error, or null with @racket[#:ignore-errors #t]. @racket[schema] and
  @racket[schema-overrides] work as for @racket[read-json], an override
  applying even with a schema; @racket[scan-ndjson] reports a bad override
  at once. An @racket[ndjson-schema/c] is a @racket[json-schema/c] whose
  dtypes are a boolean, a 32- or 64-bit integer, a float, a string, a date,
  a datetime, a categorical or @racket['null]; a @racket['null] column
  holds no value, and a value in the file for it is an error, as in Python.

  @racket[n-rows] caps the rows read. @racket[row-index-name] adds a first
  @racket['uint32] column of row numbers from @racket[row-index-offset];
  @racket[include-file-paths] adds a last column holding each row's file;
  the two name different columns. @racket[rechunk] gathers the result into
  one chunk. Polars ignores @racket[batch-size] and @racket[low-memory].
  A gzip, zlib or zstd file is decompressed as it is read, recognised by
  its first bytes rather than its name.

  @examples[#:eval ev
(read-ndjson "stations.ndjson")
(~> (scan-ndjson "stations.ndjson")
    (filter (> (col "reading") 3))
    (select "station" "reading")
    collect)
(column-names (read-ndjson "stations.ndjson" #:include-file-paths "file"))
(read-ndjson "stations.ndjson" #:schema '(("station" . str) ("extra" . null)))
(eval:error (read-ndjson "stations.ndjson" #:schema '(("station" . str) ("note" . null))))
(eval:error (read-ndjson "stations.ndjson" #:infer-schema-length 1))
(~> (read-ndjson "stations.ndjson" #:infer-schema-length 1 #:ignore-errors #t)
    (select "station" "reading"))
(eval:error (scan-ndjson "stations.ndjson" #:schema-overrides '(("dya" . date))))]

  @examples-in-temporary-directory[#:eval ev
    #:setup [(for ([i '(1 2 3)])
               (write-ndjson (read-csv (build-path doc-data-dir "parts" (format "part-~a.csv" i)))
                             (format "part-~a.ndjson" i)))]
(read-ndjson "part-*.ndjson" #:n-rows 4 #:row-index-name "row")
(eval:error (read-ndjson "*.json"))]}

@defproc/arguments[ndjson-writer-arguments (write-ndjson [d dataframe?] [path path-string?] void?)]{
  Write @racket[d] as newline-delimited JSON, one object a line
  (@tt{df.write_ndjson}), with values written as @racket[write-json] writes
  them; a binary column is an error. @racket[compression] gzips or
  zstd-compresses the whole file at @racket[compression-level], 0 to 9 for
  gzip and 1 to 22 for zstd, or the codec's default for @racket[#f]; a
  level without a codec is a contract error. Unless
  @racket[check-extension] is @racket[#f], the path must end in
  @filepath{.gz} for gzip and @filepath{.zst} for zstd, and in neither for
  an uncompressed file. It replaces a file as @racket[write-csv] does.

  @examples-in-temporary-directory[#:eval ev
(define small (dataframe [a '(1 2)]))
(write-ndjson small "small.ndjson")
(file->string "small.ndjson")
(write-ndjson small "small.ndjson.gz" #:compression 'gzip)
(read-ndjson "small.ndjson.gz")
(eval:error (write-ndjson small "small.ndjson.zst"))
(eval:error (write-ndjson small "small.ndjson.zst"
                          #:compression 'zstd #:compression-level 30))]}

@deftogether[(@defproc[(lazy [d dataframe?]) lazyframe?]
              @defproc[(collect [lf lazyframe?]) dataframe?])]{
  @racket[lazy] turns a dataframe into a @tech{lazyframe} — a plan that
  @racket[select], @racket[with-columns], @racket[filter] and the other
  fluent operations extend without running anything — and @racket[collect]
  executes the plan and returns the resulting dataframe. A plan that cannot
  run, such as one reading a column the frame lacks, is reported by
  @racket[collect] with Polars' reason.

  @examples[#:eval ev
(define four (dataframe [v '(1 2 3 4)]))
(~> four lazy (filter (> (col "v") 2)) collect)
(eval:error (~> four lazy (filter (> (col "nope") 2)) collect))]}

@defproc[(explain [lf lazyframe?]
                  [#:optimized optimized boolean? #t]
                  [#:format format (or/c 'plain 'tree) 'plain])
         string?]{
  Returns the plan @racket[lf] would run, as text (@tt{lf.explain()}): the
  optimised plan, or with @racket[#:optimized #f] the plan as written;
  @racket['tree] draws it as a tree. Reading the optimised plan from the
  bottom up, a filter and a column selection that Polars pushed into a scan
  appear in the scan itself, as its @tt{SELECTION} and its
  @tt{PROJECT} count. A plan that cannot resolve, such as one naming a
  column its source lacks, is an error.

  @examples[#:eval ev
(define late
  (~> (scan-parquet "flights.parquet")
      (filter (> (col "dep_delay") 20))
      (select "carrier" "dep_delay")))
(displayln (explain late #:optimized #f))
(displayln (explain late))
(displayln (explain (select (lazy produce) "item") #:format 'tree))
(eval:error (explain (select (lazy produce) "colour")))
(eval:error (explain late #:format 'dot))]}

@deftogether[(@defproc[(group-by [d (or/c dataframe? lazyframe?)] [key (or/c string? Expr-ptr?)] ...+)
                       grouped?]
              @defproc[(agg [g grouped?] [agg-expr Expr-ptr?] ...) (or/c dataframe? lazyframe?)]
              @defproc[(grouped? [v any/c]) boolean?])]{
  @racket[group-by] captures @racket[d] and one or more group keys in a deferred
  @racket[grouped] handle — no work happens yet — so it threads cleanly.
  @racket[agg] consumes the handle, computing the aggregation expressions per
  group in a single pass, and returns a dataframe with one row per group. The
  split mirrors @tt{df.group_by("g").agg(...)}; the row order of the result is
  not guaranteed.

  @examples[#:eval ev
(~> (dataframe [k '("x" "y" "x")]
               [v '(1 2 3)])
    (group-by "k")
    (agg (alias (sum "v") "total")))]}

@defproc[(group-by-dynamic [d (or/c dataframe? lazyframe?)]
                           [index col-expr/c]
                           [#:every every string?]
                           [#:period period (or/c #f string?) #f]
                           [#:offset offset (or/c #f string?) #f]
                           [#:group-by group-by (or/c col-expr/c (listof col-expr/c)) '()]
                           [#:closed closed (or/c 'both 'left 'right 'none) 'left]
                           [#:label label (or/c 'left 'right 'datapoint) 'left]
                           [#:start-by start-by
                            (or/c 'window 'datapoint 'monday 'tuesday 'wednesday 'thursday
                                  'friday 'saturday 'sunday)
                            'window]
                           [#:include-boundaries include-boundaries boolean? #f])
         grouped?]{
  Groups the rows by windows on the column @racket[index], for @racket[agg]
  (@tt{DataFrame.group_by_dynamic}). A window starts every @racket[every] and is
  @racket[period] long, by default @racket[every]. A row is in each window that
  holds its index, and a window that holds no row gives no group.

  A duration is a string of numbers and units: @tt{y}, @tt{q}, @tt{mo}, @tt{w},
  @tt{d}, @tt{h}, @tt{m} (minutes), @tt{s}, @tt{ms}, @tt{us} and @tt{ns}, such as
  @racket["1mo"] or @racket["1h30m"]. For an integer index the unit is @tt{i}, as
  in @racket["10i"]. @racket[every] is more than zero, and @racket[period] is not
  negative. @racket[every] is in months, weeks, days or shorter units, not a mix:
  @racket["36h"], not @racket["1d12h"].

  The index is a date, a datetime or a 32- or 64-bit signed integer. It is sorted,
  within each group if there are keys, and has no nulls. A computed index replaces
  the column of its name, for the aggregates too, as in Python. With
  @racket[group-by], one key or a list of them, the windows are those of each group.

  @racket[offset] moves every window, and @racket[closed] says which ends belong to
  it. The first window starts at a multiple of @racket[every]; with
  @racket[start-by] it starts at the first row, whatever the @racket[offset], or at
  the weekday before it.
  @racket[label] is the index of a group in the result: the start of its window,
  the end, or its first row. @racket[include-boundaries] adds the start and the end
  as @tt{_lower_boundary} and @tt{_upper_boundary}.

  @examples[#:eval ev
(define till
  (dataframe [day (for/list ([d '(1 2 4 8 9)]) (date 2024 1 d))]
             [shop '("a" "b" "a" "a" "b")]
             [sold '(1 2 3 4 5)]))
(~> till (group-by-dynamic "day" #:every "3d") (agg (sum "sold")))
(~> till (group-by-dynamic "day" #:every "3d" #:start-by 'datapoint) (agg (sum "sold")))
(~> till
    (group-by-dynamic "day" #:every "1w" #:group-by "shop" #:include-boundaries #t)
    (agg (sum "sold")))
(~> till
    (group-by-dynamic "day" #:every "1w" #:period "2d" #:offset "1d"
                      #:closed 'both #:label 'right)
    (agg (sum "sold")))
(eval:error (~> till
                (sort "sold" #:descending #t)
                (group-by-dynamic "day" #:every "1w")
                (agg (sum "sold"))))
(eval:error (group-by-dynamic till "day" #:every "0d"))]}

@defproc*[([(rolling [d (or/c dataframe? lazyframe?)]
                     [index col-expr/c]
                     [#:period period string?]
                     [#:offset offset (or/c #f string?) #f]
                     [#:closed closed (or/c 'both 'left 'right 'none) 'right]
                     [#:group-by group-by (or/c col-expr/c (listof col-expr/c)) '()])
            grouped?]
           [(rolling [e col-expr/c]
                     [index col-expr/c]
                     [#:period period string?]
                     [#:offset offset (or/c #f string?) #f]
                     [#:closed closed (or/c 'both 'left 'right 'none) 'right])
            Expr-ptr?])]{
  Gives each row a window on the column @racket[index]: the @racket[period] that
  ends at the row, or that starts @racket[offset] from it. @racket[period] is more
  than zero. Durations, @racket[index] and @racket[group-by] are as in
  @racket[group-by-dynamic], but the index may also be an unsigned integer.

  Given a frame, the result is one group for each row, for @racket[agg]
  (@tt{DataFrame.rolling}). Given an expression, it is @racket[e] computed over each
  row's window (@tt{Expr.rolling}); without an aggregate it is a list.

  In @racket[over] and in @racket[agg], Polars does not check that an expression's
  index is sorted.

  @examples[#:eval ev
(~> till (rolling "day" #:period "3d") (agg (sum "sold")))
(~> till
    (rolling "day" #:period "3d" #:offset "0d" #:closed 'left #:group-by "shop")
    (agg (sum "sold")))
(with-columns till
  (~> (sum "sold") (rolling "day" #:period "3d") (alias "3-days"))
  (~> (col "sold") (- (rolling (mean "sold") "day" #:period "3d")) (alias "above"))
  (~> (sum "sold") (rolling "day" #:period "7d") (over "shop") (alias "shop-week")))
(select till (rolling "sold" "day" #:period "3d" #:offset "-1d" #:closed 'both))
(eval:error (rolling (sum "sold") "day" #:period "3d" #:group-by "shop"))]}

@defproc[(upsample [d dataframe?]
                   [index utf-8-name/c]
                   [#:every every string?]
                   [#:group-by group-by (or/c utf-8-name/c (listof utf-8-name/c)) '()]
                   [#:maintain-order maintain-order boolean? #f])
         dataframe?]{
  The rows of @racket[d] at every step of @racket[every] from the first
  @racket[index] to the last, with a row of nulls where @racket[d] has none
  (@tt{DataFrame.upsample}). A row between two steps is left out, and so is one
  whose @racket[index] is null. Without @racket[group-by], @racket[index] is the
  first column of the result.

  @racket[every] is a duration, more than zero, as in @racket[group-by-dynamic].
  The index is a column of dates, datetimes or 32- or 64-bit integers, and must be
  sorted. On a column of dates, an @racket[every] of less than a day repeats dates.

  @racket[group-by] is one name or a list of them, none of them @racket[index].
  Each group must be sorted by @racket[index]; it gets its own first and last
  step, and its keys are filled in on the new rows. @racket[#:maintain-order #t] keeps the groups in the order they first
  appear.

  Fill the nulls with @racket[forward-fill], @racket[interpolate] or
  @racket[fill-null].

  @examples[#:eval ev
(define inventory
  (dataframe [day (for/list ([d '(1 3 2 5)]) (date 2024 1 d))]
             [shop '("a" "a" "b" "b")]
             [on-hand '(9 7 4 1)]))
(define daily
  (upsample inventory "day" #:every "1d" #:group-by "shop" #:maintain-order #t))
daily
(with-columns daily (forward-fill "on-hand"))
(upsample (head inventory 2) "day" #:every "2d")
(eval:error (upsample inventory "day" #:every "1d"))]}

@defproc[(implode [x (or/c series? col-expr/c)]
                  [#:maintain-order maintain-order boolean? #t])
         (or/c series? Expr-ptr?)]{
  All the values as one list (@tt{Expr.implode}), which @racket[explode]
  undoes. In @racket[agg] a plain column is already that list. A series
  gives a series of one row, in order, and takes no
  @racket[#:maintain-order]; @racket[#:maintain-order #f] lets an
  expression's list come in any order.

  @examples[#:eval ev
(define keyed (dataframe [k '("a" "b" "a")] [v '(3 1 2)]))
(select keyed (implode "v"))
(~> keyed (group-by "k") (agg (~> (col "v") sort implode)) (sort "k"))
(implode (ref keyed "v"))
(eval:error (implode 1))]}

@defproc*[([(over [e col-expr/c]
                  [key col-expr/c] ...+
                  [#:mapping-strategy mapping-strategy
                   (or/c 'group-to-rows 'explode 'join) 'group-to-rows])
            Expr-ptr?]
           [(over [e col-expr/c]
                  [key col-expr/c] ...
                  [#:order-by order-by (or/c col-expr/c (non-empty-listof col-expr/c))]
                  [#:descending descending boolean? #f]
                  [#:nulls-last nulls-last boolean? #f]
                  [#:mapping-strategy mapping-strategy
                   (or/c 'group-to-rows 'explode 'join) 'group-to-rows])
            Expr-ptr?])]{
  A window function (@tt{Expr.over}): @racket[e] is computed within each
  group of the @racket[key]s — column names or expressions, as
  @racket[group-by] takes them — and broadcast back onto the group's rows
  rather than reduced to one row per group, so it belongs in
  @racket[with-columns] where @racket[agg] would collapse it. An aggregate
  is repeated on every row of its group; an expression that keeps one value
  per row, such as @racket[rank], is computed within the group and each
  value lands on the row it came from.

  With @racket[#:order-by] each group is computed in that order, as a running
  total by date needs, and the values still land on the rows they came from.
  @racket[#:descending] and @racket[#:nulls-last] are about that order, the
  latter for a single order key only. Then the keys may be left out, and the
  whole frame is one group.

  @racket[#:mapping-strategy] says where a group's values go:
  @racket['group-to-rows] to the group's rows, one each; @racket['join] to
  every row of the group, as one list, where an aggregate stays one value;
  @racket['explode] one after another, group by group, however many there are.
  An exploded column lines up only with others of the same keys, order and
  mapping: @racket[#:order-by] may change which group comes first.

  @examples[#:eval ev
(define kv (dataframe [k '("x" "y" "x")]
                      [v '(1 2 3)]))
(~> kv (group-by "k") (agg (alias (sum "v") "total")))
(~> kv (with-columns (~> (col "v") sum (over "k") (alias "total"))))
(define khv (dataframe [k '("a" "a" "a" "b")]
                       [h '("x" "y" "x" "x")]
                       [v '(1 2 3 4)]))
(~> khv (with-columns (~> (col "v") sum (over "k" "h") (alias "total"))
                      (~> (col "v") mean (over (col "k")) (alias "mean"))
                      (~> (col "v") (rank #:descending #t) (over "k") (alias "rank"))
                      (~> (col "v") max (over (> (col "v") 1)) (alias "band_max"))))
(define sales (dataframe [store '("a" "b" "a" "b")]
                         [day '(2 2 1 1)]
                         [sold '(10 20 30 40)]))
(~> sales (with-columns (~> (cum-sum "sold") (over "store" #:order-by "day") (alias "to_date"))
                        (~> (cum-sum "sold") (over #:order-by '("day" "store")) (alias "all"))))
(define dated (dataframe [store '("a" "b" "a" "a" "b")]
                         [day (list 2 2 polars-null 1 1)]
                         [sold '(10 20 30 40 50)]))
(~> dated (with-columns (~> (cum-sum "sold")
                            (over "store" #:order-by "day" #:descending #t)
                            (alias "undated_first"))
                        (~> (cum-sum "sold")
                            (over "store" #:order-by "day" #:descending #t #:nulls-last #t)
                            (alias "undated_last"))))
(with-columns sales (~> "sold" (over "store" #:mapping-strategy 'join) (alias "of_store")))
(~> sales (select (~> (all) (sort-by #:by "day") (over "store" #:mapping-strategy 'explode))))
(eval:error (over (col "v")))
(eval:error (select sales (over (head (col "sold") 1) "store")))]}

@deftogether[(@defproc[(rank [x col-expr/c]
                             [#:method method (or/c 'average 'min 'max 'dense 'ordinal) 'average]
                             [#:descending descending boolean? #f]
                             [#:seed seed (or/c uint64/c #f) #f])
                       Expr-ptr?]
              @defproc[(gather [x col-expr/c]
                               [indices (or/c Expr-ptr? series?
                                              (listof (or/c int64/c polars-null?)))])
                       Expr-ptr?])]{
  Ordering within a column (@tt{.rank}, @tt{.gather}); @racket[sort-by] is
  documented with the other sorts. @racket[rank] numbers each
  value by its place in the sorted order, ties resolved by
  @racket[#:method]; the result is @racket['uint32], or @racket['float64]
  for @racket['average]. @racket[gather] picks values by position, and a
  @racket[polars-null] position gives a null. Each
  lifts a column name with @racket[col], and each is computed per group
  under @racket[over].

  @examples[#:eval ev
(define scores (dataframe [name '("a" "b" "c" "d")]
                          [score '(30 10 30 20)]))
(~> scores
    (with-columns (~> (col "score") (rank #:method 'dense #:descending #t) (alias "dense"))
                  (~> (col "score") (rank #:method 'ordinal) (alias "ordinal"))))
(~> scores (select (gather "name" '(3 0))))
(~> scores (select (gather "score" (list 0 polars-null))))
(eval:error (rank "score" #:method 'first))]}

@deftogether[(@defproc[(shift [x col-expr/c]
                              [#:n n int64/c 1]
                              [#:fill-value fill-value any/c #f])
                       Expr-ptr?]
              @defproc[(diff [x col-expr/c]
                             [#:n n int64/c 1]
                             [#:null-behavior null-behavior (or/c 'ignore 'drop) 'ignore])
                       Expr-ptr?])]{
  @racket[shift] moves each value @racket[n] rows down, or up for a negative
  @racket[n], and fills the rows it vacates with null, or with
  @racket[fill-value] lifted by @racket[lit] (@tt{.shift}). @racket[diff] is
  each value less the one @racket[n] rows before it (@tt{.diff});
  @racket['drop] removes the leading nulls that leaves.

  @examples[#:eval ev
(define steps (dataframe [v '(1 3 6 10)]))
(select steps
        (alias (shift "v") "down")
        (alias (shift "v" #:n -1 #:fill-value 0) "up")
        (alias (diff "v") "change"))
(select steps (diff "v" #:null-behavior 'drop))
(eval:error (shift "v" #:n (expt 2 63)))]}

@deftogether[(@defproc[(cum-sum [x col-expr/c] [#:reverse reverse any/c #f]) Expr-ptr?]
              @defproc[(cum-prod [x col-expr/c] [#:reverse reverse any/c #f]) Expr-ptr?]
              @defproc[(cum-min [x col-expr/c] [#:reverse reverse any/c #f]) Expr-ptr?]
              @defproc[(cum-max [x col-expr/c] [#:reverse reverse any/c #f]) Expr-ptr?]
              @defproc[(cum-count [x col-expr/c] [#:reverse reverse any/c #f])
                       Expr-ptr?])]{
  Running sums, products, minima, maxima and counts of the non-null values,
  from the last row back when @racket[reverse] is true. A null row stays null, except in @racket[cum-count], which gives
  the count so far.

  @examples[#:eval ev
(define tally (dataframe [n (list 1 2 polars-null 4)]))
(select tally
        (alias (cum-sum "n") "sum") (alias (cum-prod "n") "prod")
        (alias (cum-min "n") "min") (alias (cum-max "n") "max")
        (alias (cum-count "n") "count"))
(select tally (cum-sum "n" #:reverse #t))
(eval:error (cum-sum 'n))]}

@deftogether[(@defproc[(forward-fill [x col-expr/c]
                                     [#:limit limit (or/c uint32/c #f) #f])
                       Expr-ptr?]
              @defproc[(backward-fill [x col-expr/c]
                                      [#:limit limit (or/c uint32/c #f) #f])
                       Expr-ptr?])]{
  Each null takes the nearest non-null value before it (@tt{.forward_fill})
  or after it (@tt{.backward_fill}); @racket[#:limit] caps how many nulls in
  a row one value fills.

  @examples[#:eval ev
(define gaps (dataframe [v (list 1 polars-null polars-null 4)]))
(select gaps
        (alias (forward-fill "v") "forward")
        (alias (forward-fill "v" #:limit 1) "forward_1")
        (alias (backward-fill "v") "backward"))
(eval:error (forward-fill "v" #:limit -1))]}

@deftogether[(@defproc[(is-null [x col-expr/c]) Expr-ptr?]
              @defproc[(is-not-null [x col-expr/c]) Expr-ptr?]
              @defproc[(is-nan [x col-expr/c]) Expr-ptr?]
              @defproc[(is-not-nan [x col-expr/c]) Expr-ptr?]
              @defproc[(is-finite [x col-expr/c]) Expr-ptr?]
              @defproc[(is-infinite [x col-expr/c]) Expr-ptr?]
              @defproc[(fill-null [x col-expr/c] [value any/c]) Expr-ptr?]
              @defproc[(fill-nan [x col-expr/c] [value any/c]) Expr-ptr?]
              @defproc[(drop-nans [x col-expr/c]) Expr-ptr?])]{
  Null and NaN tests, replacement of each null or NaN with @racket[value],
  lifted by @racket[lit], and removal of the NaNs. A NaN is not a null: the NaN tests give null on a null,
  @racket[fill-nan] keeps it and @racket[drop-nans] keeps its row.

  @examples[#:eval ev
(define sensor (dataframe [v (list 1.0 polars-null +nan.0 +inf.0)]))
(select sensor
        (alias (is-null "v") "null") (alias (is-not-null "v") "present")
        (alias (is-nan "v") "nan") (alias (is-not-nan "v") "number")
        (alias (is-finite "v") "finite") (alias (is-infinite "v") "infinite"))
(select sensor (alias (fill-null "v" 0.0) "fill-null") (alias (fill-nan "v" 0.0) "fill-nan"))
(select sensor (drop-nans "v"))
(eval:error (fill-null 5 0))]}

@defproc[(coalesce [input (or/c series? expr-input/c (listof (or/c series? expr-input/c)))] ...+)
         (or/c series? Expr-ptr?)]{
  The first @racket[input] that is not null in each row, left to right
  (@tt{pl.coalesce}), named after the first; null where all are. A string is
  a column and any other value a constant, so @racket[(lit "x")] is the
  string, and a list is spliced. The result has the inputs' supertype. When
  the first input is a series the result is a series, and the others may be
  series of its length.

  @examples[#:eval ev
(define contacts
  (dataframe [mobile (list "070" polars-null polars-null)]
             [home (list "08" "09" polars-null)]))
(with-columns contacts (alias (coalesce "mobile" "home" (lit "none")) "phone"))
(coalesce (series (list 1 polars-null)) 0)
(eval:error (coalesce))]}

@defproc[(interpolate [x (or/c series? col-expr/c)]
                      [#:method method (or/c 'linear 'nearest) 'linear])
         (or/c series? Expr-ptr?)]{
  Fills the nulls between two values (@tt{Expr.interpolate}).
  @racket['linear] spaces the filled values evenly between the two;
  @racket['nearest] repeats the closer one, and the later one at the midpoint.
  Leading and trailing nulls stay. Linear
  interpolation of integers gives @racket['float64]s, keeps the type of a
  date or time, and leaves a string or boolean column unchanged;
  @racket['nearest] refuses those two.

  @examples[#:eval ev
(define tides (dataframe [cm (list polars-null 10 polars-null polars-null 40)]))
(select tides
        "cm"
        (alias (interpolate "cm") "linear")
        (alias (interpolate "cm" #:method 'nearest) "nearest"))
(interpolate (series (list (date 2020 1 1) polars-null (date 2020 1 5))))
(eval:error (interpolate (series (list "a" polars-null "b")) #:method 'nearest))]}

@deftogether[(@defproc[(sum-horizontal [input (or/c expr-input/c (listof expr-input/c))] ...+
                                       [#:ignore-nulls ignore-nulls boolean? #t])
                       Expr-ptr?]
              @defproc[(mean-horizontal [input (or/c expr-input/c (listof expr-input/c))] ...+
                                        [#:ignore-nulls ignore-nulls boolean? #t])
                       Expr-ptr?]
              @defproc[(min-horizontal [input (or/c expr-input/c (listof expr-input/c))] ...+)
                       Expr-ptr?]
              @defproc[(max-horizontal [input (or/c expr-input/c (listof expr-input/c))] ...+)
                       Expr-ptr?])]{
  Reduce the inputs in each row (@tt{pl.sum_horizontal} and the others), named
  after the first. A string is a column, any other value a constant, and a list
  is spliced; an expression may stand for several columns, so
  @racket[(sum-horizontal (all))] adds up every one.

  Nulls are skipped: a row of nulls has the sum @racket[0] and is null in the
  other three. With @racket[#:ignore-nulls #f] any null makes the row's sum or
  mean null.

  @examples[#:eval ev
(define sales (dataframe [q1 (list 1 2 polars-null)] [q2 (list 10 polars-null polars-null)]))
(with-columns sales
  (alias (sum-horizontal "q1" "q2") "total")
  (alias (mean-horizontal "q1" "q2") "mean")
  (alias (max-horizontal "q1" "q2" 5) "at-least-5"))
(select sales
        (sum-horizontal (all) #:ignore-nulls #f)
        (alias (min-horizontal '("q1" "q2")) "least"))
(eval:error (sum-horizontal))
(eval:error (select sales (mean-horizontal "q1" (lit "x"))))]}

@deftogether[(@defproc[(any-horizontal [input (or/c expr-input/c (listof expr-input/c))] ...+)
                       Expr-ptr?]
              @defproc[(all-horizontal [input (or/c expr-input/c (listof expr-input/c))] ...+)
                       Expr-ptr?])]{
  Whether any, or every, input is true in each row (@tt{pl.any_horizontal},
  @tt{pl.all_horizontal}). Inputs are as for @racket[sum-horizontal]. A null
  is unknown, as in @racket[or] and @racket[and]: the result is null where it
  would decide. Either one turns an expression for several columns into a
  single predicate for @racket[filter].

  @examples[#:eval ev
(define checks (dataframe [a (list #t #f polars-null)] [b (list polars-null #t #f)]))
(with-columns checks
  (alias (any-horizontal "a" "b") "any")
  (alias (all-horizontal "a" "b") "all"))
(define scores (dataframe [x '(1 2 3)] [y '(0 5 6)]))
(filter scores (all-horizontal (> (all) 1)))
(eval:error (any-horizontal "a" 'b))]}

@defproc[(concat-str [input (or/c expr-input/c (listof expr-input/c))] ...+
                     [#:separator separator string? ""]
                     [#:ignore-nulls ignore-nulls boolean? #f])
         Expr-ptr?]{
  The inputs of each row as text, joined by @racket[separator]
  (@tt{pl.concat_str}). Inputs are as for @racket[sum-horizontal], so constant
  text needs @racket[lit]. A null makes the row null unless
  @racket[ignore-nulls] skips it.

  @examples[#:eval ev
(define people
  (dataframe [given '("Ada" "Alan" "Grace")]
             [family (list "Lovelace" polars-null "Hopper")]
             [born '(1815 1912 1906)]))
(with-columns people
  (alias (concat-str "given" "family" #:separator " ") "name")
  (alias (concat-str "given" "family" "born" #:separator " " #:ignore-nulls #t) "card"))
(select people (concat-str "given" (lit " (") "born" (lit ")")))
(eval:error (concat-str "given" #:separator 'dash))]}

@defproc*[([(replace [x (or/c series? col-expr/c)] [old hash?])
            (or/c series? Expr-ptr?)]
           [(replace [x (or/c series? col-expr/c)] [old any/c] [new any/c])
            (or/c series? Expr-ptr?)]
           [(replace-strict [x (or/c series? col-expr/c)]
                            [old hash?]
                            [#:default default any/c _absent]
                            [#:return-dtype return-dtype (or/c #f dtype-spec?) #f])
            (or/c series? Expr-ptr?)]
           [(replace-strict [x (or/c series? col-expr/c)]
                            [old any/c]
                            [new any/c]
                            [#:default default any/c _absent]
                            [#:return-dtype return-dtype (or/c #f dtype-spec?) #f])
            (or/c series? Expr-ptr?)])]{
  Swap values for others (@tt{Expr.replace}, @tt{Expr.replace_strict}).
  @racket[old] is a hash from old value to new, and then there is no
  @racket[new]; or a value or list of values, with @racket[new] a list as long
  or one value for them all. A string is a value here, not a column; an
  expression or a series supplies values too.

  @racket[replace] leaves every other value alone and keeps the column's
  dtype. @racket[replace-strict] gives the new values' dtype, or
  @racket[return-dtype], and raises on a value that @racket[old] leaves out,
  unless @racket[default] says what those become. A null stays null unless
  @racket[old] names @racket[polars-null] or there is a @racket[default].

  @examples[#:eval ev
(define shirts (dataframe [size (list "S" "M" "L" polars-null)] [sold '(4 7 2 1)]))
(with-columns shirts (alias (replace "size" (hash "S" "small" "L" "large")) "spelled"))
(replace (series '(1 2 99 98)) '(98 99) polars-null)
(select shirts (replace "size" '("S" "M") "small"))
(eval:error (select shirts (replace "sold" 7 "many")))
(with-columns shirts
  (alias (replace-strict "size" '("S" "M" "L") '(10 12 15)) "price")
  (alias (replace-strict "size" (hash "S" 10) #:default 12 #:return-dtype 'f32) "about"))
(eval:error (select shirts (replace-strict "size" (hash "S" 10))))]}

@defproc*[([(int-range [end (or/c exact-integer? col-expr/c)]
                       [#:dtype dtype symbol? 'int64]
                       [#:eager eager boolean? #f])
            (or/c Expr-ptr? series?)]
           [(int-range [start (or/c exact-integer? col-expr/c)]
                       [end (or/c exact-integer? col-expr/c)]
                       [step (and/c int64/c (not/c zero?)) 1]
                       [#:dtype dtype symbol? 'int64]
                       [#:eager eager boolean? #f])
            (or/c Expr-ptr? series?)])]{
  The integers from @racket[start], @racket[0] when left out, up to but not
  including @racket[end] (@tt{pl.int_range}), as the integer dtype
  @racket[dtype]. The result is an expression, or a series named
  @racket["literal"] when @racket[eager] is true. A bound may be an expression
  of one value, so @racket[(int-range (len))] numbers the rows.

  @examples[#:eval ev
(define queue (dataframe [desk '("a" "b" "a")] [who '("Ada" "Bo" "Cy")]))
(with-columns queue
  (alias (int-range (len)) "row")
  (~> (int-range 1 (+ (len) 1)) (over "desk") (alias "place")))
(int-range 1 10 3 #:eager #t)
(int-range 3 0 -1 #:dtype 'u8 #:eager #t)
(eval:error (int-range 0 5 0))
(eval:error (int-range 0 300 #:dtype 'u8 #:eager #t))]}

@deftogether[(@defproc[(date-range [start (or/c date? datetime? moment? col-expr/c)]
                                   [end (or/c date? datetime? moment? col-expr/c)]
                                   [interval string? "1d"]
                                   [#:closed closed (or/c 'both 'left 'right 'none) 'both]
                                   [#:eager eager boolean? #f])
                       (or/c Expr-ptr? series?)]
              @defproc[(datetime-range [start (or/c date? datetime? moment? col-expr/c)]
                                       [end (or/c date? datetime? moment? col-expr/c)]
                                       [interval string? "1d"]
                                       [#:closed closed (or/c 'both 'left 'right 'none) 'both]
                                       [#:time-unit time-unit
                                        (or/c #f 'milliseconds 'microseconds 'nanoseconds) #f]
                                       [#:time-zone time-zone (or/c #f string?) #f]
                                       [#:eager eager boolean? #f])
                       (or/c Expr-ptr? series?)])]{
  The dates or datetimes from @racket[start] to @racket[end], @racket[interval]
  apart (@tt{pl.date_range}, @tt{pl.datetime_range}). @racket[closed] says
  which of the two bounds to keep. The result is an expression, or a series
  named @racket["literal"] when @racket[eager] is true, and a bound may be an
  expression of one value.

  @racket[interval] is a Polars duration such as @racket["15m"], @racket["12h"],
  @racket["1w"] or @racket["1mo"], or several run together as in
  @racket["1d12h"]; @racket[date-range] takes whole days only. Months count
  from @racket[start], so a range from the 31st gives the last day of a
  shorter month.

  Without @racket[time-unit] datetimes keep the bounds' unit, microseconds for
  dates, or are in nanoseconds when @racket[interval] uses them. With
  @racket[time-zone] a bound without a zone is that zone's clock time. Hours
  and shorter are elapsed time, so below, noon becomes one o'clock when the
  clocks go forward; days and longer follow the calendar.

  @examples[#:eval ev
(date-range (date 2024 1 31) (date 2024 4 30) "1mo" #:eager #t)
(date-range (date 2024 1 1) (date 2024 1 4) #:closed 'left #:eager #t)
(define logged (dataframe [day (list (date 2024 1 3) (date 2024 1 1))]))
(select logged (date-range (min "day") (max "day")))
(datetime-range (datetime 2024 3 30 12) (datetime 2024 4 1) "12h"
                #:time-zone "Europe/Paris" #:eager #t)
(eval:error (date-range (date 2024 1 1) (date 2024 1 2) "6h"))
(eval:error (datetime-range (date 2024 1 1) (date 2024 1 2) "often"))]}

@defproc[(cut [x (or/c series? col-expr/c)]
              [breaks (listof real?)]
              [#:labels labels (or/c #f (listof string?)) #f]
              [#:left-closed left-closed boolean? #f]
              [#:include-breaks include-breaks boolean? #f])
         (or/c series? Expr-ptr?)]{
  The bin each value falls in, between the distinct finite numbers
  @racket[breaks] (@tt{Expr.cut}), as an Enum whose order is the bins'. One
  more label than breaks names the bins, all different; without
  @racket[labels] each is named by its interval. An interval includes its
  right end, or its left with @racket[left-closed]. With
  @racket[include-breaks] each value is a struct of the bin's right end,
  @tt{breakpoint}, and its label, @tt{category}. A null or NaN is in no bin.

  @examples[#:eval ev
(define guests (dataframe [who '("Ada" "Bo" "Cy" "Di")] [age '(12 34 65 71)]))
(with-columns guests
  (alias (cut "age" '(18 65)) "bin")
  (alias (cut "age" '(18 65) #:labels '("child" "adult" "senior") #:left-closed #t) "band"))
(cut (series '(12 71)) '(18) #:include-breaks #t)
(eval:error (cut "age" '(18 65) #:labels '("young" "old")))]}

@defproc[(qcut [x (or/c series? col-expr/c)]
               [quantiles (or/c (integer-in 1 65536) (listof (between/c 0 1)))]
               [#:labels labels (or/c #f (listof string?)) #f]
               [#:left-closed left-closed boolean? #f]
               [#:allow-duplicates allow-duplicates boolean? #f]
               [#:include-breaks include-breaks boolean? #f])
         (or/c series? Expr-ptr?)]{
  As @racket[cut], breaking at the column's own quantiles (@tt{Expr.qcut}): a
  list of them, or a number of equally likely bins. The result is a
  Categorical, since its bins depend on the values. Two quantiles at one value
  raise unless @racket[allow-duplicates], which leaves the bin between them
  empty.

  @examples[#:eval ev
(define scores (series '(55 61 70 88) #:name "score"))
(qcut scores 2 #:labels '("lower" "upper"))
(qcut scores '(0.25 0.75))
(eval:error (qcut (series '(1 1 1 2)) 4))
(qcut (series '(1 1 1 2)) 4 #:allow-duplicates #t)]}

@deftogether[(@defproc[(rolling-mean [x (or/c series? col-expr/c)]
                                     [window (or/c uint32/c string?)]
                                     [#:by by (or/c #f series? col-expr/c) #f]
                                     [#:min-samples min-samples (or/c #f uint32/c) #f]
                                     [#:weights weights (or/c #f (non-empty-listof rational?)) #f]
                                     [#:center center boolean? #f]
                                     [#:closed closed (or/c 'both 'left 'right 'none) 'right])
                       (or/c series? Expr-ptr?)]
              @defproc[(rolling-sum [x (or/c series? col-expr/c)]
                                    [window (or/c uint32/c string?)]
                                    [#:by by (or/c #f series? col-expr/c) #f]
                                    [#:min-samples min-samples (or/c #f uint32/c) #f]
                                    [#:weights weights (or/c #f (non-empty-listof rational?)) #f]
                                    [#:center center boolean? #f]
                                    [#:closed closed (or/c 'both 'left 'right 'none) 'right])
                       (or/c series? Expr-ptr?)]
              @defproc[(rolling-min [x (or/c series? col-expr/c)]
                                    [window (or/c uint32/c string?)]
                                    [#:by by (or/c #f series? col-expr/c) #f]
                                    [#:min-samples min-samples (or/c #f uint32/c) #f]
                                    [#:weights weights (or/c #f (non-empty-listof rational?)) #f]
                                    [#:center center boolean? #f]
                                    [#:closed closed (or/c 'both 'left 'right 'none) 'right])
                       (or/c series? Expr-ptr?)]
              @defproc[(rolling-max [x (or/c series? col-expr/c)]
                                    [window (or/c uint32/c string?)]
                                    [#:by by (or/c #f series? col-expr/c) #f]
                                    [#:min-samples min-samples (or/c #f uint32/c) #f]
                                    [#:weights weights (or/c #f (non-empty-listof rational?)) #f]
                                    [#:center center boolean? #f]
                                    [#:closed closed (or/c 'both 'left 'right 'none) 'right])
                       (or/c series? Expr-ptr?)]
              @defproc[(rolling-median [x (or/c series? col-expr/c)]
                                       [window (or/c uint32/c string?)]
                                       [#:by by (or/c #f series? col-expr/c) #f]
                                       [#:min-samples min-samples (or/c #f uint32/c) #f]
                                       [#:weights weights (or/c #f (non-empty-listof rational?)) #f]
                                       [#:center center boolean? #f]
                                       [#:closed closed (or/c 'both 'left 'right 'none) 'right])
                       (or/c series? Expr-ptr?)])]{
  The mean, sum, least value, greatest value or median of a window of rows, for
  each row (@tt{Expr.rolling_mean}).

  A number @racket[window] counts rows. The window ends at the current row, or is
  centered on it with @racket[center]. A string is a duration such as
  @racket["7d"], or @racket["7i"] for integers, measured back from the current
  row along @racket[by], a date, datetime or 32- or 64-bit integer column
  (@tt{Expr.rolling_mean_by}). It leaves out its start and keeps its end unless
  @racket[closed] says otherwise. For a series @racket[x], @racket[by] is a series.

  A window with fewer non-null values than @racket[min-samples] is null; the
  default is @racket[window], or with @racket[by] 1 (0 for a sum).

  @racket[weights] has a number for each row of the window, by which the row's
  value is multiplied. A mean is then divided by the sum of the weights. A median
  or a quantile multiplies nothing: a weight is how much its row counts, and every
  window must be full. A weighted column has no nulls. It holds numbers; a mean, a
  median or a quantile also takes dates and times.

  @examples[#:eval ev
(define visits (series '(1 4 2 9 3) #:name "visits"))
(rolling-mean visits 3)
(rolling-mean visits 3 #:center #t)
(rolling-mean visits 3 #:min-samples 1)
(rolling-mean visits 3 #:weights '(1 2 1))
(define stall
  (dataframe [day (for/list ([d '(1 2 4 5 9)]) (date 2024 3 d))]
             [sold '(3 5 2 8 4)]))
(with-columns stall
  (alias (rolling-sum "sold" "3d" #:by "day") "3-days")
  (alias (rolling-max "sold" "3d" #:by "day" #:closed 'left) "before"))
(select stall
  (alias (rolling-min "sold" 2) "min")
  (alias (rolling-median "sold" 3) "median"))
(rolling-sum (ref stall "sold") "3d" #:by (ref stall "day") #:min-samples 2)
(eval:error (rolling-mean visits "3d"))
(eval:error (rolling-mean visits 3 #:weights '(1 2)))]}

@defproc[(rolling-quantile [x (or/c series? col-expr/c)]
                           [q (real-in 0 1)]
                           [window (or/c uint32/c string?)]
                           [#:interpolation interpolation
                            (or/c 'nearest 'linear 'lower 'higher 'midpoint 'equiprobable)
                            'nearest]
                           [#:by by (or/c #f series? col-expr/c) #f]
                           [#:min-samples min-samples (or/c #f uint32/c) #f]
                           [#:weights weights (or/c #f (non-empty-listof rational?)) #f]
                           [#:center center boolean? #f]
                           [#:closed closed (or/c 'both 'left 'right 'none) 'right])
         (or/c series? Expr-ptr?)]{
  The quantile @racket[q] over the same windows as @racket[rolling-mean]
  (@tt{Expr.rolling_quantile}), interpolated as by @racket[quantile].

  @examples[#:eval ev
(rolling-quantile visits 0.25 3)
(rolling-quantile visits 0.25 3 #:interpolation 'linear)]}

@deftogether[(@defproc[(rolling-std [x (or/c series? col-expr/c)]
                                    [window (or/c uint32/c string?)]
                                    [#:ddof ddof uint8/c 1]
                                    [#:by by (or/c #f series? col-expr/c) #f]
                                    [#:min-samples min-samples (or/c #f uint32/c) #f]
                                    [#:weights weights (or/c #f (non-empty-listof rational?)) #f]
                                    [#:center center boolean? #f]
                                    [#:closed closed (or/c 'both 'left 'right 'none) 'right])
                       (or/c series? Expr-ptr?)]
              @defproc[(rolling-var [x (or/c series? col-expr/c)]
                                    [window (or/c uint32/c string?)]
                                    [#:ddof ddof uint8/c 1]
                                    [#:by by (or/c #f series? col-expr/c) #f]
                                    [#:min-samples min-samples (or/c #f uint32/c) #f]
                                    [#:weights weights (or/c #f (non-empty-listof rational?)) #f]
                                    [#:center center boolean? #f]
                                    [#:closed closed (or/c 'both 'left 'right 'none) 'right])
                       (or/c series? Expr-ptr?)])]{
  The standard deviation or variance over the same windows as
  @racket[rolling-mean] (@tt{Expr.rolling_std}). The divisor is the number of
  values less @racket[ddof]. With @racket[weights], a row counts as many times as
  its weight, and @racket[ddof] is ignored.

  @examples[#:eval ev
(rolling-std visits 3)
(rolling-var visits 3 #:ddof 0)]}

@defproc[(rolling-rank [x (or/c series? col-expr/c)]
                       [window (or/c uint32/c string?)]
                       [#:method method (or/c 'average 'min 'max 'dense 'random) 'average]
                       [#:seed seed (or/c #f uint64/c) #f]
                       [#:by by (or/c #f series? col-expr/c) #f]
                       [#:min-samples min-samples (or/c #f uint32/c) #f]
                       [#:center center boolean? #f]
                       [#:closed closed (or/c 'both 'left 'right 'none) 'right])
         (or/c series? Expr-ptr?)]{
  The rank, from 1, of each row's own value among those of its window, the same
  windows as for @racket[rolling-mean] (@tt{Expr.rolling_rank}). @racket[method]
  ranks equal values as in @racket[rank]; @racket['random] ranks them in a random
  order, which @racket[seed] fixes. With @racket[by], @racket[closed] is
  @racket['right] or @racket['both].

  @examples[#:eval ev
(rolling-rank visits 3)
(rolling-rank (series '(2 2 2)) 3 #:min-samples 1 #:method 'dense)
(rolling-rank (series '(2 2 2)) 3 #:min-samples 1 #:method 'random #:seed 1)]}

@deftogether[(@defproc[(rolling-skew [x (or/c series? col-expr/c)]
                                     [window uint32/c]
                                     [#:bias bias boolean? #t]
                                     [#:min-samples min-samples (or/c #f uint32/c) #f]
                                     [#:center center boolean? #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(rolling-kurtosis [x (or/c series? col-expr/c)]
                                         [window uint32/c]
                                         [#:fisher fisher boolean? #t]
                                         [#:bias bias boolean? #t]
                                         [#:min-samples min-samples (or/c #f uint32/c) #f]
                                         [#:center center boolean? #f])
                       (or/c series? Expr-ptr?)])]{
  The skewness or kurtosis of a window of rows, for each row
  (@tt{Expr.rolling_skew}), corrected for sample bias when @racket[bias] is
  @racket[#f]. A normal distribution has kurtosis 0, or 3 when @racket[fisher] is
  @racket[#f].

  @examples[#:eval ev
(rolling-skew visits 3)
(rolling-skew visits 3 #:bias #f)
(rolling-kurtosis visits 4)
(rolling-kurtosis visits 4 #:fisher #f #:bias #f)]}

@deftogether[(@defproc[(ewm-mean [x (or/c series? col-expr/c)]
                                 [#:com com (or/c #f (and/c rational? (>=/c 0))) #f]
                                 [#:span span (or/c #f (and/c rational? (>=/c 1))) #f]
                                 [#:half-life half-life (or/c #f (and/c rational? (>/c 0))) #f]
                                 [#:alpha alpha (or/c #f (and/c (>/c 0) (<=/c 1))) #f]
                                 [#:adjust adjust boolean? #t]
                                 [#:min-samples min-samples uint32/c 1]
                                 [#:ignore-nulls ignore-nulls boolean? #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(ewm-std [x (or/c series? col-expr/c)]
                                [#:com com (or/c #f (and/c rational? (>=/c 0))) #f]
                                [#:span span (or/c #f (and/c rational? (>=/c 1))) #f]
                                [#:half-life half-life (or/c #f (and/c rational? (>/c 0))) #f]
                                [#:alpha alpha (or/c #f (and/c (>/c 0) (<=/c 1))) #f]
                                [#:adjust adjust boolean? #t]
                                [#:bias bias boolean? #f]
                                [#:min-samples min-samples uint32/c 1]
                                [#:ignore-nulls ignore-nulls boolean? #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(ewm-var [x (or/c series? col-expr/c)]
                                [#:com com (or/c #f (and/c rational? (>=/c 0))) #f]
                                [#:span span (or/c #f (and/c rational? (>=/c 1))) #f]
                                [#:half-life half-life (or/c #f (and/c rational? (>/c 0))) #f]
                                [#:alpha alpha (or/c #f (and/c (>/c 0) (<=/c 1))) #f]
                                [#:adjust adjust boolean? #t]
                                [#:bias bias boolean? #f]
                                [#:min-samples min-samples uint32/c 1]
                                [#:ignore-nulls ignore-nulls boolean? #f])
                       (or/c series? Expr-ptr?)])]{
  The mean, standard deviation or variance of the rows up to each one, where
  older rows count for less (@tt{Expr.ewm_mean}). Each row weighs @math{1-α} times
  the row after it. Exactly one keyword gives the decay: @racket[alpha] itself,
  @racket[com] for @math{α = 1/(1+com)}, @racket[span] for @math{α = 2/(span+1)},
  or @racket[half-life], the number of rows in which a weight halves.

  With @racket[adjust] the weights are divided by their sum. Without it, each mean
  is @math{α} times its row plus @math{1-α} times the mean before. The result is
  null at a null, which still ages the rows before it unless @racket[ignore-nulls]
  is true, and at each row before the @racket[min-samples]th value. A standard
  deviation or variance is corrected for sample bias when @racket[bias] is
  @racket[#f].

  @examples[#:eval ev
(ewm-mean visits #:com 1)
(ewm-mean visits #:alpha 0.5)
(ewm-mean visits #:span 3 #:adjust #f)
(ewm-mean (series (list 1 polars-null 3)) #:half-life 1 #:ignore-nulls #t)
(ewm-std visits #:com 1 #:min-samples 3)
(ewm-var visits #:com 1 #:bias #t)
(eval:error (ewm-mean visits #:com 1 #:span 3))]}

@defproc[(ewm-mean-by [x (or/c series? col-expr/c)]
                      [by (or/c series? col-expr/c)]
                      [#:half-life half-life string?])
         (or/c series? Expr-ptr?)]{
  The exponentially weighted mean by time (@tt{Expr.ewm_mean_by}): a row's weight
  halves for each @racket[half-life] that passes along @racket[by], a date,
  datetime or 32- or 64-bit integer column. @racket[half-life] is a constant
  duration such as @racket["2d"], or @racket["2i"] for integers. For a series
  @racket[x], @racket[by] is a series.

  @examples[#:eval ev
(select stall (ewm-mean-by "sold" "day" #:half-life "2d"))
(eval:error (select stall (ewm-mean-by "sold" "day" #:half-life "1mo")))]}

@deftogether[(@defproc[(sum [v any/c] ...) any/c]
              @defproc[(mean [v any/c] ...+) any/c]
              @defproc[(min [v any/c] ...) any/c]
              @defproc[(max [v any/c] ...) any/c])]{
  These dispatch on their argument. Applied to a single series, they reduce it
  (dispatching on its dtype): @racket[min] and @racket[max] preserve the
  input dtype, as @racket[sum] does above 16 bits, while @racket[mean] of an
  integer, boolean or decimal series is a @racket[float64], so the mean of an
  integer series is a flonum (see @secref["promotion"]); a @racket['float32]
  series' mean is a @racket['float32] value, and a temporal mean is temporal, a date's a
  datetime. Applied to a single expression or a bare column-name
  string, they produce the corresponding aggregation expression — so
  @racket[(sum (col "value"))] reads like Polars' @tt{col("value").sum()} and is
  used inside @racket[agg] (see @secref["ref-fluent"]). Applied to anything else
  they fall back to the usual numeric behaviour, so @racket[(max 1 2 3)] still
  works.

  A series reduces as in Python Polars: to @racket[polars-null] where the
  reduction is undefined, and to zero for the @racket[sum] of no values.
  A string, temporal or categorical series has no @racket[sum], but a
  duration does, and a small integer one sums as @racket['int64], so its
  total does not wrap. A List, Array or Struct series has a @racket[mean] of
  @racket[polars-null] and no @racket[sum], @racket[min] or @racket[max]: they
  raise with Polars' reason, as @racket[std] and @racket[var] do.

  @examples[#:eval ev
(define s (series '(1 2 3 4) #:name "v"))
(list (sum s) (mean s) (min s) (max s))
(max 1 2 3)
(define nothing (series (list polars-null polars-null) #:name "n"))
(list (sum nothing) (mean nothing) (min nothing) (max nothing))
(define no-rows (series '() #:dtype 'int64))
(list (sum no-rows) (mean no-rows) (min no-rows) (max no-rows))
(sum (series '(#t #f #t)))
(sum (series '(100 100 100) #:dtype 'int8))
(mean (series '("a" "b")))
(mean (series (list (date 2020 1 2) (date 2020 1 1))))
(eval:error (sum (series '("a" "b"))))
(~> (dataframe nothing) (select (sum "n")))
(mean (series '((1 2) (3))))
(eval:error (min (series '((1 2) (3)))))]}

@deftogether[(@defproc[(count    [x (or/c series? string? Expr-ptr?)]) any/c]
              @defproc[(n-unique [x (or/c series? string? Expr-ptr?)]) any/c]
              @defproc[(median   [x (or/c series? string? Expr-ptr?)]) any/c]
              @defproc[(std [x (or/c series? string? Expr-ptr?)]
                            [#:ddof ddof uint8/c 1]) any/c]
              @defproc[(var [x (or/c series? string? Expr-ptr?)]
                            [#:ddof ddof uint8/c 1]) any/c]
              @defproc[(alias [e col-expr/c] [name string?]) Expr-ptr?])]{
  Aggregation-expression builders for use inside @racket[agg], alongside the
  expression arms of @racket[sum], @racket[mean], @racket[min] and @racket[max].
  Each accepts an expression or a bare column-name string (lifted with
  @racket[col]), so @racket[(count "value")] and @racket[(count (col "value"))]
  are equivalent. @racket[alias] names a result, matching Polars' @tt{.alias}:
  @racket[(alias (sum (col "value")) "total")]. @racket[std] and @racket[var]
  take a @racket[#:ddof] degrees-of-freedom adjustment, defaulting to 1.
  An @racket[alias] name may hold any character, a NUL included, as in Python.
  On a series they reduce at once, as in Python Polars. @racket[count] skips
  nulls and @racket[len] counts them. @racket[n-unique] counts null as one
  value. The
  @racket[std] and @racket[var] of fewer than @racket[(+ ddof 1)] values
  are @racket[polars-null], and a string, temporal or categorical series
  has neither, though a duration has a @racket[std].

  @examples[#:eval ev
(list (std nothing) (var nothing) (n-unique nothing))
(list (std (series '(5))) (std (series '(#t #f))) (n-unique (series (list 1 polars-null))))
(eval:error (var (series '("a" "b"))))
(list (count (series (list 1 polars-null))) (median (series '(1 2))))
(~> (dataframe nothing) (select (count "n")))
(~> (dataframe [a '(1)])
    (select (alias (col "a") "a\u0000b"))
    column-names)]}

@deftogether[(@defproc[(name-prefix [e col-expr/c] [prefix string?]) Expr-ptr?]
              @defproc[(name-suffix [e col-expr/c] [suffix string?]) Expr-ptr?]
              @defproc[(name-to-lowercase [e col-expr/c]) Expr-ptr?]
              @defproc[(name-to-uppercase [e col-expr/c]) Expr-ptr?]
              @defproc[(name-replace [e col-expr/c]
                                     [pattern (or/c string? regexp?)]
                                     [value string?]
                                     [#:literal literal boolean? #f])
                       Expr-ptr?]
              @defproc[(name-map [e col-expr/c] [rename (-> string? string?)]) Expr-ptr?]
              @defproc[(name-keep [e col-expr/c]) Expr-ptr?])]{
  @racket[e] with every column it gives renamed (@tt{.name.prefix},
  @tt{.name.suffix}, @tt{.name.to_lowercase}, @tt{.name.to_uppercase},
  @tt{.name.replace}, @tt{.name.map}), where @racket[alias] names one column.
  @racket[name-keep] undoes an @racket[alias] or a renaming: the name is that
  of the first column @racket[e] reads (@tt{.name.keep}).

  @racket[name-replace] replaces every match of @racket[pattern], a string in
  Polars' regular expression syntax or a Racket regexp, and @racket[value] may
  name a group of it, as in @racket["${1}"]. With @racket[literal] both are
  plain text, and a regexp is refused.

  @racket[rename] runs when a query first needs the names, once for each, and
  is remembered; what it raises is the query's error. Queries that run at the
  same time may each ask for a name, and all of them use the first answer.

  @examples[#:eval ev
(define sizes
  (dataframe [name '("Ada" "Bo")] ["width" '(1.5 2.5)] ["height" '(4.0 5.0)]))
(select sizes (name-prefix (cs:float) "in_"))
(select sizes (~> (col "width" "height") (* 2) (name-suffix "*2")))
(select sizes (name-to-uppercase (all)))
(select sizes (name-replace (cs:float) #rx"(.)i" "${1}y"))
(select sizes (name-replace (cs:float) "t" "T" #:literal #t))
(select sizes (name-map (all) (lambda (name) (substring name 0 1))))
(select sizes (~> (col "width") (+ (col "height")) (alias "sum") name-keep))
(eval:error (name-prefix (cs:float) 'in_))
(eval:error (select sizes (name-map "width" string-length)))]}

@defproc[(quantile [x (or/c series? string? Expr-ptr?)]
                   [q (or/c (real-in 0 1) (listof (real-in 0 1)) Expr-ptr?)]
                   [#:interpolation interpolation
                    (or/c 'nearest 'linear 'lower 'higher 'midpoint 'equiprobable)
                    'nearest])
         any/c]{
  The value below which the fraction @racket[q] of the values lie, nulls left
  out (@tt{Expr.quantile}); @racket[(quantile x 1/2 #:interpolation 'linear)]
  is the @racket[median]. When @racket[q] falls between two values,
  @racket[interpolation] picks one of them, their @racket['midpoint], or,
  with @racket['linear], a point between them in proportion. A list of
  fractions gives a list, on a whole column but not inside @racket[agg], as
  in Python Polars. On a series the result is a number, or a list of them,
  and @racket[polars-null] when there are no values.

  @examples[#:eval ev
(define requests
  (dataframe [shop '("Oslo" "Oslo" "Oslo" "Rome" "Rome")]
             [ms (list 10 20 polars-null 5 40)]))
(~> requests
    (group-by "shop")
    (agg (alias (quantile "ms" 0.95) "p95")
         (alias (quantile "ms" 0.95 #:interpolation 'linear) "p95-linear"))
    (sort "shop"))
(select requests (quantile "ms" '(0.25 0.75)))
(quantile (ref requests "ms") 0.5)
(quantile (ref requests "ms") '(0 1))
(eval:error (quantile "ms" 95))]}

@deftogether[(@defproc[(corr [a (or/c series? col-expr/c)] [b (or/c series? col-expr/c)]
                             [#:method method (or/c 'pearson 'spearman) 'pearson])
                       any/c]
              @defproc[(cov [a (or/c series? col-expr/c)] [b (or/c series? col-expr/c)]
                            [#:ddof ddof uint8/c 1])
                       any/c])]{
  The correlation (@tt{pl.corr}) and covariance (@tt{pl.cov}) of two columns,
  over the rows where neither is null. @racket['spearman] correlates the
  ranks. @racket[a] and @racket[b] must both be series, giving a number, or
  both be columns, giving an expression. The correlation of fewer than two
  rows, or with a constant column, is @racket[+nan.0]. The covariance is
  @racket[polars-null] when there are no rows, or when @racket[ddof] is too
  large for them.

  @examples[#:eval ev
(define plants
  (dataframe [cm '(10 20 30 40)] [leaves (list 4 9 polars-null 14)]))
(select plants
        (alias (corr "cm" "leaves") "corr")
        (alias (corr "cm" "leaves" #:method 'spearman) "rank-corr")
        (alias (cov "cm" "leaves") "cov"))
(corr (ref plants "cm") (ref plants "leaves"))
(eval:error (corr (ref plants "cm") "leaves"))]}

@deftogether[(@defproc[(first [x (or/c series? string? Expr-ptr? pair?)]) any/c]
              @defproc[(last  [x (or/c series? string? Expr-ptr? pair?)]) any/c])]{
  Dual-purpose. On an expression or column-name string they build the
  first/last-element aggregation (Polars' @tt{.first()} / @tt{.last()}), for use
  inside @racket[agg]. On a series they read its first or last row as
  @racket[series->list] does, not as @racket[ref] does, and
  @racket[polars-null] when it is empty. On a list they are the ordinary list
  accessors, so
  @racket[(first '(1 2 3))] is @racket[1] and @racket[(last '(1 2 3))] is
  @racket[3] — matching @racketmodname[racket/list].

  @bold{Name clash.} @racketmodname[racket/list] also exports @racket[first] and
  @racket[last] (along with @racket[count] and @racket[group-by], which polars
  exports too). Requiring both modules @emph{explicitly} —
  @racket[(require racket/list polars)] — is an error
  (@tt{identifier already required}). A plain @hash-lang[] @racketmodname[racket/base]
  program is unaffected, because @racketmodname[racket/base] does not export
  these names. See @secref["fluent-shadowing"] for how to take control.

  @examples[#:eval ev #:label #f
(first (series '((1 2) (3))))
(last (series (list (hash "a" 1) (hash "a" 2))))
(last (series '() #:dtype 'i64))
(first '(1 2 3))]}

@deftogether[(@defproc[(pow [x col-expr/c] [exponent (or/c Expr-ptr? real?)]) Expr-ptr?]
              @defproc[(round [x (or/c Expr-ptr? string? number?)]
                              [#:decimals decimals uint32/c 0]) any/c])]{
  Element-wise power (@tt{**}) and rounding to @racket[#:decimals] places
  (@tt{.round}). Each takes an expression or a bare column-name string (lifted
  with @racket[col]); @racket[round] on a plain number falls back to numeric
  rounding, where @racket[decimals] may be any number. Ties round to even in
  both cases, as in Python Polars and @racketmodname[racket/base]. See
  @secref["fluent-shadowing"].

  @examples[#:eval ev
(~> (dataframe [x '(-2.5 -1.5 0.5 1.5 2.5)])
    (select (round "x")))
(round 2.5)
(round 1234 #:decimals -2)
(eval:error (round "x" #:decimals -1))]}

@defproc[(sign [x col-expr/c]) Expr-ptr?]{
  The sign of each element (@tt{.sign}): @racket[-1], @racket[0] or
  @racket[1] in the column's own dtype, so a float column gives
  @racket[-1.0], @racket[0.0] and @racket[1.0].

  @examples[#:eval ev
(~> (dataframe [i '(-2 0 3)] [f '(-2.5 0.0 3.5)])
    (select (sign "i") (sign "f")))]}

@deftogether[(@defproc[(abs [x (or/c Expr-ptr? string? number?)]) any/c]
              @defproc[(sqrt [x (or/c Expr-ptr? string? number?)]) any/c]
              @defproc[(exp [x (or/c Expr-ptr? string? number?)]) any/c]
              @defproc[(floor [x (or/c Expr-ptr? string? number?)]) any/c]
              @defproc[(log [x (or/c Expr-ptr? string? number?)]
                            [#:base base (or/c #f (and/c real? positive?)) #f])
                       any/c]
              @defproc[(ceil [x col-expr/c]) Expr-ptr?]
              @defproc[(log1p [x col-expr/c]) Expr-ptr?]
              @defproc[(clip [x col-expr/c]
                             [#:lower lower any/c #f]
                             [#:upper upper any/c #f])
                       Expr-ptr?])]{
  Element-wise absolute value, square root, exponential, floor, logarithm
  (natural, or to @racket[base]), ceiling, @tt{log(1 + x)} and clamping to
  @racket[lower] and @racket[upper], either of which may be left out. On a
  plain number @racket[abs], @racket[sqrt],
  @racket[exp], @racket[floor] and @racket[log] are
  @racketmodname[racket/base]'s; see @secref["fluent-shadowing"].

  @examples[#:eval ev
(define readings (dataframe [x '(-2.25 0.5 4.0)]))
(select readings
        (alias (abs "x") "abs") (alias (sqrt (abs "x")) "sqrt")
        (alias (floor "x") "floor") (alias (ceil "x") "ceil"))
(select readings
        (alias (exp "x") "exp") (alias (log (abs "x") #:base 2) "log2")
        (alias (log1p (abs "x")) "log1p") (alias (clip "x" #:lower 0 #:upper 1) "clip"))
(list (abs -3) (sqrt 16) (floor 2.5) (log 8 #:base 2))
(eval:error (ceil 2.5))]}

@deftogether[(@defproc[(is-between [x col-expr/c] [lower any/c] [upper any/c]
                                   [#:closed closed (or/c 'both 'left 'right 'none) 'both])
                       Expr-ptr?]
              @defproc[(is-in [x col-expr/c] [rhs (or/c list? series? Expr-ptr?)])
                       Expr-ptr?])]{
  Range and membership predicates (@tt{.is_between}, @tt{.is_in}). Bounds are
  lifted with @racket[lit], so gregor dates and datetimes bound a temporal
  column (@secref["ref-temporal-values"]). A list @racket[rhs] holds integers,
  reals, strings, symbols (read as strings, as @racket[lit] reads them),
  booleans or gregor values, all of one kind, among which
  @racket[polars-null] may appear; a list of @racket[polars-null] alone is a
  @racket['null] list, as Python's @tt{[None]} is, and an empty list
  holds nothing, so every non-null element of @racket[x] gives @racket[#f].
  A null is never a member, so a null element of @racket[x] gives null.
  Its integers all fit Int64 or all lie from 0 to @racket[(sub1 (expt 2 64))]
  (UInt64); any other, such as a negative integer beside one past Int64,
  which Python reads as Int128, is a contract error. Integers and floats do not
  mix: a list holding an exact integer and a flonum (or an exact non-integer) is
  a contract error, as Python's @tt{is_in} raises a @tt{TypeError}; write the
  integers as floats (@racket[3.0]). Python reads @tt{[2.5, 1]}, whose first
  element is a float, as floats; either order is refused here. Its datetimes
  share one zone, or none: a list that mixes naive datetimes and moments, or
  moments in two zones, raises, as Python's @tt{is_in} does, although
  @racket[series] builds a column from the same list.

  @examples[#:eval ev
(define gappy (dataframe [x (list 1 polars-null 3)]))
(~> gappy (select (is-in "x" (list 1 polars-null))))
(~> gappy (select (is-in "x" (list polars-null))))
(~> gappy (select (is-in "x" '())))
(~> gappy (select (is-in "x" (list (expt 2 63) 3))))
(eval:error (~> gappy (select (is-in "x" (list -1 (expt 2 63))))))
(~> gappy (select (is-in "x" (list 1.0 2.5))))
(eval:error (~> gappy (select (is-in "x" (list 1 2.5)))))
(~> gappy (select (is-between "x" 2 5)))]}

@deftogether[(@defproc[(is-unique [x col-expr/c]) Expr-ptr?]
              @defproc[(is-duplicated [x col-expr/c]) Expr-ptr?]
              @defproc[(is-first-distinct [x col-expr/c]) Expr-ptr?]
              @defproc[(is-last-distinct [x col-expr/c]) Expr-ptr?])]{
  Whether each value occurs once, more than once, for the first time or for
  the last time.

  @examples[#:eval ev
(define visits (dataframe [who '("a" "b" "a" "c")]))
(select visits
        (alias (is-unique "who") "unique") (alias (is-duplicated "who") "duplicated")
        (alias (is-first-distinct "who") "first") (alias (is-last-distinct "who") "last"))
(eval:error (is-unique 3))]}

@defproc[(value-counts [x (or/c series? col-expr/c)]
                       [#:sort sort boolean? #f]
                       [#:parallel parallel boolean? #f]
                       [#:name name (or/c #f string?) #f]
                       [#:normalize normalize boolean? #f])
         (or/c dataframe? Expr-ptr?)]{
  Each distinct value with its number of rows (@tt{Expr.value_counts}): a Struct of the
  value, named as @racket[x], and the count, a @racket['uint32] (with
  @racket[#:normalize], the share of the rows, a @racket['float64]) named @racket[name],
  by default @racket["count"] or @racket["proportion"]. Null is a value, NaN equals NaN
  and @racket[0.0] equals @racket[-0.0]. Rows come in no fixed order; @racket[#:sort]
  puts the largest counts first. A row per value: it belongs in @racket[select] or
  @racket[agg]. On a series it gives the two columns as a frame (@tt{Series.value_counts}).

  @examples[#:eval ev
(define colors (dataframe [color '("red" "blue" "red" "green" "blue" "blue")]))
(select colors (value-counts "color" #:sort #t))
(~> colors (select (value-counts "color" #:sort #t #:normalize #t)) (unnest "color"))
(value-counts (ref colors "color") #:sort #t #:name "n")
(eval:error (select colors (value-counts "color" #:name "color")))]}

@defproc[(mode [x (or/c series? col-expr/c)]
               [#:maintain-order maintain-order boolean? #f])
         (or/c series? Expr-ptr?)]{
  The most frequent value, or values when several tie (@tt{Expr.mode}). Null
  is a value. Ties come in no fixed order; @racket[#:maintain-order] keeps
  the order they first appear in. The number of rows depends on the data, so
  it belongs in @racket[select] or @racket[agg], where each group gets a
  list.

  @examples[#:eval ev
(select colors (mode "color" #:maintain-order #t))
(mode (series '(1 2 2 3)))
(eval:error (mode '(1 2 2 3)))]}

@deftogether[(@defproc[(rle [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(rle-id [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)])]{
  Run-length encoding (@tt{Expr.rle}, @tt{Expr.rle_id}). @racket[rle] gives a row per run
  of equal consecutive values, a Struct of the run's length @racket["len"], a
  @racket['uint32], and its @racket["value"]; @racket[rle-id] keeps every row and numbers
  its run, from 0, as a @racket['uint32]. Values are equal as for @racket[value-counts].
  @racket[rle] changes the number of rows, so it belongs in @racket[select] or
  @racket[agg]; @racket[rle-id] fits @racket[with-columns], and under @racket[over]
  numbers the runs within each group. On a series each gives a series.

  @examples[#:eval ev
(define runs (dataframe [v (list 1 1 2 1 polars-null 1 3 3)]))
(select runs (rle "v"))
(~> runs (select (rle "v")) (unnest "v"))
(with-columns runs (alias (rle-id "v") "run"))
(rle-id (ref runs "v"))
(eval:error (with-columns runs (rle "v")))]}

@elemtag["series-receivers"]{}Each @tt{str-}, @tt{dt-}, @tt{list-}, @tt{arr-} and
@tt{struct-} function also takes a series, as Python's @tt{Series.str} and the rest do:
it gives a series of the same name, at once. A string argument after the first then names a
column of a frame that holds only that series.

@examples[#:eval ev #:label #f
(list-len (series '((1 2) ()) #:name "v"))
(str-to-uppercase (series '("a" "b")))
(eval:error (list-len (series '(1 2))))]

@deftogether[(@defproc[(dt-year   [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-month  [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-day    [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-hour   [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-minute [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-second [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-millisecond [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-microsecond [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-nanosecond [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-iso-year [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-quarter [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-week [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-weekday [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-ordinal-day [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-is-leap-year [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-date [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(dt-time [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)])]{
  Temporal component accessors on a date or datetime column (@tt{.dt.year()}
  and friends): the calendar and clock fields, the fraction of the second in
  milli-, micro- or nanoseconds, the ISO year and week, the quarter, the ISO
  weekday (Monday is @racket[1]), the day of the year, whether the year is a
  leap year, and the date or time part.

  @examples[#:eval ev
(define stamps
  (dataframe [t (list (datetime 2024 2 29 13 45 30 123456789) (datetime 2025 1 1))]))
(select stamps
        (alias (dt-year "t") "year") (alias (dt-month "t") "month") (alias (dt-day "t") "day")
        (alias (dt-hour "t") "hour") (alias (dt-minute "t") "minute")
        (alias (dt-second "t") "second"))
(select stamps
        (alias (dt-millisecond "t") "ms") (alias (dt-microsecond "t") "us")
        (alias (dt-nanosecond "t") "ns") (alias (dt-date "t") "date") (alias (dt-time "t") "time"))
(select stamps
        (alias (dt-iso-year "t") "iso-year") (alias (dt-quarter "t") "quarter")
        (alias (dt-week "t") "week") (alias (dt-weekday "t") "weekday")
        (alias (dt-ordinal-day "t") "ordinal-day") (alias (dt-is-leap-year "t") "leap"))
(eval:error (dt-year 2024))]}

@deftogether[(@defproc[(dt-timestamp [x (or/c series? col-expr/c)]
                                     [#:unit unit (or/c 'milliseconds 'microseconds 'nanoseconds)
                                      'microseconds])
                       (or/c series? Expr-ptr?)]
              @defproc[(dt-strftime [x (or/c series? col-expr/c)] [format utf-8-name/c])
                       (or/c series? Expr-ptr?)]
              @defproc[(dt-truncate [x (or/c series? col-expr/c)] [every (or/c Expr-ptr? string?)])
                       (or/c series? Expr-ptr?)])]{
  The instant as an integer count of @racket[unit]s since the Unix epoch,
  the value formatted by a chrono @tt{strftime} @racket[format], and the
  value truncated to a multiple of the duration @racket[every], such as
  @racket["1h"] or @racket["15m"].

  @examples[#:eval ev
(select stamps
        (alias (dt-timestamp "t" #:unit 'milliseconds) "epoch-ms")
        (alias (dt-strftime "t" "%Y/%m/%d %H:%M") "text")
        (alias (dt-truncate "t" "1h") "hour"))
(eval:error (dt-timestamp "t" #:unit 'seconds))]}

@defproc[(str-slice [x (or/c series? col-expr/c)]
                    [offset (or/c Expr-ptr? int64/c)]
                    [length (or/c #f polars-null? Expr-ptr? nonnegative-int64/c) #f])
         (or/c series? Expr-ptr?)]{
  Substring of @racket[length] characters from @racket[offset]
  (@tt{.str.slice}); a negative @racket[offset] counts from the end;
  @racket[#f] (or @racket[polars-null], or a null row of a @racket[length]
  expression) runs to the end.

  @examples[#:eval ev
(define words (dataframe ["s" (list "hello" "héllo" polars-null "ab")]
                         [n (list 1 polars-null 2 0)]))
(select words
        (alias (str-slice "s" 1 #f) "rest")
        (alias (str-slice "s" -2) "last2")
        (alias (str-slice "s" 0 (col "n")) "by_col"))
(eval:error (str-slice "s" 0 -1))]}

@deftogether[(@defproc[(str-to-lowercase [x (or/c series? col-expr/c)])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-to-uppercase [x (or/c series? col-expr/c)])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-len-bytes [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(str-len-chars [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(str-head [x (or/c series? col-expr/c)] [n any/c])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-tail [x (or/c series? col-expr/c)] [n any/c])
                       (or/c series? Expr-ptr?)])]{
  Case conversion, the length in UTF-8 bytes or in characters, and the
  first or last @racket[n] characters, @racket[n] lifted by @racket[lit].

  @examples[#:eval ev
(define people
  (dataframe [who (list "Ada Lovelace" "grace hopper" "Émilie" polars-null)]))
(select people
        (alias (str-to-lowercase "who") "lower") (alias (str-to-uppercase "who") "upper")
        (alias (str-len-bytes "who") "bytes") (alias (str-len-chars "who") "chars"))
(select people (alias (str-head "who" 3) "head") (alias (str-tail "who" 3) "tail"))
(eval:error (str-to-lowercase 'who))]}

@deftogether[(@defproc[(str-contains [x (or/c series? col-expr/c)] [pattern any/c])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-starts-with [x (or/c series? col-expr/c)] [prefix any/c])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-ends-with [x (or/c series? col-expr/c)] [suffix any/c])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-find [x (or/c series? col-expr/c)] [pattern any/c]
                                 [#:strict strict any/c #t])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-find-literal [x (or/c series? col-expr/c)] [substring any/c])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-count-matches [x (or/c series? col-expr/c)] [pattern any/c]
                                          [#:literal literal any/c #f])
                       (or/c series? Expr-ptr?)])]{
  Whether each value matches the regular expression @racket[pattern],
  starts with @racket[prefix] or ends with @racket[suffix]; the byte offset
  of the first match of @racket[pattern] or of @racket[substring], or null
  where there is none; and the number of matches, of @racket[pattern] read
  literally when @racket[literal] is true. Each argument is lifted by
  @racket[lit]. A @racket[pattern] that is not a valid regular expression
  raises when the plan runs, or, under @racket[#:strict #f], gives null.

  @examples[#:eval ev
(select people
        (alias (str-contains "who" "[Hh]op") "contains")
        (alias (str-starts-with "who" "Ada") "starts") (alias (str-ends-with "who" "ie") "ends")
        (alias (str-find "who" "e") "find") (alias (str-find-literal "who" "a") "find-literal")
        (alias (str-count-matches "who" "[aeiou]") "vowels"))
(select people (str-find "who" "(" #:strict #f))
(eval:error (select people (str-find "who" "(")))]}

@deftogether[(@defproc[(str-strip-chars [x (or/c series? col-expr/c)] [chars any/c #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-strip-prefix [x (or/c series? col-expr/c)] [prefix any/c])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-strip-suffix [x (or/c series? col-expr/c)] [suffix any/c])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-replace [x (or/c series? col-expr/c)] [pattern any/c] [value any/c]
                                    [#:literal literal any/c #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-replace-all [x (or/c series? col-expr/c)] [pattern any/c] [value any/c]
                                        [#:literal literal any/c #f])
                       (or/c series? Expr-ptr?)])]{
  Removal of whitespace, or of the characters of @racket[chars], from both
  ends, and of a @racket[prefix] or @racket[suffix]; replacement of the
  first or of every match of the regular expression @racket[pattern] by
  @racket[value], of @racket[pattern] read literally when @racket[literal] is true. Each
  argument is lifted by @racket[lit].

  @examples[#:eval ev
(define tags (dataframe ["s" (list "  ok  " "xxtagxx" "v1.2.0")]))
(select tags
        (alias (str-strip-chars "s") "strip") (alias (str-strip-chars "s" "x") "strip-x")
        (alias (str-strip-prefix "s" "v") "no-v") (alias (str-strip-suffix "s" ".0") "no-.0"))
(select people
        (alias (str-replace "who" "[aeiou]" "_") "replace")
        (alias (str-replace-all "who" "[aeiou]" "_") "replace-all"))
(select tags (str-replace-all "s" "." "-" #:literal #t))
(eval:error (str-strip-prefix 5 "v"))]}

@deftogether[(@defproc[(str-extract [x (or/c series? col-expr/c)] [pattern string?]
                                    [#:group-index group-index size/c 1])
                       (or/c series? Expr-ptr?)]
              @defproc[(str->date [x (or/c series? col-expr/c)]
                                  [#:format format (or/c utf-8-name/c #f) #f]
                                  [#:strict strict boolean? #t]
                                  [#:exact exact boolean? #t]
                                  [#:cache cache boolean? #t])
                       (or/c series? Expr-ptr?)]
              @defproc[(str->time [x (or/c series? col-expr/c)]
                                  [#:format format (or/c utf-8-name/c #f) #f]
                                  [#:strict strict boolean? #t]
                                  [#:exact exact boolean? #t]
                                  [#:cache cache boolean? #t])
                       (or/c series? Expr-ptr?)]
              @defproc[(str->datetime [x (or/c series? col-expr/c)]
                                      [#:format format (or/c utf-8-name/c #f) #f]
                                      [#:unit unit (or/c 'milliseconds 'microseconds 'nanoseconds) 'microseconds]
                                      [#:time-zone time-zone (or/c time-zone-name/c #f) #f]
                                      [#:ambiguous ambiguous
                                       (or/c 'raise 'earliest 'latest 'null) 'raise]
                                      [#:strict strict boolean? #t]
                                      [#:exact exact boolean? #t]
                                      [#:cache cache boolean? #t])
                       (or/c series? Expr-ptr?)])]{
  @racket[str-extract] returns capture group @racket[#:group-index] of the
  first regex match (@tt{.str.extract}). @racket[str->date],
  @racket[str->time] and @racket[str->datetime] parse strings with a chrono
  @tt{strptime} @racket[#:format], inferred when omitted (@tt{.str.to_date},
  @tt{.str.to_time}, @tt{.str.to_datetime}); @racket[#:strict #f] yields null instead of raising
  on unparseable values. A UTC offset parsed with @litchar{%z} converts each
  value to UTC, so the column is @racket['(datetime unit "UTC")], as in
  Python; without a @racket[#:format] or a @racket[#:time-zone], an offset
  in the data is an error, as it is on Python's expressions. A format may
  hold a NUL, which matches a NUL in the text.
  @racket[#:time-zone] parses into that zone: a value with an offset
  converts to it, and one without is read as a wall-clock time there, with
  @racket[#:ambiguous] as @racket[dt-replace-time-zone] takes it (a
  @racket['null] counts as a value that did not parse, so it needs
  @racket[#:strict #f]). A wall-clock time the zone skips raises when the
  plan runs; Python's @tt{to_datetime} has no @tt{non_existent} either, so
  parse without @racket[#:time-zone] and give the column to
  @racket[dt-replace-time-zone] with @racket[#:non-existent] @racket['null]
  to read it as null.

  @examples[#:eval ev
(define stamps
  (dataframe [at '("2021-03-27T00:00:00+0100" "2021-03-29T00:00:00+0200")]
             [clock '("2021-03-27 03:00" "2021-10-31 02:30")]))
(select stamps (str->datetime "at" #:format "%Y-%m-%dT%H:%M:%S%z"))
(select stamps
        (str->datetime "at" #:time-zone "Asia/Tokyo")
        (str->datetime "clock" #:time-zone "Europe/Brussels" #:ambiguous 'latest))
(select (dataframe [clock '("2021-03-28 01:30" "2021-03-28 02:30")])
        (~> (str->datetime "clock")
            (dt-replace-time-zone "Europe/Brussels" #:non-existent 'null)))
(~> (dataframe [d (list (string-append "2020" "\u0000" "01" "\u0000" "02"))])
    (select (str->date "d" #:format "%Y\u0000%m\u0000%d")))
(define stamped (dataframe [d '("29|10|2026")] [u '("12h30")]))
(select stamped (str->date "d" #:format #"%d|%m|%Y") (str->time "u" #:format "%Hh%M"))
(eval:error (select stamped (str->time "u")))
(eval:error (select (dataframe [d '("2021-03-27" "soon")]) (str->date "d")))
(eval:error (str->datetime "at" #:time-zone "Asia/Tokio"))]}

@defproc[(str-extract-groups [x (or/c series? col-expr/c)] [pattern string?])
         (or/c series? Expr-ptr?)]{
  The capture groups of the first match of the regular expression @racket[pattern]
  (@tt{.str.extract_groups}), as a Struct with a String field per group: a named group by
  its name, any other by its position from 1, as @racket["1"]. A row that does not match
  gives null fields, and a null row a null struct; without groups the Struct has no
  fields, on every row. Field @racket[i] is @racket[(str-extract x pattern #:group-index
  i)]. @racket[pattern] is in the Rust regex crate's syntax and is compiled at the call,
  where an invalid one raises.

  @examples[#:eval ev
(define votes
  (dataframe [url (list "http://vote.com/ballon_dor?candidate=messi&ref=python"
                        "http://vote.com/ballon_dor?candidate=weghorst&ref=polars"
                        "http://vote.com/ballon_dor?error=404&ref=rust"
                        polars-null)]))
(select votes (str-extract-groups "url" "candidate=(?<candidate>\\w+)&ref=(?<ref>\\w+)"))
(~> votes (select (str-extract-groups "url" "candidate=(\\w+)&ref=(\\w+)")) (unnest "url"))
(eval:error (str-extract-groups "url" "candidate=("))]}

@defproc[(str-split [x (or/c series? col-expr/c)]
                    [by (or/c string? Expr-ptr?)]
                    [#:inclusive inclusive boolean? #f]
                    [#:literal literal boolean? #t]
                    [#:strict strict boolean? #t])
         (or/c series? Expr-ptr?)]{
  Each string split at every occurrence of @racket[by] (@tt{.str.split}), as a List of
  strings; a null row, or a null separator, gives a null list. A string @racket[by] is the
  separator itself; a column of separators is @racket[(col "by")]. The empty separator gives
  the characters, and none for the empty string. With @racket[#:inclusive #t] each part keeps
  the separator that ends it, and a trailing empty part is dropped, so the empty string gives
  an empty list, or @racket[("")] under @racket[#:literal #f]. With @racket[#:literal #f],
  @racket[by] is a regular expression in the Rust regex crate's syntax, compiled when the plan
  runs: an invalid one raises, or, under @racket[#:strict #f], gives null rows;
  @racket[#:strict] needs @racket[#:literal #f].

  @examples[#:eval ev
(define lines (dataframe ["s" (list "a b c" "" polars-null " a ")] ["by" '(" " "," " " "a")]))
(select lines (str-split "s" " ") (alias (str-split "s" " " #:inclusive #t) "inclusive"))
(select lines (alias (str-split "s" "") "chars") (alias (str-split "s" (col "by")) "by-column"))
(select lines (str-split "s" "\\s+" #:literal #f)
        (alias (str-split "s" "\\s+" #:literal #f #:inclusive #t) "inclusive"))
(eval:error (str-split "s" 1))]}

@deftogether[(@defproc[(str-split-exact [x (or/c series? col-expr/c)]
                                        [by (or/c string? Expr-ptr?)]
                                        [n field-count/c]
                                        [#:inclusive inclusive boolean? #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(str-splitn [x (or/c series? col-expr/c)]
                                   [by (or/c string? Expr-ptr?)] [n field-count/c])
                       (or/c series? Expr-ptr?)])]{
  Each string split at @racket[by] into a Struct of String fields @racket["field_0"],
  @racket["field_1"], … (@tt{.str.split_exact}, @tt{.str.splitn}).
  @racket[str-split-exact] gives the first @racket[n]@racket[+]1 parts of
  @racket[(str-split x by #:inclusive inclusive)]; @racket[str-splitn] gives @racket[n] fields,
  the last holding the rest of the string. A missing part is a null field, and a null row gives
  a struct of null fields, never a null struct. @racket[(str-splitn x by 0)] has no fields.
  @racket[unnest] turns the fields into columns, and @racket[struct-rename-fields] names them.
  @racket[n] is at most 1024, since Polars allocates every field before it splits.

  @examples[#:eval ev
(define pairs (dataframe ["s" (list "a_1" "b" polars-null "c_2_x")]))
(select pairs (str-split-exact "s" "_" 1))
(~> pairs (select (str-split-exact "s" "_" 1)) (unnest "s"))
(~> pairs (select (str-splitn "s" "_" 2)) (unnest "s"))
(eval:error (str-split-exact "s" "_" -1))]}

@defproc[(str-json-decode [x (or/c series? col-expr/c)]
                          [dtype json-decode-dtype/c inferred]
                          [#:infer-schema-length infer-schema-length (or/c #f positive-size/c) 100])
         (or/c series? Expr-ptr?)]{
  Each string parsed as one JSON value of @racket[dtype] (@tt{.str.json_decode}), which
  @racket[series] and @racket[cast] spell. A null row, or the text @tt{null}, gives null; an
  object's fields are matched by name, a missing one is null and an extra one is dropped. A
  number that does not fit an integer @racket[dtype] gives null, and a float is truncated to
  an integer one, as in Python. A scalar where a List is asked is a one-element list, and a
  number or boolean where a String is asked is its text. Text that is not JSON raises when the
  plan runs. A row that holds more or less than one value, or a raw NUL byte, raises
  @tt{row i is not a single JSON value}, where Python 1.42.1 moves values between rows or
  drops the text after the NUL; @tt{i} counts the rows the expression is given, so after a
  @racket[filter] the rows kept, and in @racket[agg] over a plain column the frame's rows.
  Other malformed text raises the parser's message, whose offset counts into the rows joined
  as @tt{[r0,r1,...]}. An Array is decoded as a List and cast (Python panics, so there it is
  @tt{json_decode(pl.List(…)).cast(…)}): a row of another length raises when the plan runs, and
  a scalar is an array of width 1. A Decimal reads a JSON integer or string exactly, rounded
  to the scale as @racket[cast] rounds, and any other number through a double, and raises for a
  value that does not fit. @racket[dtype] has no binary leaf (Python panics), and a datetime's
  zone is @racket["UTC"] or a spelling Polars reads as it (@racket["utc"],
  @racket["+00:00"], @racket["00:00"]): Polars decodes no other zone, and Python raises when
  the plan runs.

  On a @elemref["series-receivers"]{series}, without @racket[dtype], the dtype is inferred
  from the first @racket[infer-schema-length] rows, or from all with @racket[#f] (Python's
  @tt{Series.str.json_decode()}). Later rows are read as that dtype: a float in a column
  inferred @racket['int64] is truncated, and a field not seen raises. An expression needs
  @racket[dtype]. An integer past 2@superscript{63}-1 infers Int128, which reads as dtype
  @racket['unknown]. An object that repeats a key infers a field for each, which
  @racket[struct-field] takes and @racket[series->list] refuses.

  @examples[#:eval ev
(define payloads
  (dataframe [j (list "{\"a\":1,\"b\":true}" polars-null "{\"a\":2,\"b\":false,\"c\":0}")]))
(select payloads (str-json-decode "j" '(struct [a i64] [b bool])))
(select (dataframe [j '("[1,2]" "[]" "null")]) (str-json-decode "j" '(list i64)))
(select (dataframe [j '("1" "[2,3]")]) (str-json-decode "j" '(list i64)))
(select (dataframe [j '("1" "true" "\"x\"")]) (str-json-decode "j" 'str))
(eval:error (select (dataframe [j '("{\"a\":")]) (str-json-decode "j" '(struct [a i64]))))
(eval:error (~> (dataframe [g '(1 2 2)] [j '("1,2" "3" "4,5")])
                (filter (= (col "g") 2))
                (select (str-json-decode "j" 'i64))))
(select (dataframe [j '("[1,2]" "null" "[3,null]")]) (str-json-decode "j" '(array i64 2)))
(select (dataframe [j '("{\"price\":\"19.99\",\"size\":[2,3]}")])
        (str-json-decode "j" '(struct [price (decimal 10 2)] [size (array i64 2)])))
(eval:error (select (dataframe [j '("[1,2]" "[1]")]) (str-json-decode "j" '(array i64 2))))
(eval:error (select (dataframe [j '("1234.5")]) (str-json-decode "j" '(decimal 5 2))))
(eval:error (str-json-decode "j" 'binary))
(eval:error (str-json-decode "j" '(datetime microseconds "Europe/London")))
(str-json-decode (series '("{\"a\":1}" "{\"a\":null}") #:name "j"))
(str-json-decode (series '("1" "2.5")))
(str-json-decode (series '("1" "2.5")) #:infer-schema-length 1)
(eval:error (str-json-decode (series '("{\"a\":1}" "{\"a\":2,\"b\":3}")) #:infer-schema-length 1))
(eval:error (str-json-decode "j"))]}

@deftogether[(@defproc[(dt-convert-time-zone [x (or/c series? col-expr/c)]
                                             [zone time-zone-name/c])
                       (or/c series? Expr-ptr?)]
              @defproc[(dt-replace-time-zone [x (or/c series? col-expr/c)]
                                             [zone (or/c time-zone-name/c #f)]
                                             [#:ambiguous ambiguous
                                              (or/c 'raise 'earliest 'latest 'null) 'raise]
                                             [#:non-existent non-existent (or/c 'raise 'null)
                                              'raise])
                       (or/c series? Expr-ptr?)])]{
  Move a datetime series, or the datetime column an expression or a column
  name gives, between zones (@tt{.dt.convert_time_zone},
  @tt{.dt.replace_time_zone}). @racket[dt-convert-time-zone] keeps each
  instant and changes the clock it reads in; a naive datetime is read as
  UTC. @racket[dt-replace-time-zone] keeps each wall-clock time and changes
  the instant: @racket[zone] @racket[#f] makes the column naive, and a zone
  sets one on a naive column or replaces a column's zone. Polars computes
  that wall clock without an overflow check, so on a nanosecond column a
  value within a day of either end of the range (1677-09-21, 2262-04-11)
  wraps around, as it does in Python; reading the zoned value itself, with
  @racket[ref] or a conversion, does not.

  A wall-clock time can name two instants, when the clocks go back, or
  none, when they go forward. @racket[#:ambiguous] picks the
  @racket['earliest] or @racket['latest] of two, or @racket['null];
  @racket[#:non-existent] @racket['null] gives null for a time that does not
  exist. Both default to @racket['raise], as Python's do. Zones are named as
  the tz database names them; a zone polars does not know raises, with the
  nearest name it does. On an expression, an ambiguous or non-existent time
  is reported when the plan runs. API gap: Python's @tt{ambiguous} may also
  be an expression, resolving each row its own way; here it is one symbol
  for the whole column (#171).

  @examples[#:eval ev
(define clocks
  (dataframe [clock (list (datetime 2021 3 27 3) (datetime 2021 10 31 2 30))]))
(select clocks
        (~> "clock" (dt-replace-time-zone "UTC") (alias "utc"))
        (~> "clock" (dt-replace-time-zone "UTC") (dt-convert-time-zone "Asia/Kathmandu")
            (alias "kathmandu"))
        (~> "clock" (dt-replace-time-zone "Europe/Brussels" #:ambiguous 'earliest)
            (alias "brussels")))
(dt-replace-time-zone (ref clocks "clock") "Europe/Brussels" #:ambiguous 'latest)
(eval:error (dt-replace-time-zone (ref clocks "clock") "Europe/Brussels"))
(define skipped (series (list (datetime 2021 3 28 1 30) (datetime 2021 3 28 2 30))
                        #:name "clock"))
(dt-replace-time-zone skipped "Europe/Brussels" #:non-existent 'null)
(eval:error (dt-replace-time-zone skipped "Europe/Brussels"))
(eval:error (dt-convert-time-zone "clock" "Asia/Kathmando"))]}

@defthing[time-zone-name/c flat-contract?]{
  A @racket[time-zone-name/c] is a non-empty string without a NUL.

@examples[#:eval ev #:label #f
(eval:error (dt-convert-time-zone (ref clocks "clock") "UTC\u0000x"))]}

@deftogether[(@defproc[(list-len [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(list-sum [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(list-mean [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(list-min [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(list-max [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(list-n-unique [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)])]{
  One value per list of a List column (@tt{.list.len} to
  @tt{.list.n_unique}). A null list gives null; an empty one gives 0 for
  @racket[list-len], @racket[list-sum] and @racket[list-n-unique], and null
  for the rest. Only @racket[list-len] and @racket[list-n-unique] count
  nulls. @racket[list-min], @racket[list-max] and @racket[list-sort] order
  categorical elements by name.

  @examples[#:eval ev
(define weather
  (dataframe [city '("Oslo" "Rome" "Bern")]
             [temps (list (list 3 7 polars-null) '(21 25) '())]))
(select weather "city"
        (alias (list-len "temps") "n")
        (alias (list-max "temps") "max")
        (alias (list-mean "temps") "mean"))
(select weather
        (alias (list-sum "temps") "sum")
        (alias (list-min "temps") "min")
        (alias (list-n-unique "temps") "distinct"))
(eval:error (select weather (list-len "city")))]}

@deftogether[(@defproc[(list-median [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(list-std [x (or/c series? col-expr/c)] [#:ddof ddof uint8/c 1])
                       (or/c series? Expr-ptr?)]
              @defproc[(list-var [x (or/c series? col-expr/c)] [#:ddof ddof uint8/c 1])
                       (or/c series? Expr-ptr?)])]{
  The median, standard deviation or variance of each list
  (@tt{.list.median}, @tt{.list.std}, @tt{.list.var}). Nulls are skipped, and
  a list with none left gives null, as does one of @racket[ddof] values or
  fewer for the last two.

  @examples[#:eval ev
(select weather
        (alias (list-median "temps") "median")
        (alias (list-std "temps") "std")
        (alias (list-var "temps" #:ddof 0) "var"))
(eval:error (list-std "temps" #:ddof -1))]}

@deftogether[(@defproc[(list-arg-min [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(list-arg-max [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)])]{
  The index of each list's least or greatest element (@tt{.list.arg_min},
  @tt{.list.arg_max}), the first of equal ones, for @racket[list-get]; null
  when it has none. Among nested lists a null counts as the least.

  @examples[#:eval ev
(select weather
        (alias (list-arg-min "temps") "min")
        (alias (list-arg-max "temps") "max"))
(eval:error (select weather (list-arg-min "city")))]}

@deftogether[(@defproc[(list-get [x (or/c series? col-expr/c)]
                                 [index (or/c int64/c col-expr/c)]
                                 [#:null-on-oob null-on-oob boolean? #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(list-first [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(list-last [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)])]{
  The element of each list at @racket[index] (@tt{.list.get},
  @tt{.list.first}, @tt{.list.last}), which counts from 0, or back from the
  end when negative; a string names a column of indices. An index past the
  end raises when the plan runs, or gives null with
  @racket[#:null-on-oob #t]. @racket[list-first] and @racket[list-last] give
  null for an empty list.

  @examples[#:eval ev
(select weather
        (alias (list-get "temps" 1 #:null-on-oob #t) "second")
        (alias (list-first "temps") "first")
        (alias (list-last "temps") "last"))
(eval:error (select weather (list-get "temps" 0)))]}

@deftogether[(@defproc[(list-head [x (or/c series? col-expr/c)]
                                  [n (or/c nonnegative-int64/c col-expr/c) 5])
                       (or/c series? Expr-ptr?)]
              @defproc[(list-tail [x (or/c null? pair? series? col-expr/c)]
                                  [n (or/c nonnegative-int64/c col-expr/c) 5])
                       any/c]
              @defproc[(list-slice [x (or/c series? col-expr/c)]
                                   [offset (or/c int64/c col-expr/c)]
                                   [length (or/c #f nonnegative-int64/c col-expr/c) #f])
                       (or/c series? Expr-ptr?)])]{
  The first @racket[n] elements of each list, its last @racket[n], or the
  @racket[length] elements from @racket[offset] (@tt{.list.head},
  @tt{.list.tail}, @tt{.list.slice}). On a plain list or pair
  @racket[list-tail] is @racketmodname[racket/base]'s, which drops @racket[n]
  elements, where this one keeps them, and needs @racket[n]. A negative
  @racket[offset] counts from the end, and a @racket[length] of @racket[#f]
  runs to it. A string names a column of counts or offsets; a null in one
  makes its row null.

  @examples[#:eval ev
(select weather
        (alias (list-head "temps" 2) "head")
        (alias (list-tail "temps" 1) "tail")
        (alias (list-slice "temps" 1) "rest"))
(list-tail '(1 2 3) 1)
(eval:error (list-head "temps" -1))]}

@deftogether[(@defproc[(list-contains [x (or/c series? col-expr/c)]
                                      [item (or/c Expr-ptr? lit-value/c)]
                                      [#:nulls-equal nulls-equal boolean? #t])
                       (or/c series? Expr-ptr?)]
              @defproc[(list-any [x (or/c series? col-expr/c)]
                                 [#:ignore-nulls ignore-nulls boolean? #t])
                       (or/c series? Expr-ptr?)]
              @defproc[(list-all [x (or/c series? col-expr/c)]
                                 [#:ignore-nulls ignore-nulls boolean? #t])
                       (or/c series? Expr-ptr?)])]{
  Whether each list holds @racket[item], any true element, or only true ones
  (@tt{.list.contains}, @tt{.list.any}, @tt{.list.all}). A string
  @racket[item] is a value, so @racket[(col "k")] names a column. A null
  @racket[item] is found in a list with a null, or gives null everywhere with
  @racket[#:nulls-equal #f]. @racket[list-any] and @racket[list-all] skip
  nulls; with @racket[#:ignore-nulls #f] a null element makes the answer null
  unless another element decides it.

  @examples[#:eval ev
(define warm (list-eval "temps" (> (element) 20)))
(select weather
        (alias (list-contains "temps" 21) "has 21")
        (alias (list-any warm) "any")
        (alias (list-all warm) "all"))
(eval:error (select weather (list-contains "temps" "21")))]}

@deftogether[(@defproc[(list-sort [x (or/c series? col-expr/c)]
                                  [#:descending descending boolean? #f]
                                  [#:nulls-last nulls-last boolean? #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(list-reverse [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(list-unique [x (or/c series? col-expr/c)]
                                    [#:maintain-order maintain-order boolean? #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(list-drop-nulls [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)])]{
  Each list sorted, reversed, without its repeated elements, or without its
  nulls (@tt{.list.sort}, @tt{.list.reverse}, @tt{.list.unique},
  @tt{.list.drop_nulls}). Nulls sort first, in either direction, unless
  @racket[#:nulls-last]. @racket[list-unique] gives any order without
  @racket[#:maintain-order #t].

  @examples[#:eval ev
(select weather
        (alias (list-sort "temps" #:descending #t #:nulls-last #t) "sorted")
        (alias (list-reverse "temps") "reversed")
        (alias (list-drop-nulls "temps") "clean"))
(define posts (dataframe ["tags" (list '("b" "a" "b") (list "c" polars-null) polars-null)]))
(select posts
        (alias (list-unique "tags" #:maintain-order #t) "distinct")
        (alias (list-n-unique "tags") "n"))
(eval:error (select weather (list-sort "city")))]}

@deftogether[(@defproc[(list-shift [x (or/c series? col-expr/c)] [n (or/c int64/c col-expr/c) 1])
                       (or/c series? Expr-ptr?)]
              @defproc[(list-diff [x (or/c series? col-expr/c)]
                                  [#:n n int64/c 1]
                                  [#:null-behavior null-behavior (or/c 'ignore 'drop) 'ignore])
                       (or/c series? Expr-ptr?)])]{
  @racket[list-shift] moves each list's elements @racket[n] places towards
  its end, or its start when negative, and fills with nulls
  (@tt{.list.shift}); a string names a column of shifts, and a null one makes
  its row null. @racket[list-diff] subtracts from each element the one
  @racket[n] before it (@tt{.list.diff}); the @racket[n] without one are
  null, or absent with @racket[#:null-behavior 'drop]. Differences of dates
  and datetimes are durations.

  @examples[#:eval ev
(select weather
        (alias (list-shift "temps") "shifted")
        (alias (list-shift "temps" -1) "back"))
(select weather
        (alias (list-diff "temps") "diff")
        (alias (list-diff "temps" #:null-behavior 'drop) "dropped"))
(eval:error (list-shift "temps" 1.5))]}

@defproc[(list-join [x (or/c series? col-expr/c)]
                    [separator (or/c string? Expr-ptr?)]
                    [#:ignore-nulls ignore-nulls boolean? #t])
         (or/c series? Expr-ptr?)]{
  One string per list of strings, with @racket[separator] between the
  elements (@tt{.list.join}); an expression gives each row its own, and a
  one-row list column is joined once with each. A null element is skipped,
  or makes the row null with @racket[#:ignore-nulls #f].

  @examples[#:eval ev
(select posts
        (alias (list-join "tags" "-") "joined")
        (alias (list-join "tags" "-" #:ignore-nulls #f) "strict"))
(select posts (~> (col "tags") list-sort (list-join ",")))
(eval:error (select weather (list-join "temps" "-")))]}

@deftogether[(@defproc[(list-eval [x (or/c series? col-expr/c)] [evaluation Expr-ptr?])
                       (or/c series? Expr-ptr?)]
              @defproc[(element) Expr-ptr?])]{
  Runs @racket[evaluation] over the elements of each list
  (@tt{.list.eval}), where @racket[(element)] stands for them
  (@tt{pl.element}). Any expression without a named column works, a filter, a
  rank or another @racket[list-eval] included, except arithmetic on List or
  Array elements (#416). A list always comes back, of one value when
  @racket[evaluation] is an aggregate. @racket[(element)] raises anywhere
  else.

  @examples[#:eval ev
(select weather (list-eval "temps" (+ (/ (* (element) 9) 5.0) 32)))
(select weather (list-eval "temps" (rank (element) #:descending #t)))
(select weather (list-eval "temps" (filter (element) (> (element) 5))))
(eval:error (select weather (element)))
(eval:error (select weather (list-eval "temps" (col "city"))))]}

@deftogether[(@defproc[(list-agg [x (or/c series? col-expr/c)] [evaluation Expr-ptr?])
                       (or/c series? Expr-ptr?)]
              @defproc[(list-filter [x (or/c series? col-expr/c)] [predicate Expr-ptr?])
                       (or/c series? Expr-ptr?)]
              @defproc[(list-item [x (or/c series? col-expr/c)]
                                  [#:allow-empty allow-empty boolean? #f])
                       (or/c series? Expr-ptr?)])]{
  @racket[list-agg] runs @racket[evaluation] over each list's elements,
  @racket[(element)], and gives its value (@tt{.list.agg}), where
  @racket[list-eval] gives a list of it. An @racket[evaluation] that is not
  one value gives a list. @racket[list-filter] keeps the elements for which
  @racket[predicate] is true (@tt{.list.filter}); it is
  @racket[(list-eval x (filter (element) predicate))]. @racket[list-item] is
  the only element of each list (@tt{.list.item}): a longer list raises when
  the plan runs, and so does an empty one unless @racket[#:allow-empty #t]
  makes it null.

  @examples[#:eval ev
(select weather
        (alias (list-agg "temps" (- (max (element)) (min (element)))) "range")
        (alias (list-filter "temps" (> (element) 5)) "warm"))
(select weather (~> "temps" (list-filter (> (element) 21)) (list-item #:allow-empty #t)))
(eval:error (select weather (list-item "temps")))
(eval:error (select weather (list-filter "temps" (element))))]}

@deftogether[(@defproc[(arr-len [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(arr-sum [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(arr-mean [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(arr-min [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(arr-max [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(arr-n-unique [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)])]{
  One value per array of an Array column (@tt{.arr.len} to
  @tt{.arr.n_unique}), as the @racket[list-len] family gives per list. A
  null array gives null. Only @racket[arr-len] and @racket[arr-n-unique]
  count nulls. @racket[arr-min] and @racket[arr-max] read any element; on a
  width-0 array they give null and @racket[arr-sum] gives 0.

  @examples[#:eval ev
(define readings
  (dataframe [station '("Oslo" "Rome" "Bern")]
             [temps (list (vector 3 7 polars-null) (vector 21 25 23) polars-null)
                    #:dtype '(array i64 3)]))
(select readings "station"
        (alias (arr-len "temps") "n")
        (alias (arr-max "temps") "max")
        (alias (arr-mean "temps") "mean"))
(select readings
        (alias (arr-sum "temps") "sum")
        (alias (arr-min "temps") "min")
        (alias (arr-n-unique "temps") "distinct"))
(eval:error (select readings (arr-len "station")))]}

@deftogether[(@defproc[(arr-get [x (or/c series? col-expr/c)]
                                [index (or/c int64/c col-expr/c)]
                                [#:null-on-oob null-on-oob boolean? #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(arr-first [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(arr-last [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)])]{
  The element of each array at @racket[index] (@tt{.arr.get},
  @tt{.arr.first}, @tt{.arr.last}), counting as @racket[list-get] does; a
  string names a column of indices. A literal index past the width raises,
  null rows included, unless @racket[#:null-on-oob #t]; a null in an index
  column gives null. An index column longer than a one-row frame gives one
  row per index, as Polars broadcasts any one-row column.

  @examples[#:eval ev
(select readings
        (alias (arr-get "temps" 1) "second")
        (alias (arr-first "temps") "first")
        (alias (arr-last "temps") "last"))
(eval:error (select readings (arr-get "temps" 3)))]}

@deftogether[(@defproc[(arr-head [x (or/c series? col-expr/c)]
                                 [n (or/c nonnegative-int64/c col-expr/c) 5]
                                 [#:as-array as-array boolean? #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(arr-tail [x (or/c series? col-expr/c)]
                                 [n (or/c nonnegative-int64/c col-expr/c) 5]
                                 [#:as-array as-array boolean? #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(arr-slice [x (or/c series? col-expr/c)]
                                  [offset (or/c int64/c col-expr/c)]
                                  [length (or/c #f nonnegative-int64/c col-expr/c) #f]
                                  [#:as-array as-array boolean? #f])
                       (or/c series? Expr-ptr?)])]{
  Parts of each array, as @racket[list-head], @racket[list-tail] and
  @racket[list-slice] take them (@tt{.arr.head}, @tt{.arr.tail},
  @tt{.arr.slice}), as a List column. With @racket[#:as-array #t] they give
  an Array of the width the counts fix, so the counts must be literals.

  @examples[#:eval ev
(select readings
        (alias (arr-head "temps" 2) "head")
        (alias (arr-tail "temps" 1) "tail")
        (alias (arr-slice "temps" 1) "rest"))
(select readings (arr-head "temps" 2 #:as-array #t))
(eval:error (arr-head "temps" "n" #:as-array #t))]}

@deftogether[(@defproc[(arr-contains [x (or/c series? col-expr/c)]
                                     [item (or/c Expr-ptr? lit-value/c)]
                                     [#:nulls-equal nulls-equal boolean? #t])
                       (or/c series? Expr-ptr?)]
              @defproc[(arr-any [x (or/c series? col-expr/c)]
                                [#:ignore-nulls ignore-nulls boolean? #t])
                       (or/c series? Expr-ptr?)]
              @defproc[(arr-all [x (or/c series? col-expr/c)]
                                [#:ignore-nulls ignore-nulls boolean? #t])
                       (or/c series? Expr-ptr?)])]{
  As @racket[list-contains], @racket[list-any] and @racket[list-all], on each
  array (@tt{.arr.contains}, @tt{.arr.any}, @tt{.arr.all}).

  @examples[#:eval ev
(define hot (arr-eval "temps" (> (element) 20)))
(select readings
        (alias (arr-contains "temps" 21) "has 21")
        (alias (arr-any hot) "any")
        (alias (arr-all hot) "all"))
(eval:error (select readings (arr-contains "temps" "21")))]}

@deftogether[(@defproc[(arr-sort [x (or/c series? col-expr/c)]
                                 [#:descending descending boolean? #f]
                                 [#:nulls-last nulls-last boolean? #f])
                       (or/c series? Expr-ptr?)]
              @defproc[(arr-reverse [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(arr-unique [x (or/c series? col-expr/c)]
                                   [#:maintain-order maintain-order boolean? #f])
                       (or/c series? Expr-ptr?)])]{
  Each array sorted, reversed, or without its repeated elements
  (@tt{.arr.sort}, @tt{.arr.reverse}, @tt{.arr.unique}), as the
  @racket[list-sort] family. The first two keep the width;
  @racket[arr-unique] gives a List.

  @examples[#:eval ev
(select readings
        (alias (arr-sort "temps" #:descending #t #:nulls-last #t) "sorted")
        (alias (arr-reverse "temps") "reversed")
        (alias (arr-unique "temps" #:maintain-order #t) "distinct"))
(eval:error (select readings (arr-sort "station")))]}

@defproc[(arr-join [x (or/c series? col-expr/c)]
                   [separator (or/c string? Expr-ptr?)]
                   [#:ignore-nulls ignore-nulls boolean? #t])
         (or/c series? Expr-ptr?)]{
  One string per array of strings (@tt{.arr.join}), as @racket[list-join].

  @examples[#:eval ev
(define codes
  (dataframe [c (list (vector "a" "b") (vector "c" polars-null) polars-null)
                #:dtype '(array str 2)]))
(select codes (arr-join "c" "-") (alias (arr-join "c" "-" #:ignore-nulls #f) "strict"))
(eval:error (select readings (arr-join "temps" "-")))]}

@defproc[(arr-eval [x (or/c series? col-expr/c)]
                   [evaluation Expr-ptr?]
                   [#:as-list as-list boolean? #f])
         (or/c series? Expr-ptr?)]{
  Runs @racket[evaluation] over the elements of each array
  (@tt{.arr.eval}), where @racket[(element)] stands for them. The result is
  an Array of the same width, so @racket[evaluation] must keep the length;
  with @racket[#:as-list #t] it is a List and any expression works.

  @examples[#:eval ev
(select readings (arr-eval "temps" (+ (/ (* (element) 9) 5.0) 32)))
(select readings (arr-eval "temps" (filter (element) (> (element) 5)) #:as-list #t))
(eval:error (select readings (arr-eval "temps" (sum (element)))))]}

@deftogether[(@defproc[(arr->list [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]
              @defproc[(list->array [x (or/c series? col-expr/c)] [width size/c])
                       (or/c series? Expr-ptr?)])]{
  An Array column as a List one, and a List column as an Array of
  @racket[width] (@tt{.arr.to_list}, @tt{.list.to_array}), which raises
  unless every list has that length. @racket[cast] to a full nested dtype does
  the same. @tt{math/array} also provides
  a @racket[list->array]; see @secref["fluent-shadowing"].

  @examples[#:eval ev
(select readings (list->array (arr->list "temps") 3))
(eval:error (select readings (list->array "temps" 3)))]}

@defproc[(list->struct [x (or/c series? col-expr/c)]
                       [#:fields fields
                        (or/c #f (listof string?) (-> exact-nonnegative-integer? string?)) #f]
                       [#:upper-bound upper-bound (or/c #f field-count/c) #f])
         (or/c series? Expr-ptr?)]{
  A List column as a Struct (@tt{.list.to_struct}): field @racket[i] holds element
  @racket[i] of each list, null where the list is shorter or null, and later elements are
  dropped. The dtype must be known before the data, so the fields are either
  @racket[fields], distinct names, or @racket[upper-bound] of them, named
  @racket[(fields i)] for each index from 0, called once each, in order, at the call, or
  @racket["field_0"], @racket["field_1"], … without @racket[fields]. @racket[upper-bound] is
  at most 1024, since Polars allocates every field first. A null list gives a
  struct of nulls, not a null struct, as in Python. Python's @tt{n_field_strategy} is
  deprecated and has no keyword.

  @examples[#:eval ev
(select weather (list->struct "temps" #:fields '("first" "second")))
(select weather (list->struct "temps" #:upper-bound 3))
(select weather (list->struct "temps" #:fields (lambda (i) (format "t~a" i)) #:upper-bound 2))
(eval:error (list->struct "temps"))]}

@deftogether[(@defproc[(struct-field [x (or/c series? col-expr/c)]
                                     [spec (or/c string? regexp? (listof (or/c string? regexp?)) int64/c)]
                                     ...+)
                       (or/c series? Expr-ptr?)]
              @defproc[(struct-unnest [x (or/c struct-series/c col-expr/c)])
                       (or/c dataframe? Expr-ptr?)])]{
  The fields of a Struct column as columns (@tt{.struct.field},
  @tt{.struct.unnest}). A @racket[spec] is a field name, @racket["*"], a
  @tt{^...$} pattern or a regexp, as @racket[col] takes them, and a list of them
  is spliced; an integer alone picks a field by position, negative from the end
  (@tt{s.struct[i]}). Several fields come in the struct's order, not the
  arguments'. A field named as a column beside it clashes in @racket[select]. A
  @elemref["series-receivers"]{series} takes one name or index, and the result
  has the field's name; @racket["*"] or a pattern gives its first field. On a struct series, a
  series whose dtype is a Struct (@racket[struct-series/c]),
  @racket[struct-unnest] gives a frame. @racket["*"] is the wildcard even beside
  a field named @racket["*"].

  @examples[#:eval ev
(define people
  (dataframe [person (list (hash "name" "Ann" "age" 31) (hash "name" "Bob" "age" polars-null)
                           polars-null)]))
(select people (struct-field "person" "name"))
(select people (struct-unnest "person"))
(select people (struct-field "person" #rx"^n"))
(struct-unnest (ref people "person"))
(struct-field (ref people "person") "name")
(struct-field (ref people "person") -1)
(eval:error (select people (struct-field "person" "height")))]}

@defproc[(struct-fields [s struct-series/c]) (listof string?)]{
  The field names of a struct series (@tt{Series.struct.fields}). An
  expression's are known only once a frame is given: take the
  @racket[dtype] of the selected column.

  @examples[#:eval ev
(struct-fields (ref people "person"))
(eval:error (struct-fields (series '(1))))]}

@defproc[(struct-rename-fields [x (or/c series? col-expr/c)] [names (listof string?)])
         (or/c series? Expr-ptr?)]{
  The struct with its fields renamed in order (@tt{.struct.rename_fields}).
  @racket[names] are distinct, one per field: a different count raises when
  the plan runs.

  @examples[#:eval ev
(select people (struct-rename-fields "person" '("years" "who")))
(eval:error (struct-rename-fields "person" '("x" "x")))]}

@defproc[(struct-json-encode [x (or/c series? col-expr/c)]) (or/c series? Expr-ptr?)]{
  Each row as a JSON string (@tt{.struct.json_encode}): an object per
  struct, @racket["null"] for a null row, and @tt{null} for NaN. A binary
  field raises, as JSON has no encoding for it.

  @examples[#:eval ev
(select people (struct-json-encode "person"))
(eval:error (struct-json-encode 'person))]}

@deftogether[(@defproc[(struct-with-fields [x (or/c series? col-expr/c)]
                                           [spec (or/c string? Expr-ptr?
                                                       (listof (or/c string? Expr-ptr?)))]
                                           ...)
                       (or/c series? Expr-ptr?)]
              @defproc[(field [name (or/c string? (listof string?))] ...+) Expr-ptr?])]{
  The struct with fields added or replaced (@tt{.struct.with_fields}). An
  expression @racket[spec] gives the field of its output name, so Python's
  @tt{z=expr} is @racket[(alias expr "z")]; a string is a frame column, lifted
  with @racket[col]; a list is spliced. A replaced field keeps its place, new
  fields follow, and a null struct stays null.

  @racket[field] is a field of the struct being edited, as it was before the
  edit (@tt{pl.field}). Its names, spliced, are at least one; each is literal,
  so @racket["*"] names a field called @tt{*}. In a nested
  @racket[struct-with-fields] it reads the innermost struct; elsewhere it
  raises.

  @examples[#:eval ev
(select people (struct-with-fields "person"
                                   (alias (+ (field "age") 1) "next")
                                   (alias (field "name") "label")))
(select people (struct-with-fields "person" (alias (field "age") "was") (* (field "age") 2)))
(select people (struct-with-fields "person" (cast (field "age" "name") 'str)))
(select (with-columns people (alias (lit 1) "id")) (struct-with-fields "person" "id"))
(eval:error (select people (struct-with-fields "person" (field "height"))))
(eval:error (select people (field "age")))]}

@deftogether[(@defproc[(name-prefix-fields [x col-expr/c] [prefix string?]) Expr-ptr?]
              @defproc[(name-suffix-fields [x col-expr/c] [suffix string?]) Expr-ptr?]
              @defproc[(name-map-fields [x col-expr/c] [rename (-> string? string?)])
                       Expr-ptr?])]{
  The struct with @racket[prefix] before, or @racket[suffix] after, each of its
  own field names (@tt{.name.prefix_fields}, @tt{.name.suffix_fields}), or with
  @racket[rename] applied to each, as in @racket[name-map]
  (@tt{.name.map_fields}). The
  column keeps its name, and nested structs their fields'. Before
  @racket[struct-unnest], it keeps the fields from clashing with the columns
  beside them.

  @examples[#:eval ev
(select people (name-prefix-fields "person" "p_"))
(select people (struct-unnest (name-suffix-fields "person" "_1")))
(select people (name-map-fields "person" string-upcase))
(eval:error (name-prefix-fields "person" 'p_))]}

@subsection[#:tag "fluent-shadowing"]{Shadowed bindings}

@racket[(require polars)] re-exports a handful of generic operations whose names
also live in @racketmodname[racket/base] (@racket[min], @racket[max],
@racket[sort], @racket[filter], @racket[list-tail], @racket[>], @racket[<],
@racket[>=], @racket[<=], @racket[=]) and in @racketmodname[racket/list]
(@racket[first], @racket[last], @racket[count], @racket[group-by]);
@racketmodname[xml] and @tt{scribble/core} also provide @racket[element], and
@tt{math/array} provides @racket[list->array]. Under
@hash-lang[] @racketmodname[racket/base] this is seamless — these names are
either not bound (so polars simply provides them) or bound only by the module
@emph{language} (which an explicit @racket[require] silently shadows), and the
polars versions intentionally fall back to the numeric/list behaviour for
non-frame arguments.

@racketmodname[racket/class]'s @racket[field] is a class clause, which polars'
cannot fall back to. Under @hash-lang[] @racketmodname[racket],
@racket[(require polars)] shadows it silently, and a class body there needs
@racket[(except-in polars field)].

A conflict arises only when another module providing the same name is
@emph{also} required explicitly — most commonly @racketmodname[racket/list].
Resolve it with the usual @racket[require] sub-forms:

@racketblock[
(code:comment "keep polars' first/last/count/group-by, drop racket/list's:")
(require (except-in racket/list first last count group-by) polars)

(code:comment "keep racket/list's, reach polars' under a prefix:")
(require racket/list (prefix-in pl: polars))
(code:comment "then (pl:first (col \"v\")) for the Expr, (first '(1 2 3)) for the list")

(code:comment "keep polars', reach racket/list's under a prefix:")
(require polars (prefix-in list: racket/list))

(code:comment "keep polars' element, drop xml's:")
(require (except-in xml element) polars)

(code:comment "keep polars' list->array, drop math/array's:")
(require (except-in math/array list->array) polars)

(code:comment "keep polars' field, drop racket/class's:")
(require (except-in racket/class field) polars)
]

@section[#:tag "ref-series"]{Series}

A @tech{series} wraps a typed column and prints in the REPL the way Polars
prints it; @racket[series?] is its predicate. (The underlying foreign pointer is
an implementation detail and not part of the public series API.)

@defproc[(series? [v any/c]) boolean?]{
  Returns @racket[#t] if @racket[v] is a series.}

@defproc[(series [elements (or/c list? vector?)]
                 [#:name name utf-8-name/c ""]
                 [#:dtype dtype (or/c #f symbol? pair?) #f])
         series?]{
  Builds a series from a list or vector. When @racket[#:dtype] is omitted the
  dtype is inferred from the elements: an empty list or vector, or one
  holding @racket[polars-null] alone, is a @racket['null] series, as
  Python's @tt{pl.Series([])} and @tt{pl.Series([None])} are, and a null
  among other values takes their dtype. Otherwise it is
  taken from @racket[dtype], and @racket['null] takes only
  @racket[polars-null] elements. Both short spellings (@racket['i32], @racket['f64],
  @racket['str], @racket['bool]) and canonical symbols (@racket['int32],
  @racket['float64], @racket['string], @racket['boolean]) are accepted. Use
  @racket[polars-null] for missing values. A list, vector or series element
  makes a List column and a hash a Struct column (@secref["ref-nested"]).
  Exact integers infer
  @racket['int64], or @racket['uint64] when one is @racket[(expt 2 63)] or
  more and none is negative, as in Python; an integer neither holds, or one
  outside @racket[#:dtype]'s range, is a contract violation, as is a value
  other than a real under a float dtype or a boolean under @racket['boolean]. Exact integers
  are coerced to flonums when the target dtype is floating point. Symbols infer
  @racket['categorical]; a @racket['categorical] or Enum (@racket[define-enum])
  series is built from strings or symbols alike, and an Enum raises on a
  value outside its categories (@secref["ref-categorical"]). gregor dates,
  times, datetimes, moments and periods infer the temporal dtypes; a
  datetime or duration column is microseconds, or nanoseconds when a value
  carries a sub-microsecond part and a nanosecond column holds every value,
  and moments make a zoned datetime column (@secref["ref-temporal-values"]).
  A name may hold any character, a NUL included, as in Python, and may be a
  byte string or path whose bytes are UTF-8, as every @racket[utf-8-name/c] may.

  @examples[#:eval ev
(series '(1 2 3) #:name "ints")
(column-names (dataframe [a '(1)] ["a\u0000b" '(2)]))
(eval:error (series '(1) #:name 'ints))
(series '())
(series (list polars-null polars-null))
(series '() #:name "empty" #:dtype 'f64)
(eval:error (series '(1 2) #:dtype 'null))
(series '(1.5 2.5) #:name "floats" #:dtype 'f32)
(dtype (series (list (expt 2 63))))
(eval:error (series (list (expt 2 64))))
(series (list 1 polars-null 3) #:name "with-null")
(series '(IAH ATL IAH) #:name "dest")
(series (list (date 1997 1 10) (date 1985 2 15)) #:name "birthdate")
(define-enum severity debug info error)
(series '("debug" "error") #:dtype severity)
(eval:error (series '(debug fatal) #:dtype severity))
(series '((1 2) (3) ()))
(series (list (hash "x" 1.5) (hash "y" "p") polars-null))
(series '((1 2) (3)) #:dtype '(list i8))
(eval:error (series '((1) 2)))]}

@defproc[(series->string [s series?]) string?]{
  Renders @racket[s] in Polars' series format (a @tt{shape} line, a
  @tt{Series: 'name' [dtype]} line, then the bracketed values, truncated to the
  first and last five when longer than ten). This is also what a series prints
  as in the REPL. A @racket['binary] value shows bytes @tt{!} to @tt{~} as
  themselves and any other as @tt{\xNN}, cut after 60 bytes, as in Python.
  A value that cannot be shown prints as @tt{#<cannot print: reason>}, and a
  series that cannot be shown at all as @tt{#<series: cannot print:
  reason>}, where @racket[series->string] raises. A nested cell prints as
  Python's series repr prints it, its leaves included, with
  @envvar{POLARS_FMT_TABLE_CELL_LIST_LEN} as the element limit, as for frames.

  @examples[#:eval ev #:hidden
(define nested (read-ndjson "nested.ndjson"))
(define nulls
  (~> (read-ndjson "nested-nulls.ndjson")
      (with-columns (cast "pair" '(array f64 2)))))]

  @examples[#:eval ev #:label #f
(~> (series '("a" "z q" "") #:name "blob") (cast 'binary))
(series->string (ref nested "point"))
(series->string (ref nested "deep"))]}

@deftogether[(@defthing[polars-null any/c]
              @defproc[(polars-null? [v any/c]) boolean?])]{
  @racket[polars-null] is the sentinel marking a missing value: pass it among the
  elements given to @racket[series] to produce nulls, and it is what @racket[ref]
  returns for a null entry, and what the conversions in
  @secref["ref-series-convert"] return by default. @racket[polars-null?] tests
  for it.}

@deftogether[(@defproc[(dtype [s has-dtype?]) (or/c symbol? pair?)]
              @defproc*[([(len) Expr-ptr?]
                         [(len [x (or/c sized? string? Expr-ptr?)])
                          (or/c exact-nonnegative-integer? Expr-ptr?)])]
              @defproc[(null-count [s has-null-count?]) exact-nonnegative-integer?])]{
  Generic series accessors. @racket[dtype] returns the canonical dtype symbol
  (e.g. @racket['int32], @racket['float64], @racket['categorical]) or list
  (@racket['(datetime milliseconds #f)],
  @racket['(datetime microseconds "Europe/Brussels")],
  @racket['(enum low mid high)], @racket['(decimal 10 2)]). A @tech{nested
  dtype} is returned as its canonical datum: @racket['(list int64)],
  @racket['(array (list float32) 3)], @racket['(struct ("a" int64) ("b"
  string))]; the leaves are the datums @racket[dtype] returns for a flat
  column.
  @racket[len] returns the number of elements (and, on a dataframe, the number of
  rows). @racket[(len)] is an expression that counts the rows of the frame,
  or of each group inside @racket[agg] (@tt{pl.len()}). On a column name or
  expression, @racket[len] counts the column's values, nulls included
  (@tt{Expr.len}). @racket[null-count] returns
  the number of null entries.

  @examples[#:eval ev #:label #f
(dtype (cast (series (list polars-null)) '(list i64)))
(define visits
  (dataframe [city '("Oslo" "Oslo" "Rome")] [rating (list 4 polars-null 5)]))
(len visits)
(~> visits
    (group-by "city")
    (agg (len) (alias (len "rating") "ratings") (alias (count "rating") "rated"))
    (sort "city"))
(eval:error (len 5))]}

@defproc[(series-name [s series?]) string?]{
  Returns the name of @racket[s], as Polars' @tt{Series.name}; a column taken
  from a dataframe is named after the column.

  @examples[#:eval ev #:label #f
(series-name (series '(1 2) #:name "ints"))]}

@deftogether[(@defproc[(rename [s series?] [new-name utf-8-name/c]) series?]
              @defproc[#:link-target? #f
                       (rename [d dataframe?] [old utf-8-name/c] [new utf-8-name/c])
                       dataframe?]
              @defproc[(rename! [s series?] [new-name utf-8-name/c]) void?]
              @defproc[(clone [s series?]) series?]
              @defproc[(series-clone [s series?]) series?])]{
  @racket[rename!] renames a series in place (matching Polars), returning
  @racket[void] as is conventional for @litchar{!} mutators; @racket[rename]
  returns a renamed copy and leaves the original untouched. On a dataframe,
  @racket[rename] returns a copy whose column @racket[old] is named
  @racket[new] (@tt{df.rename}); @racket[old] must be a column, and
  @racket[new] must not name another. @racket[clone] (and its series-specific
  alias @racket[series-clone]) returns an independent copy.

  @examples[#:eval ev
(series-name (rename (series '(1) #:name "a") "b"))
(define named (dataframe [a '(1)] [b '(2)]))
(rename named "a" "z")
(eval:error (rename named "a" "b"))]}

@subsection[#:tag "ref-series-convert"]{Converting to Racket values}

These copy a column out of Polars in one foreign call rather than one per
element: Racket allocates a buffer of the column's native type, Rust copies
the values into it, and Racket builds its values from the buffer and frees it.
Nothing crosses the boundary to be freed later. At its peak a conversion holds
that buffer (one native value per row, plus a byte per row when the column has
nulls) beside the result it builds; @racket[in-series] instead converts
@racket[4096] rows at a time. The bulk readers give each element as:

@tabular[#:style 'boxed #:sep @hspace[2]
 (list (list @bold{dtype} @bold{element})
       (list "integer dtypes" @racket[exact-integer?])
       (list @elem{@racket['float32], @racket['float64]} @racket[flonum?])
       (list @racket['boolean] @racket[boolean?])
       (list @racket['string] @racket[string?])
       (list @elem{@racket['categorical], @racket['(enum cat ...)]} @racket[symbol?])
       (list @racket['(decimal precision scale)] @elem{an exact rational, as @racket[exact?]})
       (list @racket['date] @elem{a gregor @tt{date}})
       (list @racket['(datetime unit tz)] @elem{a gregor @tt{datetime}, to the column's unit})
       (list @racket['(duration unit)] @elem{a gregor @tt{period} in that unit})
       (list @racket['time] @elem{a gregor @tt{time}})
       (list @racket['null] "the null value")
       (list @racket['(list dtype)] @elem{a list of @racket[dtype]'s elements})
       (list @racket['(array dtype width)]
             @elem{a fresh mutable vector of @racket[width] @racket[dtype] elements
                   (the one empty vector when @racket[width] is 0)})
       (list @racket['(struct (name dtype) ...)]
             @elem{an immutable hash from each field's name, a string, to its value}))]

Single-cell access (@racket[ref], @racket[in-series]) gives a series per
List or Array cell, as Python's @tt{s[i]} gives a @tt{Series}; the bulk
readers give plain values at every depth.
A null entry becomes the @racket[#:null] value, at any depth: a null list,
element, struct or field alike (@secref["ref-nested"]). A @tech{nested dtype}
converts recursively, each leaf as its flat dtype does; a struct's fields come
back in a hash, which keeps no order, so @racket[dtype] gives the field order.
A series of any other dtype, or a nested one with such a leaf, raises
@racket[exn:fail:contract] naming the dtype, even when every entry is null.
The @secref["interop"] chapter of the guide walks through all of them.

@examples[#:eval ev #:hidden (require ffi/vector)]

@examples[#:eval ev #:label #f
(series->list (series (list 1.5 polars-null)))
(series->list (series (list "a" polars-null "")))
(series->list (series (list #t #f polars-null)))
(series->list (series (list (datetime 2024 1 2 3 4 5 678000000) polars-null)))
(series->list (cast (series '(19724) #:dtype 'i32) 'date))
(series->list (cast (series '(11045000000000) #:dtype 'i64) 'time))
(series->list (cast (series '(1500) #:dtype 'i64) '(duration milliseconds)))
(series->list (cast (series (list "UA" polars-null "UA")) 'categorical))
(series->list (ref (read-parquet "produce.parquet") "price"))
(eval:error (series->list (cast (series '("a") #:name "b") 'binary)))
(series->list (ref nested "tags"))
(series->list (ref nested "point"))
(series->list (ref nulls "pair"))
(series->list (ref nested "deep"))
(eval:error (series->list (cast (ref nested "tags") '(list binary))))]

@deftogether[(@defproc[(series->list [s series?] [#:null null-value any/c polars-null]) list?]
              @defproc[(series->vector [s series?] [#:null null-value any/c polars-null])
                       vector?])]{
  Returns the elements of @racket[s] in order, as a fresh list or a fresh
  mutable vector, with @racket[null-value] in place of each null entry. Mirrors
  Polars' @tt{Series.to_list()}, with @racket[polars-null] for @tt{None}. A
  nested column's cells are lists, vectors and hashes, as in
  @secref["ref-series-convert"]; @racket[null-value] replaces a null at every
  depth.

  @examples[#:eval ev #:label #f
(define s (series (list 3 polars-null 1) #:name "x"))
(series->list s)
(series->list s #:null 'missing)
(series->vector s)
(series->vector s #:null 0)
(series->list (ref nulls "xs"))
(series->list (ref nulls "xs") #:null 0)
(series->vector (ref nulls "rec"))]}

@defproc[(series->f64vector [s series?] [#:null null-value (or/c real? 'error) +nan.0])
         f64vector?]{
  Copies a numeric series into a fresh @racket[f64vector], the
  @racketmodname[ffi/vector] type that foreign code takes. Integers become the
  nearest flonum, as @racket[exact->inexact] gives, and booleans become
  @racket[1.0] and @racket[0.0]. A null entry becomes @racket[null-value] as a
  flonum, as @tt{Series.to_numpy()} gives @tt{nan}; with @racket['error] a null
  raises @racket[exn:fail:contract] naming its row. Any other dtype raises
  @racket[exn:fail:contract] naming the dtype.

  The result is ordinary garbage-collected memory, which Racket CS may move:
  pass it to a foreign call that is not @racket[#:blocking?], and do not let
  foreign code keep the pointer past the call.

  @examples[#:eval ev #:label #f
(define xs (series (list 1 polars-null 3) #:name "x"))
(f64vector->list (series->f64vector xs))
(f64vector->list (series->f64vector xs #:null 0))
(f64vector->list (series->f64vector (series (list #t #f))))
(f64vector->list (series->f64vector (series '(1 2)) #:null 'error))
(eval:error (series->f64vector xs #:null 'error))
(eval:error (series->f64vector (series '("a") #:name "s")))]}

@defproc[(in-series [s series?] [#:null null-value any/c polars-null]) sequence?]{
  Returns a sequence of the elements of @racket[s], converted as by
  @racket[series->list] but 4096 rows at a time, so it never holds more than
  one block's buffer and a loop that stops early converts little more than it
  reads. A List or Array cell is a series, as @racket[ref] returns it, and a
  null cell is @racket[null-value]. A series is itself a sequence:
  @racket[(for ([x s]) ....)] iterates as @racket[(in-series s)] does.

  @examples[#:eval ev #:label #f
(for/list ([x (in-series xs)]) x)
(for/sum ([x (in-series xs #:null 0)]) x)
(for/list ([x (series '("a" "b"))]) (string-upcase x))
(for/first ([x (in-series (series (build-list 100000 values)))]
            #:when (> x 41))
  x)
(for/list ([tags (ref nested "tags")])
  (if (polars-null? tags) 0 (len tags)))]}

@subsection[#:tag "ref-temporal-values"]{Dates, times, datetimes and durations}

The temporal dtypes cross the boundary as gregor values, both ways: a
@racket['date] column holds gregor @tt{date}s, a @racket['time] column gregor
@tt{time}s, a @racket['(datetime unit #f)] column gregor @tt{datetime}s, a
zoned @racket['(datetime unit "Zone/Name")] column gregor @tt{moment}s in its
zone and a @racket['(duration unit)] column gregor @tt{period}s.
@racket[series] infers the dtype from the values, as Python's
@tt{pl.Series} does from @tt{date}, @tt{time}, @tt{datetime} and
@tt{timedelta}, and @racket[lit] makes the literal of the same dtype:

@tabular[#:style 'boxed #:sep @hspace[2]
 (list (list @bold{gregor value} @bold{inferred dtype})
       (list @tt{date} @racket['date])
       (list @tt{time} @racket['time])
       (list @tt{datetime} @elem{@racket['(datetime microseconds #f)], or
                                 @racket['(datetime nanoseconds #f)]})
       (list @tt{moment} @elem{@racket['(datetime microseconds "Zone/Name")],
                               or nanoseconds})
       (list @elem{@tt{period} without years or months}
             @elem{@racket['(duration microseconds)], or
                   @racket['(duration nanoseconds)]}))]

Python's @tt{datetime} and @tt{timedelta} stop at the microsecond, so
Python's unit is always microseconds; gregor's go to the nanosecond. A column
(or a literal) is nanoseconds, so nothing is lost, when a value has a nonzero
sub-microsecond part and a nanosecond column holds every value: datetimes
from 1677-09-21 00:12:43.145224192 to 2262-04-11 23:47:16.854775807,
durations shorter than 2@superscript{63} nanoseconds (about 292 years) either
way. Otherwise it is microseconds, which hold every datetime Polars can
print, and the sub-microsecond part is dropped as @racket[#:dtype] drops it
(below). gregor's @tt{now} reads a flonum clock and nearly always has a
sub-microsecond part: a column of @tt{now}s alone is then nanoseconds, and
one that also holds a datetime from 1600 is microseconds.

A period's weeks, days, hours and smaller fields add up to one fixed length
(a day is 24 hours, as in Polars); years and months have no fixed length and
are refused. With @racket[#:dtype], a value is converted to the dtype's unit
and a finer part dropped as Polars' own casts drop it: a datetime is floored,
a duration truncated toward zero. A value the dtype cannot hold raises, and
so does a date or datetime outside the years -262143 to 262142, which Polars
cannot print, and a zoned datetime whose local clock in the column's zone is
outside them, which Polars cannot read back. A datetime dtype takes a gregor @tt{date} as its midnight, as
Python's @tt{pl.Series([date(2013, 1, 1)], dtype=pl.Datetime)} does, but not a
list that mixes dates with datetimes or moments, which Python refuses too. A
@racket['date] dtype refuses a datetime or moment, where Python ignores
@tt{dtype=pl.Date} and returns a @tt{Datetime} column.

A gregor @tt{moment} is an instant with a time zone, and makes a zoned
column, as Python's aware @tt{datetime} does. A column has one zone, so a
list settles it as Python settles a list: the first value that is not null
decides. A moment in a named zone gives that zone, @racket["Europe/Brussels"]
or @racket["UTC"]; a moment at a fixed offset (gregor's @racket[#:tz 3600])
gives @racket["UTC"]; and each other moment keeps its instant in that zone.
A naive gregor @tt{datetime} in a zoned column is read as UTC, and a
@tt{date} as its midnight in UTC, as in Python. A list whose first value is
naive makes a naive column of each moment's UTC clock time.
@racket[#:dtype] names the column's dtype outright, under the same reading:
a zoned dtype converts every moment to its zone, and a naive one takes each
moment's UTC clock time, where Python's @tt{pl.Datetime("us")} keeps the
values' zone.

Polars reads zones from chrono-tz's compiled copy of the tz database, and
every reading here is Polars': a moment read back carries the offset Polars
gives its instant, and a printed series or dataframe and @racket[describe]
show what Python shows. gregor's own functions --- @tt{moment}, and its
arithmetic on a moment --- read zones through tzinfo instead, from the
system's zoneinfo (or the tzdata package's copy, when it is installed), and
the two can disagree. tzinfo ignores the rule a zoneinfo file gives for
times after its last listed change, so it misses daylight saving after 2037,
and on a system whose zoneinfo is built "slim", sooner; many systems merge
zones' histories before 1970; and some lack the old names, such as
@racket["US/Pacific"], that a column may still carry (#172). The instant is never
in doubt: a moment you build stores the instant its own offset gives, and a
moment read back is the column's instant.

Reading back, @racket[ref] and every conversion in
@secref["ref-series-convert"] return each value with its column's full
precision: a millisecond, microsecond or nanosecond datetime as the gregor
@tt{datetime} (or, for a zoned column, @tt{moment} in the column's zone) of
exactly that instant, where Python's @tt{to_list} stops at the
microsecond. A date column's years may be negative, as gregor's and
Polars' may.

@examples[#:eval ev #:hidden (require gregor/period gregor/time)]

@examples[#:eval ev #:label #f
(series (list (date 2013 1 1) polars-null (date -1300 5 23)) #:name "d")
(series (list (time 5 6 7 123456789)) #:name "t")
(series (list (datetime 2013 1 1 5 6 7 123456000)) #:name "dt")
(series (list (datetime 2013 1 1 5 6 7 123456789)) #:name "dt")
(series (list (datetime 2013 1 1 5 6 7 123456789) (datetime 1600 1 1)) #:name "dt")
(series (list (hours 36) (minutes 90)) #:name "wait")
(series (list (datetime 2013 1 1 5 6 7 123456789))
        #:name "dt" #:dtype '(datetime milliseconds))
(series (list (date 2013 1 1) polars-null (date 1500 5 23)) #:name "d" #:dtype 'datetime)
(eval:error (series (list (date 2013 1 1) (datetime 2013 1 1 5)) #:dtype 'datetime))
(series->list (cast (series '(1500 -1) #:dtype 'i64) '(datetime milliseconds)))
(define calendar
  (dataframe [d (list (date 2013 5 31) (date 2013 6 1) (date 2013 6 2))]
             [v '(1 2 3)]))
(filter calendar (> (col "d") (date 2013 6 1)))
(filter calendar (is-between "d" (date 2013 5 31) (datetime 2013 6 1 12)))
(filter calendar (is-in "d" (list (date 2013 5 31) (date 2013 6 2))))
(eval:error (is-in "d" (list (datetime 2013 5 31) (moment 2013 6 2 #:tz "UTC"))))
(series (list (moment 2021 3 27 #:tz "Europe/Brussels")
              (moment 2021 3 28 5 #:tz "Europe/Brussels")
              (moment 2021 3 27 #:tz "Asia/Kathmandu"))
        #:name "zoned")
(series->list (series (list (moment 2021 3 27 #:tz 3600)) #:name "offset"))
(series (list (datetime 2021 3 27 12)) #:dtype '(datetime milliseconds "Europe/Brussels"))
(series (list (date 2013 1 1) polars-null (date 2013 7 1))
        #:dtype '(datetime milliseconds "Europe/Paris"))
(eval:error (series (list (datetime 2021 3 27)) #:dtype '(datetime microseconds "Mars/Base")))
(eval:error (series (list (months 1))))
(eval:error (series (list (datetime 1500 1 1)) #:dtype '(datetime nanoseconds)))]

@subsection[#:tag "ref-categorical"]{Categorical, Enum and Decimal}

A @racket['categorical] column stores each distinct string once and a code
per row, as Polars' @tt{Categorical}; an Enum column (dtype
@racket['(enum cat ...)], defined with @racket[define-enum]) does the same
over categories declared up front, in order, as @tt{pl.Enum}. Both read back as symbols, which Racket interns: a symbol is
already the dictionary encoding. The codes stay inside Polars. Every
categorical column in the process shares them, and they restart once the
last one is dropped, so each conversion fetches the strings afresh.

@itemlist[
  @item{Build one with @racket[series] (a list of symbols infers
    @racket['categorical]), @racket[cast], or
    @racket[read-csv]'s @racket[#:schema-overrides] (@racket['categorical]
    only).}
  @item{A categorical sorts and compares by its strings; an Enum by the
    declared order of its categories.}
  @item{A value outside an Enum's categories raises, whether it is built,
    cast or compared; a categorical takes any string.}
  @item{A value or category may hold any character, a NUL included, as in
    Python.}
  @item{Two categorical columns share one encoding, so they join, stack
    and compare without re-encoding; two Enums with the same categories
    are the same dtype.}
  @item{@racket[describe] gives a categorical or Enum column
    @tt{count} and @tt{null_count} only, as Python does.}]

@defform[(define-enum id category ...+)
         #:grammar ([category id string])]{
  Binds @racket[id] to the Enum dtype with the given categories, in order:
  the datum @racket['(enum category ...)] that @racket[dtype] reports for
  such a column, so @racket[equal?] compares the two. A string category is
  the symbol of that string, for a name that is not an identifier. A
  duplicate category, or none, is a syntax error. The datum itself is
  accepted wherever a dtype is (@tt{pl.Enum([...])}).

  @examples[#:eval ev #:label #f
  (define-enum log-levels debug info warning error)
  log-levels
  (define levels (series '(debug info debug error) #:name "level" #:dtype log-levels))
  (equal? (dtype levels) log-levels)
  (series->list (cast (series '("warning" "info")) log-levels))
  (define-enum sizes small "Very High")
  sizes
  (eval:error (define-enum twice debug info debug))
  (eval:error (series '(info fatal) #:dtype log-levels))]}

A @racket['(decimal precision scale)] column holds exact decimals, which
@racket[ref] and the conversions read as exact rationals. It comes from
Parquet, from @racket[cast], or from @racket[str-json-decode];
@racket[series] does not build one, so cast a column of strings.

@examples[#:eval ev #:label #f
(for/sum ([price (cast (series '("0.10" "0.20")) '(decimal 4 2))]) price)]

@examples[#:eval ev #:label #f
(define logs
  (dataframe
   [level '(debug info debug error) #:dtype log-levels]
   [source '(api db api db)]))
(for/list ([name (column-names logs)]) (dtype (ref logs name)))
(filter logs (> (col "level") 'info))
(sort logs "level")
(sort logs "source")
(ref (ref logs "source") 1)
(select logs (col 'categorical))
(eval:error (select logs (> (col "level") 'fatal)))
(map symbol->string (series->list (series (list "api" "d\u0000b") #:dtype 'categorical)))
(define produce (read-parquet "produce.parquet"))
(dtype (ref produce "price"))
(for/sum ([price (ref produce "price")] #:unless (polars-null? price)) price)]

@subsection[#:tag "ref-nested"]{Lists, arrays and structs}

A @deftech{nested dtype} holds a value per row that is itself a list of
values of one dtype, an array of a fixed width, or a record of named fields.
A cast or a selection names one by its spelling; @racket[dtype] returns the
canonical datum, with string field names and canonical leaves.

@racketgrammar*[
  #:literals (list array struct binary duration decimal)
  [nested-dtype (list dtype) (array dtype width) (struct [name dtype] ...)]
  [dtype flat-dtype binary duration (decimal precision scale) nested-dtype]
  [name symbol string]]

Here @racket[flat-dtype] is any non-nested @racket[dtype-spec?] value,
@racket[width] a natural number, and @racket[precision] and @racket[scale]
as for @racket[cast]. Field names, after a symbol is read as its
string, must be distinct. A cast of a list column to an @racket[array]
fails unless every row has @racket[width] elements; a struct cast matches
fields by name, so a field the source lacks is null. @racket[series] and the
@racket[dataframe] clauses build one from Racket values: a list, vector or
series for a List row, a vector, list or series of exactly @racket[width]
elements for an Array row, and a hash for a Struct row, whose keys are
strings or symbols naming fields; @racket[polars-null] is a null at any
depth. A missing key is null; a key the dtype lacks is an error. Without
@racket[#:dtype], each position is inferred over all of its values as a flat
column is, so integers beside floats are @racket['float64] there too; a
struct's fields are the union of the keys in @racket[string<?] order, a
series element keeps its dtype, and a vector is a List row, so an Array needs
@racket[#:dtype]. A value that does not fit its position is refused by a
one-line contract error without blame, naming the position as a skeleton
such as @racket['(list _)]. A Parquet file keeps every nested
dtype but a struct with no fields; NDJSON keeps lists and structs and reads
an Array back as a List. Values read back as in @secref["ref-series-convert"].
@racket[as-struct], @racket[concat-list] and @racket[implode] build one from
flat columns; @racket[explode] and @racket[unnest] flatten it. The functions
from @racket[list-len] to @racket[list-item] work on the lists of a List
column, those from @racket[arr-len] to @racket[arr->list] on the arrays of an
Array column, and those from @racket[struct-field] to
@racket[name-suffix-fields] on the fields of a Struct column. The arithmetic
operators work leaf by leaf on List and Array columns (@racket[+]),
@racket[lit] makes a List or Struct literal of a list, vector or hash, and
@racket[first] and @racket[last] read a nested cell as a plain value.

@examples[#:eval ev #:label #f
(define grouped
  (~> (dataframe ["g" '("a" "b" "a")] ["v" '(1 2 3)])
      (group-by "g")
      (agg (col "v"))
      (sort "g")))
grouped
(dtype (ref grouped "v"))
(series->list (ref grouped "v"))
(ref nested "deep")
(define nothing (series (list polars-null polars-null)))
(dtype (cast nothing '(struct [id u32] ["first name" str])))
(dtype (cast nothing '(array (list f32) 3)))
(dtype (cast nothing '(list (datetime milliseconds "Europe/Brussels"))))
(eval:error (cast nothing '(struct [a i64] ["a" str])))
(select grouped (col '(list i64)))
(define scores (series '((1 2) (3) ()) #:dtype '(list u8)))
(series (for/list ([cell scores]) cell))
(series->list (series (list (hash "b" 1) (hash "a" "x"))))
(series (list '(1 2) (vector 3 polars-null) polars-null) #:dtype '(array i64 2))
(eval:error (series (list '(1 2 3)) #:dtype '(array i64 2)))
(eval:error (series (list (hash "a" 1 "z" 2)) #:dtype '(struct [a i64])))
(eval:error (series (list (hash "a" 1) (hash "a" "x"))))]

@subsection[#:tag "promotion"]{dtype promotion}

Reductions follow a simple, predictable rule. The widening order, narrow to
wide, is

@itemlist[
  @item{@racket['int8] < @racket['int16] < @racket['int32] < @racket['int64]}
  @item{@racket['uint8] < @racket['uint16] < @racket['uint32] < @racket['uint64]}
  @item{any integer < @racket['float32] < @racket['float64]}
]

@racket[sum], @racket[min] and @racket[max] preserve the input dtype.
@racket[mean] promotes to @racket['float64]. Use @racket[series-cast] to change
a series' dtype explicitly.

A plain value beside a series in an operator follows Python 1.42.1's eager
operators. It is a constant of the series' dtype when it fits: a boolean
beside a numeric series is 1 or 0, and a number or boolean compared with a
string series is its string as Python's @tt{str} spells it (@tt{1e-05},
@tt{inf}, @tt{True}). A gregor value keeps its own dtype (but @racket[mod] of
a float series and a datetime reads the datetime's physical integer, as
Python does), a non-integer real beside an integer series is
@racket['float64], and in arithmetic a string or symbol is a string, so
@racket[+] concatenates. @racket[+] of a string and a date, time or datetime,
naive or zoned, concatenates the temporal's text, as Python does
(@tt{2024-01-01 00:00:00.000000+01:00}): two series, a date or datetime value
on either side of a string series, or a string or symbol after a temporal
series; a string before a temporal series raises, as Python's does. A
@racket['null] series beside a temporal series in @racket[-], or beside a
duration series in @racket[+], gives null durations. Both hold for series and
plain values, not inside @racket[select]: there @racket[(+ (col "s") (col "d"))]
of a string column and a date column raises, as Python's expression form does.
Otherwise the operator runs its expression form,
@racket[(_op (col _name) _value)], with that form's dtypes and values: beside
a @racket['null] series (where Python's eager operators raise on a number) or with
@racket[polars-null], beside an Enum series a string or symbol, beside a
Decimal series a real or boolean (compared as 1 or 0), beside a duration
series a number in @racket[*], a string before a series in @racket[+], beside
an integer series an integer within Int64 past the dtype's range (unless a
row's exact result falls outside the dtype that form gives, which raises
@racket[exn:fail:contract] naming the value, as Python's eager operator raises
an @tt{OverflowError} for any such integer), in
@racket[/] a negative integer beside an unsigned series, and beside a
@racket['boolean] series an integer in @racket[/]. An integer from
@racket[(expt 2 63)] to @racket[(sub1 (expt 2 64))], which only @racket[lit]'s
UInt64 literal carries, is a constant beside a @racket['uint64] series (where
Python's operator wraps, as ours does), takes the expression form beside a
Decimal series, and is refused beside any other integer or @racket['boolean]
series and a @racket['null] one, where Python's eager operators raise an
@tt{OverflowError} (a @tt{TypeError} beside Null), except in @racket[/],
where Python gives @racket['float64] (@racket['float64] nulls beside Null)
and ours refuses, since its @racket[/] of integers is integer division;
beside a float or string series it is what any integer is there. Any other
value raises @racket[exn:fail:contract] naming it and the series' dtype,
where Python raises a @tt{TypeError}: a string, symbol or boolean compared with a numeric
series, a gregor value compared with a series of another kind (a date with a
datetime series aside), a time in arithmetic, a date in @racket[mod] of a
float series, a negative integer beside an unsigned series, or a value no
literal takes. @racket[mod] refuses a temporal series, the left one when both
are series, whatever the other operand, as Python's @tt{%} does. A
@racket[/] of integer, boolean or null operands is integer division (the
floored @racket['float64] quotient for a signed integer series beside a
UInt64 one; two
Null operands aside, which give @racket['float64]); any other is Python's
true division, which first casts an integer, boolean or null series, a
Decimal series under a boolean or a temporal value on its left, and a series
under a plain number on its left, to @racket['float64], and divides a duration
series by a number. The result takes the series' name on either side;
Python's eager operator instead names it @tt{literal} for a plain value left
of @racket[+], @racket[-], @racket[*] or @racket[/] on a Decimal series, left
of @racket[*] on a Duration series, and for a string left of @racket[+]. The operand audit (@filepath{polars/tests/generic/operand-audit.rkt}) holds every
operator to Python's outcome, row by row, and records ours, with its reason,
where they still differ.

@examples[#:eval ev #:label #f
(+ (series '(1 2) #:dtype 'u8) 300)
(eval:error (+ (series '(10 20) #:dtype 'i8) (sub1 (expt 2 63))))
(eval:error (- (series '(1 2) #:dtype 'u8) 300))
(+ (series '(1 2) #:dtype 'u64) (expt 2 63))
(eval:error (+ (series '(1 2)) (expt 2 63)))
(+ (series '(1 2)) "x")
(+ (series '("due " "paid ")) (series (list (date 2024 1 1) polars-null)))
(+ (series '("at " "since ")) (moment 2024 1 1 #:tz "Europe/Paris"))
(eval:error (+ "x" (series (list (date 2024 1 1)))))
(eval:error (select (dataframe ["s" '("due ")]
                               [d (list (date 2024 1 1))])
                    (+ (col "s") (col "d"))))
(- (series (list (date 2024 1 1) (date 2024 1 2)) #:name "d")
   (series (list polars-null polars-null)))
(+ (series '(1 2)) #t)
(- 10 (series '(1 2) #:name "n"))
(= (series '("x" "y")) 1)
(= (series '("1e-05" "x")) 1e-5)
(/ (series '(1 2)) (series '(1.5 2.0) #:dtype 'f32))
(mod (series '(1 2)) (series (list (date 2024 1 1) (date 2024 1 2))))
(* (series (list (hours 1) (hours 2))) 2)
(/ (series (list (hours 1) (hours 2))) 2.5)
(= (series (list "low" "mid" polars-null "high") #:dtype '(enum low mid high)) "bogus")
(eval:error (+ (series '(1 2) #:dtype 'u8) -1))
(eval:error (= (series '(1 2)) (date 2024 1 1)))
(eval:error (mod (series (list (date 2024 1 1))) (series '(1))))]

@section[#:tag "ref-dataframes"]{DataFrames}

A @tech{dataframe} is a collection of equal-length named series. Like a
series it is a wrapper value (@racket[dataframe?]) carrying the column data; it
prints as a Polars table, so @racket[display] (or @racket[~a], or the REPL)
renders it with no separate display call.

@defproc[(dataframe? [v any/c]) boolean?]{
  Returns @racket[#t] if @racket[v] is a dataframe.}

@defform[(dataframe column ...)
         #:grammar ([column [values-expr column-option ...]
                            [name values-expr column-option ...]
                            part-expr]
                    [name id string]
                    [column-option (code:line #:name name-expr)
                                   (code:line #:dtype dtype-expr)])
         #:contracts ([values-expr (or/c list? vector? Series-ptr? sequence?)]
                      [name-expr (or/c symbol? utf-8-name/c)]
                      [dtype-expr (or/c #f dtype-spec? decimal-spec/c 'binary 'duration)]
                      [part-expr (or/c Series-ptr? (listof Series-ptr?))])]{
  Builds a dataframe, one column per @racket[column], left to right, each
  built before the next clause is evaluated. A clause of the first form is a column named by its @racket[#:name], which it must have;
  so @racket[(f #:name "a")] is a column, never a call. One of the second form
  is named by @racket[name], a string or an identifier with no binding where the
  clause is (@racket[x] names @racket["x"], @racket[|dep time|] names
  @racket["dep time"]), and takes no @racket[#:name]. A @racket[values-expr]
  that is a list, vector or other sequence of single values, but not a string,
  byte string, hash or number, is built as @racket[series] builds it, with
  @racket[#:dtype]; a series is renamed, and cast with @racket[#:dtype] as
  @racket[cast] casts, without a copy through Racket. Any other
  @racket[column] is an expression giving a series or a list of series, spliced
  in. The columns need equal lengths and distinct names. As an expression,
  @racket[dataframe] is the procedure over series and lists of series.

  A bound identifier, such as @racket[date] or @racket[count], is never a
  @racket[name]; write @racket[[vals #:name 'date]] or @racket[["date" vals]]. A
  bracketed clause that is not a column is a syntax error; a parenthesized one
  is an expression, so a misspelt @racket[(serie vals)] is a column named
  @racket["serie"]. At the top level (the REPL, these examples), an identifier
  with no binding when the form is expanded is looked up each time it runs: a
  variable defined by then heads an expression.

  @examples[#:eval ev #:label #f #:preserve-source-locations
(dataframe [carrier '("UA" "AA" "UA")]
           [dep (in-range 3) #:dtype 'i32])
(dataframe [(list (date 2026 1 1) (date 2026 6 1)) #:name 'date]
           ["height" '(1.56 1.77)]
           [|dep time| (vector 5 7)])
(define carriers (series '("UA" "AA") #:name "c"))
(dataframe [carrier carriers #:dtype 'categorical] carriers)
(dataframe (list carriers) (series '(1 2) #:name "n"))
(apply dataframe
       (for/list ([c (in-dataframe-columns (dataframe [a '(1 2)] [b '(3 4)]))]) c))
(eval:error (dataframe [date (list (date 2026 1 1))]))
(eval:error (dataframe [k '(1 2) #:name "n"]))
(eval:error (dataframe [a '(1 2)] [b '(3)]))
(eval:error (dataframe [a "abc"]))
(dataframe ["tags" '(("a" "z") () ("q"))]
           ["point" (list (hash "x" 1.5 "y" "p") polars-null (hash "x" -2.0))])]}

@deftogether[(@defproc[(shape [x has-shape?]) (listof exact-nonnegative-integer?)]
              @defproc[(shape/values [x has-shape?]) (values exact-nonnegative-integer? ...)]
              @defproc[(height [d dataframe?]) exact-nonnegative-integer?]
              @defproc[(width [d dataframe?]) exact-nonnegative-integer?])]{
  @racket[shape] returns the dimensions as a list — @racket[(list rows cols)] for
  a dataframe and @racket[(list n)] for a series — mirroring Polars' shape
  tuples. @racket[shape/values] returns the same dimensions as multiple
  @racket[values], for callers that want to bind them positionally with
  @racket[let-values] or @racket[define-values]. @racket[height] and
  @racket[width] return the row and column counts of a dataframe; @racket[height]
  is also @racket[(len d)].}

@deftogether[(@defproc[(column-names [d dataframe?]) (listof string?)]
              @defproc[(column-name [d dataframe?] [i exact-nonnegative-integer?]) string?])]{
  @racket[column-names] returns all column names in order; @racket[column-name]
  returns the name of the column at index @racket[i].}

@defproc[(ref [x has-ref?]
              [key (or/c exact-nonnegative-integer? string?) _absent]
              [#:columns columns
                         (or/c exact-nonnegative-integer? string?
                               (listof (or/c exact-nonnegative-integer? string?)))
                         _absent]
              [#:rows rows any/c _absent])
         any/c]{
  The generic element / column accessor. On a series, @racket[(ref s i)] returns
  the element at index @racket[i]; a List or Array element is a series of the
  cell's elements, named @racket[""] and of the inner dtype, as Python's
  @tt{s[i]} gives a @tt{Series}; a Struct element is an immutable hash of plain
  values, as @racket[series->list] gives it; and a null one is
  @racket[polars-null]. On
  a dataframe, a single selector — given
  positionally or as @racket[#:columns] — returns that column (by name or index)
  as a series, and a @emph{list} of selectors returns a column-projected
  dataframe. It is data-first, so it threads. A name in the list is taken
  literally, never as a pattern; a name the frame lacks, or a column selected
  twice, raises. @racket[#:rows] is reserved for
  row slicing and currently raises an error. Provided by the @racket[gen:has-ref]
  interface. For a whole column, @racket[series->list] and its siblings convert
  in one pass where a @racket[ref] loop makes one foreign call per element.

  @examples[#:eval ev
(define starred (dataframe ["*" '(1)] [b '(2)]))
(ref starred '("*"))
(eval:error (ref starred '("b" 1)))
(ref (ref nested "tags") 0)
(series->list (ref (ref nested "tags") 0))
(ref (ref nested "point") 0)
(ref (ref nested "point") 1)]}

@defproc[(describe [x (or/c series? dataframe?)]) dataframe?]{
  Mirrors Polars' @tt{.describe()}: returns a summary-statistics @tech{dataframe}
  (which prints as a table). For a series the result has a @racket["statistic"]
  column and a @racket["value"] column, with rows adapted to the dtype — a
  numeric series gets @racket["count"], @racket["null_count"], @racket["mean"],
  @racket["std"], @racket["min"], @racket["25%"], @racket["50%"], @racket["75%"]
  and @racket["max"]; a temporal series (date, datetime, time, duration) drops
  @racket["std"]; a boolean series also drops the quantiles; a string series
  keeps @racket["count"], @racket["null_count"], @racket["min"] and
  @racket["max"]; any other dtype just the two counts. For a dataframe the
  result uses Polars' fixed nine-row layout (a @racket["statistic"] column plus
  one column per input column), leaving a cell @racket[polars-null] where a
  column has no value for that statistic.

  Numeric, boolean, null and nested columns summarise as @racket['float64],
  every other column as strings; temporal values are written as Python prints
  them, a zoned datetime as its local time and UTC offset. Quantiles use
  nearest interpolation. Every statistic of every column comes from one
  query, so Polars computes the columns in parallel.

  API gap: a binary column gets no @racket["min"] or @racket["max"].

  Numeric, string and boolean columns, with nulls:

  @examples[#:eval ev #:label #f
(define flights
  (dataframe
   [carrier (list "UA" "AA" "UA" polars-null)]
   [distance (list 1400 733 polars-null 1089)]
   [on_time (list #t #f #t #t)]))
(describe flights)]

  Datetime, duration and date columns get a mean and quartiles; a date
  column's mean is a datetime:

  @examples[#:eval ev #:label #f
(define times
  (~> (dataframe
       [scheduled (list (datetime 2013 1 1 5) (datetime 2013 1 1 6)
                        (datetime 2013 1 2 7) (datetime 2013 1 3 8))]
       [departed (list (datetime 2013 1 1 5 12) (datetime 2013 1 1 5 57)
                       polars-null (datetime 2013 1 3 9 30))])
      (with-columns (alias (- (col "departed") (col "scheduled")) "delay")
                    (alias (cast "scheduled" 'date) "day"))))
(describe times)]

  A zoned datetime column's statistics carry the offset in force at each:

  @examples[#:eval ev #:label #f
(describe (series (list (moment 2021 3 27 12 #:tz "Europe/Brussels")
                        (moment 2021 7 1 #:tz "Europe/Brussels"))
                  #:name "local"))]

  A series keeps only the rows its dtype has:

  @examples[#:eval ev #:label #f
(describe (series (list 3 1 polars-null 4 1 5) #:name "n"))
(describe (ref times "day"))]

  A nested column (here the lists @racket[agg] collects) and a null-dtype
  column report only their counts, as floats; a frame with no rows reports
  zero counts:

  @examples[#:eval ev #:label #f
(~> flights (group-by "carrier") (agg (col "distance")) describe)
(~> flights (select (alias (cast "carrier" 'null) "nothing")) describe)
(describe (head flights 0))]}

@subsection[#:tag "ref-dataframe-convert"]{Converting to Racket values}

@defproc[(dataframe->columns [d dataframe?]
                             [#:columns columns (listof string?) (column-names d)]
                             [#:null null-value any/c polars-null])
         (listof (cons/c string? vector?))]{
  Returns each selected column, in the order of @racket[columns], paired with
  @racket[(series->vector column #:null null-value)]. Mirrors Polars'
  @tt{DataFrame.to_dict(as_series=False)}. An unknown or repeated name, or a
  column of an unsupported dtype, raises @racket[exn:fail:contract] naming the
  column. A nested column's vector holds its cells as @racket[series->vector]
  gives them.

  @examples[#:eval ev #:label #f
(define kv (dataframe [k '("a" "b")]
                      [v (list 1 polars-null)]))
(dataframe->columns kv)
(dataframe->columns kv #:columns '("v" "k") #:null 0)
(eval:error (dataframe->columns kv #:columns '("k" "k")))
(eval:error (dataframe->columns kv #:columns '("nope")))]}

@defproc[(dataframe->hash [d dataframe?]
                          [#:columns columns (listof string?) (column-names d)]
                          [#:null null-value any/c polars-null])
         (and/c (hash/c string? vector?) immutable?)]{
  Like @racket[dataframe->columns], but returns an immutable hash from each
  selected column's name to its vector, as Polars' @tt{DataFrame.to_dict()} gives
  a dict. The same names are checked and the same errors raised. A nested
  column's vector holds its cells as @racket[series->vector] gives them.

  @examples[#:eval ev #:label #f
(dataframe->hash kv)
(hash-ref (dataframe->hash kv #:null 0) "v")
(dataframe->hash kv #:columns '("k"))
(eval:error (dataframe->hash kv #:columns '("nope")))
(hash-ref (dataframe->hash nested #:columns '("scores")) "scores")]}

@defproc[(in-dataframe-columns [d dataframe?]
                               [#:columns columns (listof string?) (column-names d)])
         sequence?]{
  Returns a sequence of the selected columns of @racket[d], in the order of
  @racket[columns], each as a @tech{series} named after its column, as Polars'
  @tt{DataFrame.iter_columns()} does. Each column is fetched when the sequence
  reaches it, and is released once nothing refers to it. An unknown or repeated
  name raises @racket[exn:fail:contract] naming the column. The dataframe itself
  is not a sequence.

  @examples[#:eval ev #:label #f
(for/list ([column (in-dataframe-columns kv)]) (series-name column))
(for/list ([column (in-dataframe-columns kv #:columns '("v"))])
  (series->list column #:null 0))
(for/first ([column (in-dataframe-columns kv)]) column)
(eval:error (in-dataframe-columns kv #:columns '("k" "k")))]}

@defproc[(in-dataframe-rows [d dataframe?]
                            [#:columns columns (listof string?) (column-names d)]
                            [#:named? named? boolean? #f]
                            [#:null null-value any/c polars-null]
                            [#:buffer-size buffer-size exact-positive-integer? 512])
         sequence?]{
  Returns a sequence of the rows of @racket[d], as Polars'
  @tt{DataFrame.iter_rows()} does. Each row holds the selected columns in the
  order of @racket[columns]: a fresh mutable vector of their values, or, when
  @racket[named?] is true, an immutable hash from each column's name to its
  value, as @tt{iter_rows(named=True)} gives a dict. A value is what
  @racket[ref] returns, as in @secref["ref-series-convert"], with
  @racket[null-value] in place of a null. A nested value is converted with its
  column's block, as @racket[series->list] converts it. With no columns, each
  row is empty.

  The rows are converted @racket[buffer-size] at a time, as
  @tt{buffer_size} does: each buffer is one bulk copy per column, never a
  foreign call per value. A loop holds one buffer's values at a time, so memory
  stays bounded for any height, and one that stops early converts at most one
  buffer beyond the rows it reads. A larger buffer makes fewer calls and holds
  more values.

  The columns are fetched and checked when @racket[in-dataframe-rows] is
  called: an unknown or repeated name, or a column of an unsupported dtype,
  raises @racket[exn:fail:contract] naming the column. The sequence holds those
  columns rather than @racket[d], and each iteration starts from the first row.
  A lazyframe is not accepted; @racket[collect] it first. Python's
  @tt{buffer_size=0}, a row at a time, has no counterpart.

  @examples[#:eval ev #:label #f
(define trips
  (dataframe [carrier '(UA AA UA)]
             [delay (list 2 polars-null -3)]
             (cast (series (list (datetime 2013 1 1) (datetime 2013 1 1)
                                 (datetime 2013 1 2))
                           #:name "day")
                   'date)))
(for/list ([row (in-dataframe-rows trips)]) row)
(for/list ([row (in-dataframe-rows trips #:columns '("delay" "carrier") #:named? #t)])
  row)
(for/sum ([row (in-dataframe-rows trips #:columns '("delay") #:null 0)])
  (vector-ref row 0))
(for/list ([row (in-dataframe-rows trips #:buffer-size 2)])
  (define-values (carrier delay day) (vector->values row))
  (list carrier (date->iso8601 day)))
(eval:error (in-dataframe-rows trips #:columns '("nope")))
(eval:error (in-dataframe-rows trips #:buffer-size 0))]}

@defproc[(dataframe->rows [d dataframe?]
                          [#:columns columns (listof string?) (column-names d)]
                          [#:named? named? boolean? #f]
                          [#:null null-value any/c polars-null])
         (listof (or/c vector? (and/c hash? immutable?)))]{
  Returns every row of @racket[d] in a list, each as @racket[in-dataframe-rows]
  gives it: Polars' @tt{DataFrame.rows()}, and with @racket[named?] true
  @tt{DataFrame.rows(named=True)}, which is @tt{DataFrame.to_dicts()}. The same
  names are checked and the same errors raised.

  @examples[#:eval ev #:label #f
(dataframe->rows trips)
(dataframe->rows trips #:columns '("carrier") #:named? #t)
(dataframe->rows (head trips 0))
(eval:error (dataframe->rows trips #:columns '("day" "day")))
(dataframe->rows nested #:columns '("id" "point") #:named? #t)]}

@defproc[(dataframe->f64vector [d dataframe?]
                               [#:columns columns (listof string?) (column-names d)]
                               [#:order order (or/c 'fortran 'c) 'fortran]
                               [#:null null-value (or/c real? 'error) +nan.0])
         (values f64vector? exact-nonnegative-integer? exact-nonnegative-integer?)]{
  Copies the selected columns into one fresh @racket[f64vector] and returns it
  with its row and column counts, mirroring Polars' @tt{DataFrame.to_numpy()}.
  With @racket['fortran] (column-major, the default) row @racket[i] of column
  @racket[j] is at index @racket[(+ (* j nrows) i)]; with @racket['c]
  (row-major) it is at @racket[(+ (* i ncols) j)]. Each column converts as by
  @racket[series->f64vector]. Every column's dtype is checked before anything is
  copied, and a column that is not numeric raises naming the column and its
  dtype. With @racket['error], a null raises naming the first column in
  @racket[columns] that has one, and that column's first null row. As with
  @racket[series->f64vector], the buffer may move: hand it only to a foreign
  call that is not @racket[#:blocking?].

  @examples[#:eval ev #:label #f
(define xy (dataframe [a (list 1 2 polars-null)]
                      [b '(0.5 1.5 2.5)]))
(define-values (m nrows ncols) (dataframe->f64vector xy))
(list nrows ncols)
(f64vector->list m)
(define-values (m/f rows/f cols/f) (dataframe->f64vector xy #:order 'fortran))
(equal? (f64vector->list m/f) (f64vector->list m))
(define-values (m/c rows/c cols/c) (dataframe->f64vector xy #:order 'c))
(f64vector->list m/c)
(define-values (b rows/b cols/b) (dataframe->f64vector xy #:columns '("b") #:null 'error))
(f64vector->list b)
(define-values (z rows/z cols/z) (dataframe->f64vector xy #:null 0))
(f64vector->list z)
(eval:error (dataframe->f64vector xy #:null 'error))
(eval:error (dataframe->f64vector (dataframe ["s" '("p")])))]}

@section[#:tag "ref-lazy"]{Lazy frames}

A @deftech{lazyframe} is a query plan: a sequence of operations over a frame
that Polars optimises as a whole and runs only when asked to collect. The
fluent @racket[lazy] starts one and @racket[collect] runs it.

@defproc[(lazyframe? [v any/c]) boolean?]{
  Recognises the wrapper produced by the fluent @racket[lazy].}

@section[#:tag "ref-generic-interfaces"]{Generic interfaces}

The high-level operations are small, purpose-named
@racketmodname[racket/generic] interfaces. A wrapper implements the interface
for each capability it has — a series and a dataframe both have a @racket[len]
and a @racket[shape], so both implement @racket[gen:sized] and
@racket[gen:has-shape]; only a series has a @racket[dtype]. Each interface
exports its method(s) and a predicate that recognises values implementing it.

@deftogether[(@defidform[gen:has-ref]
              @defproc[(has-ref? [v any/c]) boolean?])]{
  The @racket[ref] capability (method: @racket[ref]). Implemented by series and
  dataframes.}

@deftogether[(@defidform[gen:sized]
              @defproc[(sized? [v any/c]) boolean?])]{
  The @racket[len] capability (method: @racket[len]). Implemented by series
  (number of elements) and dataframes (number of rows).}

@deftogether[(@defidform[gen:has-shape]
              @defproc[(has-shape? [v any/c]) boolean?])]{
  The @racket[shape] capability (method: @racket[shape]). Implemented by series
  and dataframes.}

@deftogether[(@defidform[gen:has-dtype]
              @defproc[(has-dtype? [v any/c]) boolean?])]{
  The @racket[dtype] capability (method: @racket[dtype]). Implemented by series.}

@deftogether[(@defidform[gen:has-null-count]
              @defproc[(has-null-count? [v any/c]) boolean?])]{
  The @racket[null-count] capability (method: @racket[null-count]). Implemented
  by series.}

A series is also a Racket sequence (through @racket[prop:sequence]): a
@racket[for] clause, @racket[sequence?] and the @racketmodname[racket/sequence]
operations see its elements, converted a block of rows at a time as by
@racket[in-series], with @racket[polars-null] for a null entry. A dataframe is
not a sequence; iterate over its rows with @racket[in-dataframe-rows] or its
columns with @racket[in-dataframe-columns], or convert them with
@racket[dataframe->rows] or @racket[dataframe->columns].

@examples[#:eval ev #:label #f
(define ages (series (list 34 polars-null 51) #:name "age"))
(sequence? ages)
(for/list ([age ages]) age)
(for/sum ([age ages] #:unless (polars-null? age)) age)
(sequence? (dataframe ages))]

@section[#:tag "ref-selectors"]{Selectors}

@defmodule[polars/selectors]

Python's @tt{polars.selectors}. The names collide with those of
@racketmodname[racket/base] and @racketmodname[polars], so require the module
under a prefix, as this manual does:

@racketblock[
(require polars (prefix-in cs: polars/selectors))
]

A @deftech{selector} is an @tech{expression} that picks columns by dtype, name
or position when a frame runs it. Between two selectors @racket[or],
@racket[and], @racket[-] and @racket[xor] are the set operations
(@tt{| & - ^}), and @racket[not] of one is every other column (@tt{~}).
Beside anything else, and under any other verb, a selector computes over each
column it picks, so @racket[(- (cs:float) 1)] is arithmetic. Boolean columns
are negated through @racket[(not (col 'bool))], as @racket[col] is no
selector. @racket[drop], @racket[pivot] and @racket[unpivot] take a selector
in place of column names.

The columns come in the frame's order, except that @racket[cs:by-name] and
@racket[cs:by-index] alone keep the order given.

@deftogether[(@defselector[(cs:selector? [v any/c]) boolean?]
              @defselector[(cs:expand-selector [d dataframe?] [selector cs:selector?])
                           (listof string?)])]{
  @racket[cs:selector?] is @racket[#t] of a selector or a combination of them
  (@tt{cs.is_selector}), and @racket[cs:expand-selector] gives the names one
  picks from @racket[d] (@tt{cs.expand_selector}).

  @examples[#:eval ev
(define trips
  (dataframe [id '(1 2)]
             [rider '("Ada" "Bo")]
             [km '(3.5 41.0)]
             [start (list (datetime 2024 1 1 8) (datetime 2024 1 1 9))]
             [stops '((1) (2 3))]
             [labels '(("new") ())]))
(select trips (or (cs:string) (cs:contains "m")))
(select trips (- (cs:numeric) (cs:by-name "id")))
(select trips (* (cs:float) 2))
(cs:expand-selector trips (not (cs:numeric)))
(and (cs:numeric) (cs:starts-with "k"))
(list (cs:selector? (cs:numeric)) (cs:selector? (* (cs:numeric) 2)))
(eval:error (cs:expand-selector trips (col "id")))]}

@deftogether[(@defselector[(cs:all) cs:selector?]
              @defselector[(cs:empty) cs:selector?]
              @defselector[(cs:first [#:strict strict boolean? #t]) cs:selector?]
              @defselector[(cs:last [#:strict strict boolean? #t]) cs:selector?]
              @defselector[(cs:by-index [index (or/c int64/c (listof int64/c))] ...
                                        [#:require-all require-all boolean? #t])
                           cs:selector?])]{
  Every column, none, and the columns at given positions, a negative one
  counted from the end. A position the frame lacks raises, unless
  @racket[strict] or @racket[require-all] is @racket[#f].

  @examples[#:eval ev
(cs:expand-selector trips (cs:by-index -1 0))
(cs:expand-selector trips (- (cs:all) (cs:first)))
(cs:expand-selector trips (cs:by-index '(0 99) #:require-all #f))
(eval:error (cs:expand-selector trips (cs:by-index 99)))]}

@deftogether[(@defselector[(cs:by-name [name (or/c utf-8-name/c utf-8-names/c)] ...
                                       [#:require-all require-all boolean? #t])
                           cs:selector?]
              @defselector[(cs:contains [substring string?] ...+) cs:selector?]
              @defselector[(cs:starts-with [prefix string?] ...+) cs:selector?]
              @defselector[(cs:ends-with [suffix string?] ...+) cs:selector?]
              @defselector[(cs:matches [pattern (or/c string? regexp?)]) cs:selector?])]{
  The columns named exactly, and those whose name contains, starts with or
  ends with any of the strings. @racket[cs:by-name] reads no pattern, and
  raises for a name the frame lacks unless @racket[require-all] is
  @racket[#f]. @racket[cs:matches] finds a Polars regex anywhere in the name;
  a regexp keeps its Racket meaning, as in @racket[col].

  @examples[#:eval ev
(cs:expand-selector trips (cs:by-name "km" "id"))
(cs:expand-selector trips (cs:by-name "km" "fare" #:require-all #f))
(cs:expand-selector trips (cs:starts-with "s" "t"))
(cs:expand-selector trips (cs:matches "^.{2}$"))
(eval:error (cs:expand-selector trips (cs:by-name "fare")))]}

@deftogether[(@defselector[(cs:alpha [#:ascii-only ascii-only boolean? #f]
                                     [#:ignore-spaces ignore-spaces boolean? #f])
                           cs:selector?]
              @defselector[(cs:alphanumeric [#:ascii-only ascii-only boolean? #f]
                                            [#:ignore-spaces ignore-spaces boolean? #f])
                           cs:selector?]
              @defselector[(cs:digit [#:ascii-only ascii-only boolean? #f]) cs:selector?])]{
  The columns whose name is all letters, all letters and digits, or all
  digits. @racket[ignore-spaces] lets it hold spaces too.

  @examples[#:eval ev
(define sheet
  (dataframe ["année" '(1)] ["2024" '(2)] ["q 1" '(3)]))
(cs:expand-selector sheet (cs:alpha))
(cs:expand-selector sheet (cs:alpha #:ascii-only #t))
(cs:expand-selector sheet (cs:alphanumeric #:ignore-spaces #t))
(cs:expand-selector sheet (cs:digit))
(eval:error (cs:digit #:ascii-only 1))]}

@deftogether[(@defselector[(cs:by-dtype [dtype dtype-spec?] ...) cs:selector?]
              @defselector[(cs:integer) cs:selector?]
              @defselector[(cs:signed-integer) cs:selector?]
              @defselector[(cs:unsigned-integer) cs:selector?]
              @defselector[(cs:float) cs:selector?]
              @defselector[(cs:decimal) cs:selector?]
              @defselector[(cs:numeric) cs:selector?]
              @defselector[(cs:boolean) cs:selector?]
              @defselector[(cs:string [#:include-categorical include-categorical boolean? #f])
                           cs:selector?]
              @defselector[(cs:categorical) cs:selector?]
              @defselector[(cs:enum) cs:selector?]
              @defselector[(cs:binary) cs:selector?]
              @defselector[(cs:date) cs:selector?]
              @defselector[(cs:time) cs:selector?]
              @defselector[(cs:temporal) cs:selector?]
              @defselector[(cs:struct) cs:selector?]
              @defselector[(cs:nested) cs:selector?])]{
  The columns of the dtypes given, or of a dtype or family of them.
  @racket[cs:numeric] is every integer, float and decimal,
  @racket[cs:temporal] every date, time, datetime and duration,
  @racket[cs:enum] an Enum of any categories, and @racket[cs:nested] every
  List, Array and Struct.

  @examples[#:eval ev
(cs:expand-selector trips (cs:by-dtype 'string '(list i64)))
(cs:expand-selector trips (cs:temporal))
(cs:expand-selector trips (or (cs:string) (cs:nested)))
(eval:error (cs:by-dtype 'text))]}

@deftogether[(@defselector[(cs:datetime
                            [#:time-unit unit
                             (or/c #f time-unit/c (listof time-unit/c))
                             #f]
                            [#:time-zone zone
                             (or/c #f "*" time-zone-name/c (listof (or/c #f "*" time-zone-name/c)))
                             '("*" #f)])
                           cs:selector?]
              @defselector[(cs:duration
                            [#:time-unit unit
                             (or/c #f time-unit/c (listof time-unit/c))
                             #f])
                           cs:selector?])]{
  The datetime or duration columns, in one of the units given or in any for
  @racket[#f]; a @racketidfont{time-unit/c} is @racket['nanoseconds],
  @racket['microseconds] or @racket['milliseconds]. As a zone, @racket["*"] is any zone and @racket[#f] is none.

  @examples[#:eval ev
(cs:expand-selector trips (cs:datetime #:time-unit '(microseconds nanoseconds)))
(cs:expand-selector trips (cs:datetime #:time-zone "*"))
(cs:expand-selector trips (cs:duration))
(eval:error (cs:datetime #:time-unit 'hours))]}

@deftogether[(@defselector[(cs:list [inner (or/c #f cs:selector?) #f]) cs:selector?]
              @defselector[(cs:array [inner (or/c #f cs:selector?) #f]
                                     [#:width width (or/c #f nonnegative-int64/c) #f])
                           cs:selector?])]{
  The List or Array columns, only those whose elements have a dtype
  @racket[inner] picks, and only Arrays of @racket[width], when given.
  @racket[inner] must select by dtype.

  @examples[#:eval ev
(cs:expand-selector trips (cs:list))
(cs:expand-selector trips (cs:list (cs:numeric)))
(cs:expand-selector trips (cs:array #:width 2))
(eval:error (cs:list (cs:by-name "stops")))]}

@defselector[(cs:exclude [columns (or/c cs:selector? string? regexp? dtype-spec?)] ...+)
             cs:selector?]{
  Every column but the ones given (@tt{cs.exclude}), each a selector or what
  @racket[col] takes. @racket[exclude] of a selector is one too.

  @examples[#:eval ev
(cs:expand-selector trips (cs:exclude "id" 'f64 (cs:nested)))
(cs:expand-selector trips (exclude (cs:numeric) "id"))
(eval:error (cs:exclude 5))]}

@section[#:tag "ref-ffi"]{Low-level API}

@defmodule[polars/ffi]

The monomorphic layer the fluent operations are built on: one binding per
operation and dtype, taking a wrapper wherever it takes a pointer and
returning the raw foreign pointer. Before 0.5 @racket[(require polars)]
exported these bindings too, and @racket[polars:+], @racket[polars:abs] and
the other aliases of the operators that shadow @racketmodname[racket/base].

@examples[#:eval ev #:hidden (require polars/ffi)]

The fluent verbs refuse a raw pointer, but @racket[dataframe] takes raw
series and returns a wrapper, so it is the way back. No binding wraps a raw
@racket[DataFrame-ptr?]: rebuild the frame from its columns, which shares
their data.

@examples[#:eval ev #:label #f
(ref (dataframe (series-new-i32 "n" '(1 2))) "n")
(eval:error (len (series-new-i32 "n" '(1 2))))
(define raw-frame (dataframe-new (list (series-new-i32 "n" '(1 2)))))
(dataframe (for/list ([name (in-list (dataframe-column-names raw-frame))])
             (dataframe-column raw-frame name)))]

@subsection[#:tag "ref-series-lowlevel"]{Series}

The generic layer is built on monomorphic, dtype-suffixed bindings that operate
directly on the foreign series. A @racket[series] wrapper
is accepted anywhere one of them expects a series (the wrapper marshals
transparently, and satisfies @racket[Series-ptr?]), but what they @emph{return}
is the raw foreign pointer, not a wrapper — so the results do not print in
Polars' format and do not answer to @racket[series?]. Prefer @racket[series]
and the generic operations above; reach for these when you need a specific
dtype or a specific typed result.

@defproc[(Series-ptr? [v any/c]) boolean?]{
  Recognises a foreign series pointer. Both raw pointers returned by the
  low-level constructors and @racket[series] wrappers satisfy it.}

@defproc[(series-drop [s Series-ptr?]) void?]{
  Releases the native series @racket[s] holds now, instead of when the
  collector finds @racket[s] unreachable. @racket[s] is a @racket[series]
  wrapper or a raw pointer, and the drop reaches every wrapper of the same
  pointer. A dropped series still answers to @racket[series?] and
  @racket[Series-ptr?], as a closed port is still a port, and prints as
  @racketresultfont{#<series: dropped>}; any later use raises
  @racket[exn:fail:contract]. Dropping it again names @racket[series-drop];
  any other use names the series, as
  @racketerror{series: series has been dropped}, since the check is made where
  the pointer crosses into Polars, not by each verb.

  A drop must not run while another thread uses the same series: the check
  is made as the call converts its arguments, so a drop between that and the
  native call frees memory the call goes on to read, which can crash Racket
  or return wrong values. Nothing guards against it; a program that shares a
  value between threads synchronises the drop with them, or leaves the
  release to the collector, which never runs it while a thread can still
  reach the value.

  @examples[#:eval ev
(define temps (series '(21.5 23.0 19.8) #:name "temp"))
(series-drop temps)
temps
(eval:error (len temps))
(eval:error (series-drop temps))]}

@deftogether[(@defproc[(series-new-i8       [name utf-8-name/c] [values list?]) Series-ptr?]
              @defproc[(series-new-i16      [name utf-8-name/c] [values list?]) Series-ptr?]
              @defproc[(series-new-i32      [name utf-8-name/c] [values list?]) Series-ptr?]
              @defproc[(series-new-i64      [name utf-8-name/c] [values list?]) Series-ptr?]
              @defproc[(series-new-u8       [name utf-8-name/c] [values list?]) Series-ptr?]
              @defproc[(series-new-u16      [name utf-8-name/c] [values list?]) Series-ptr?]
              @defproc[(series-new-u32      [name utf-8-name/c] [values list?]) Series-ptr?]
              @defproc[(series-new-u64      [name utf-8-name/c] [values list?]) Series-ptr?]
              @defproc[(series-new-f32      [name utf-8-name/c] [values list?]) Series-ptr?]
              @defproc[(series-new-f64      [name utf-8-name/c] [values list?]) Series-ptr?]
              @defproc[(series-new-bool     [name utf-8-name/c] [values list?]) Series-ptr?]
              @defproc[(series-new-str      [name utf-8-name/c] [values list?]) Series-ptr?]
              @defproc[(series-new-i8/vec   [name utf-8-name/c] [values vector?]) Series-ptr?]
              @defproc[(series-new-i16/vec  [name utf-8-name/c] [values vector?]) Series-ptr?]
              @defproc[(series-new-i32/vec  [name utf-8-name/c] [values vector?]) Series-ptr?]
              @defproc[(series-new-i64/vec  [name utf-8-name/c] [values vector?]) Series-ptr?]
              @defproc[(series-new-u8/vec   [name utf-8-name/c] [values vector?]) Series-ptr?]
              @defproc[(series-new-u16/vec  [name utf-8-name/c] [values vector?]) Series-ptr?]
              @defproc[(series-new-u32/vec  [name utf-8-name/c] [values vector?]) Series-ptr?]
              @defproc[(series-new-u64/vec  [name utf-8-name/c] [values vector?]) Series-ptr?]
              @defproc[(series-new-f32/vec  [name utf-8-name/c] [values vector?]) Series-ptr?]
              @defproc[(series-new-f64/vec  [name utf-8-name/c] [values vector?]) Series-ptr?]
              @defproc[(series-new-bool/vec [name utf-8-name/c] [values vector?]) Series-ptr?]
              @defproc[(series-new-str/vec  [name utf-8-name/c] [values vector?]) Series-ptr?])]{
  Build a series of the dtype named by the suffix from a list of values.
  @racket[polars-null] among the values produces a null entry. Unlike
  @racket[series], no coercion happens: the integer constructors want exact
  integers, the float constructors want flonums (an exact @racket[1] is
  rejected), @racket[series-new-bool] wants booleans and @racket[series-new-str]
  wants strings. Each @tt{/vec} constructor takes a vector instead of a list.

  @examples[#:eval ev
(series-sum-i32 (series-new-i32/vec "n" (vector 1 polars-null 3)))
(eval:error (series-new-i32/vec "n" '(1 3)))]}

@defproc[(series-new-null [name utf-8-name/c] [length size/c]) Series-ptr?]{
  Builds a series of @racket[length] nulls of dtype @racket['null]. It is
  what @racket[(series '())] and @racket[series] with @racket[#:dtype 'null]
  build on.

  @examples[#:eval ev #:label #f
    (display (series->string (series-new-null "nothing" 3)))]}

@deftogether[(@defproc[(series-sum-i8   [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-min-i8   [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-max-i8   [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-mean-i8  [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-sum-i16  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-min-i16  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-max-i16  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-mean-i16 [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-sum-i32  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-min-i32  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-max-i32  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-mean-i32 [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-sum-i64  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-min-i64  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-max-i64  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-mean-i64 [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-sum-u8   [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-min-u8   [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-max-u8   [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-mean-u8  [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-sum-u16  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-min-u16  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-max-u16  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-mean-u16 [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-sum-u32  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-min-u32  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-max-u32  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-mean-u32 [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-sum-u64  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-min-u64  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-max-u64  [s Series-ptr?]) (or/c exact-integer? #f)]
              @defproc[(series-mean-u64 [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-sum-f32  [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-min-f32  [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-max-f32  [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-mean-f32 [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-sum-f64  [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-min-f64  [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-max-f64  [s Series-ptr?]) (or/c flonum? #f)]
              @defproc[(series-mean-f64 [s Series-ptr?]) (or/c flonum? #f)])]{
  Typed reductions, one per dtype suffix. The series must have the dtype
  the suffix names; any other raises rather than converting, so
  @racket[(series-sum-i32 (series '(1 2)))] raises because @racket[series]
  infers @racket['int64] for those elements. Each mean is a flonum. They
  return @racket[#f] for an undefined reduction, the min, max or mean of a
  series whose entries are all null, whose sum is @racket[0]. The generic
  @racket[sum], @racket[min], @racket[max] and @racket[mean] dispatch on the
  dtype for you, return @racket[polars-null] there, and are the preferred
  surface.

  @examples[#:eval ev
(define gaps (series (list polars-null polars-null) #:dtype 'float64))
(list (series-min-f64 gaps) (series-sum-f64 gaps) (min gaps))
(list (series-max-u16 (series '(3 9 4) #:dtype 'u16))
      (series-mean-f32 (series '(1.0 2.0) #:dtype 'f32)))
(eval:error (series-sum-i32 (series '(1 2))))]}

@defproc[(series-n-unique [s Series-ptr?]) exact-nonnegative-integer?]{
  The number of distinct values in @racket[s], a null among them. The fluent
  @racket[n-unique] wraps it.

  @examples[#:eval ev #:label #f
(series-n-unique (series (list 1 2 2 polars-null)))
(eval:error (series-n-unique '(1 2 2)))]}

@deftogether[(@defproc[(series-std [s Series-ptr?] [#:ddof ddof uint8/c 1])
                       (or/c flonum? #f)]
              @defproc[(series-var [s Series-ptr?] [#:ddof ddof uint8/c 1])
                       (or/c flonum? #f)])]{
  The standard deviation and the variance of @racket[s] with @racket[ddof]
  delta degrees of freedom, or @racket[#f] where they are undefined: a series
  that is not numeric, or one with no more than @racket[ddof] values. The
  fluent @racket[std] and @racket[var] wrap them.

  @examples[#:eval ev #:label #f
(define spread (series '(1.0 2.0 3.0 4.0)))
(list (series-std spread) (series-var spread #:ddof 0) (series-std (series '("a" "b"))))
(eval:error (series-var spread #:ddof 256))]}

@defproc[(series-quantile [s Series-ptr?]
                          [quantile (real-in 0 1)]
                          [#:interpolation interpolation
                           (or/c 'nearest 'linear 'lower 'higher 'midpoint 'equiprobable)
                           'nearest])
         (or/c flonum? #f)]{
  The @racket[quantile] of @racket[s] read as Float64, between neighbouring
  values as @racket[interpolation] says, or @racket[#f] when no value is
  left. A series that does not cast to Float64, a list column say, raises.

  @examples[#:eval ev #:label #f
(define ranks (series '(1 2 3 4 5)))
(list (series-quantile ranks 0.3) (series-quantile ranks 0.3 #:interpolation 'linear))
(eval:error (series-quantile ranks 0.3 #:interpolation 'cubic))
(define grouped
  (~> (dataframe [g '(1 1 2)] [v '(3.0 4.0 5.0)])
      (group-by "g")
      (agg (col "v"))
      (ref "v")))
(eval:error (series-quantile grouped 0.5))]}

@defproc[(series-cast [s Series-ptr?]
                      [dtype (or/c dtype-spec? decimal-spec/c 'binary 'duration)])
         Series-ptr?]{
  Returns a copy of @racket[s] converted to @racket[dtype], given as a canonical
  dtype symbol (@racket['int8] through @racket['int64], @racket['uint8] through
  @racket['uint64], @racket['float32], @racket['float64], @racket['boolean],
  @racket['string], @racket['binary], @racket['date], @racket['time],
  @racket['datetime], @racket['duration], @racket['null],
  @racket['categorical]) or the short spelling of one (@racket['i8] through
  @racket['u64], @racket['f32], @racket['f64], @racket['bool],
  @racket['str]), as @racket['(enum cat ...)] with distinct symbols
  for the categories, or, for the two
  temporal dtypes with a time unit, as a list —
  @racket['(datetime milliseconds)], @racket['(duration nanoseconds)] — where
  the unit is one of @racket['nanoseconds], @racket['microseconds] or
  @racket['milliseconds]. Bare @racket['datetime] and @racket['duration]
  default to microseconds. A zoned datetime is
  @racket['(datetime unit "Zone/Name")], with an explicit unit, whose zone
  is a @racket[time-zone-name/c]. @racket['(decimal precision scale)] and a
  @tech{nested dtype} are taken as @racket[cast] takes them. Any other @racket[dtype] is a contract
  violation. Raises an error when Polars cannot perform the cast, as for a
  zone it does not know. The fluent @racket[cast] wraps this for the
  generic layer.

  @examples[#:eval ev #:label #f
(define readings (series '(1.5 1.7 2.2)))
(series-n-unique (series-cast readings 'i64))
(eval:error (series-cast readings '(duration milliseconds "UTC")))]}

@defproc[(series-sort [s Series-ptr?]
                      [#:descending descending boolean? #f]
                      [#:nulls-last nulls-last boolean? #f])
         Series-ptr?]{
  Returns a sorted copy of @racket[s]; the fluent @racket[sort] on a series
  wraps it.}

@subsection[#:tag "ref-dataframe-lowlevel"]{DataFrames}

The generic layer is built on a set of monomorphic @tt{dataframe-*}
bindings that operate directly on the foreign dataframe. They accept the
@racket[dataframe] wrapper (it marshals transparently); the generic
operations are the preferred surface.

@deftogether[(@defproc[(dataframe-new [columns (listof Series-ptr?)]) DataFrame-ptr?]
              @defproc[(dataframe-shape [d DataFrame-ptr?])
                       (values exact-nonnegative-integer? exact-nonnegative-integer?)]
              @defproc[(dataframe-height [d DataFrame-ptr?]) exact-nonnegative-integer?]
              @defproc[(dataframe-width [d DataFrame-ptr?]) exact-nonnegative-integer?]
              @defproc[(dataframe-column [d DataFrame-ptr?] [name utf-8-name/c]) Series-ptr?]
              @defproc[(dataframe-column-name [d DataFrame-ptr?] [i size/c])
                       (or/c string? #f)]
              @defproc[(dataframe-column-names [d DataFrame-ptr?]) (listof string?)]
              @defproc[(dataframe-select [d DataFrame-ptr?] [names (listof utf-8-name/c)])
                       DataFrame-ptr?]
              @defproc[(display-dataframe [d DataFrame-ptr?]
                                          [out output-port? (current-output-port)]) void?]
              @defproc[(dataframe->string [d DataFrame-ptr?]) string?])]{
  The low-level dataframe operations underlying @racket[dataframe], @racket[shape],
  @racket[height], @racket[width], @racket[ref], @racket[column-name], and
  @racket[column-names]. @racket[display-dataframe] prints the Polars table to
  @racket[out] and @racket[dataframe->string] returns it; since a
  @racket[dataframe] now prints itself, prefer plain @racket[display].
  @racket[dataframe-column] raises an error naming the column when @racket[d]
  has none, and @racket[dataframe-column-name] returns @racket[#f] for an
  index past the last column. @racket[display-dataframe] and
  @racket[dataframe->string] raise with Polars' reason when Polars cannot
  print the table, where the dataframe itself prints as a placeholder.

  @examples[#:eval ev
(define scores (dataframe [score '(10 25 18) #:dtype 'i32]))
(series-sum-i32 (dataframe-column scores "score"))
(list (dataframe-column-name scores 0) (dataframe-column-name scores 1))
(eval:error (dataframe-column scores "points"))
(dataframe far-date)
(eval:error (display-dataframe (dataframe far-date)))
(eval:error (dataframe->string (dataframe far-date)))]}

@defproc[(DataFrame-ptr? [v any/c]) boolean?]{
  Recognises a foreign dataframe pointer. Both raw pointers returned by the
  low-level operations and @racket[dataframe] wrappers satisfy it.}

@defproc[(dataframe-drop [d DataFrame-ptr?]) void?]{
  Releases the native frame @racket[d] holds now, as @racket[series-drop]
  releases a series. A dropped frame still answers to @racket[dataframe?]
  and @racket[DataFrame-ptr?] and prints as
  @racketresultfont{#<dataframe: dropped>}, and any later use raises
  @racket[exn:fail:contract]: dropping it again names
  @racket[dataframe-drop], and any other use names the frame, as
  @racketerror{dataframe: dataframe has been dropped}. As for a series, a
  drop must not run while another thread uses the same frame.

  @examples[#:eval ev
(define readings (dataframe [v '(3 1 2)]))
(dataframe-drop readings)
readings
(eval:error (height readings))
(eval:error (dataframe-drop readings))]}

@defproc[(dataframe-vstack [top DataFrame-ptr?] [bottom DataFrame-ptr?]) DataFrame-ptr?]{
  Stacks the rows of @racket[bottom] beneath those of @racket[top], which must
  have the same columns in the same order, and returns the combined frame
  (Polars' @tt{vstack}). The fluent @racket[vstack] is the wrapper-returning
  equivalent.}

@defproc[(dataframe-sort [d DataFrame-ptr?]
                         [names (non-empty-listof string?)]
                         [#:descending descending (or/c boolean? (listof boolean?)) #f]
                         [#:nulls-last nulls-last (or/c boolean? (listof boolean?)) #f]
                         [#:maintain-order maintain-order boolean? #f])
         DataFrame-ptr?]{
  Returns @racket[d] sorted by the columns @racket[names]; the fluent
  @racket[sort] on a dataframe wraps it, and its entry describes the keywords.
  A column absent from @racket[d] raises @racket[exn:fail].}

@subsection[#:tag "ref-reading-writing"]{Reading & writing}

@deftogether[(@defproc/arguments[parquet-read-arguments
                                 (dataframe-read-parquet [path path-string?] DataFrame-ptr?)]
              @defproc/arguments[parquet-scan-arguments
                                 (lazyframe-scan-parquet [path path-string?] LazyFrame-ptr?)]
              @defproc/arguments[parquet-write-arguments
                                 (dataframe-write-parquet [frame DataFrame-ptr?]
                                                          [path path-string?]
                                                          void?)])]{
  The raw-pointer reader, scan and writer under @racket[read-parquet],
  @racket[scan-parquet] and @racket[write-parquet], with the same keywords
  and checks.

  @examples[#:eval ev
(dataframe-height (dataframe-read-parquet "flights.parquet" #:n-rows 5))
(dataframe-width (lazyframe-collect (lazyframe-scan-parquet "produce.parquet")))
(dataframe-write-parquet (dataframe-read-parquet "produce.parquet")
                         (build-path parquet-dir "raw.parquet")
                         #:compression 'snappy)
(dataframe-height (dataframe-read-parquet (build-path parquet-dir "raw.parquet")))
(eval:error (dataframe-read-parquet "produce.parquet" #:columns '(3)))
(eval:error (lazyframe-scan-parquet "produce.parquet" #:missing-columns 'ignore))
(eval:error (dataframe-write-parquet (dataframe-read-parquet "produce.parquet")
                                     (build-path parquet-dir "raw.parquet")
                                     #:compression 'lzo))]

  @examples[#:eval ev #:hidden
(delete-directory/files parquet-dir)]}

@deftogether[(@defproc/arguments[csv-read-arguments (dataframe-read-csv [path path-string?] DataFrame-ptr?)]
              @defproc/arguments[csv-scan-arguments (lazyframe-scan-csv [path path-string?] LazyFrame-ptr?)]
              @defproc/arguments[csv-write-arguments
                                 (dataframe-write-csv [frame DataFrame-ptr?] [path path-string?] void?)])]{
  The raw-pointer reader, scan and writer under @racket[read-csv],
  @racket[scan-csv] and @racket[write-csv], with the same keywords and
  checks; a failure names these.

  @examples[#:eval ev
(dataframe-height (dataframe-read-csv "flights.tsv" #:separator #\tab #:null-values "NA"))
(dataframe-height (lazyframe-collect (lazyframe-scan-csv "parts/*.csv")))
(eval:error (dataframe-read-csv "parts/part-1.csv" #:columns '("origin" "gate")))
(eval:error (dataframe-write-csv (dataframe-read-csv "parts/part-1.csv")
                                 "/no/such/dir/out.csv" #:separator #\;))]}

@deftogether[(@defproc/arguments[json-arguments (dataframe-read-json [path path-string?] DataFrame-ptr?)]
              @defproc[(dataframe-write-json [d DataFrame-ptr?] [path path-string?]) void?])]{
  The raw-pointer JSON-array reader and writer under @racket[read-json] and
  @racket[write-json], with the same keywords and checks.

  @examples[#:eval ev
(dataframe-width (dataframe-read-json "stations.json" #:schema '(("station" . str))))
(eval:error (dataframe-read-json "stations.json" #:infer-schema-length 0))]}

@deftogether[(@defproc/arguments[ndjson-arguments (dataframe-read-json-lines [path path-string?] DataFrame-ptr?)]
              @defproc/arguments[ndjson-arguments (lazyframe-scan-json-lines [path path-string?] LazyFrame-ptr?)]
              @defproc/arguments[ndjson-writer-arguments (dataframe-write-json-lines [d DataFrame-ptr?] [path path-string?] void?)])]{
  The raw-pointer NDJSON reader, scan and writer under @racket[read-ndjson],
  @racket[scan-ndjson] and @racket[write-ndjson], with the same keywords and
  checks.

  @examples[#:eval ev
(dataframe-height (dataframe-read-json-lines "stations.ndjson" #:n-rows 3))
(dataframe-width (lazyframe-collect (lazyframe-scan-json-lines "stations.ndjson"
                                                               #:infer-schema-length 2)))
(eval:error (dataframe-read-json-lines "stations.ndjson" #:schema '(("reading" . i8))))]}

@subsection[#:tag "ref-lazy-lowlevel"]{Lazy frames}

The low-level @tech{lazyframe} surface mirrors the eager @tt{dataframe-*}
bindings and, like them, returns raw foreign pointers; the fluent
@racket[lazy] and @racket[collect] are the wrapper-returning equivalents.

@defproc[(LazyFrame-ptr? [v any/c]) boolean?]{
  Recognises a foreign lazyframe pointer, raw or wrapped by the fluent
  @racket[lazy].}

@defproc[(lazyframe-drop [lf LazyFrame-ptr?]) void?]{
  Releases the native plan @racket[lf] holds now, as @racket[series-drop]
  releases a series. A dropped plan still answers to @racket[lazyframe?]
  and @racket[LazyFrame-ptr?] and prints as
  @racketresultfont{#<lazyframe: dropped>}, and any later use raises
  @racket[exn:fail:contract]: dropping it again names
  @racket[lazyframe-drop], and any other use names the plan, as
  @racketerror{lazyframe: lazyframe has been dropped}. As for a series, a
  drop must not run while another thread uses the same plan.

  @examples[#:eval ev
(define query (lazy (dataframe [v '(3 1 2)])))
(lazyframe-drop query)
query
(eval:error (collect query))
(eval:error (lazyframe-drop query))]}

@deftogether[(@defproc[(dataframe-lazy [df DataFrame-ptr?]) LazyFrame-ptr?]
              @defproc[(lazyframe-collect [lf LazyFrame-ptr?]) DataFrame-ptr?])]{
  @racket[dataframe-lazy] starts a plan from an in-memory frame
  (@tt{df.lazy()}); @racket[lazyframe-collect] executes a plan and returns the
  resulting frame (@tt{lf.collect()}).}

@defproc[(lazyframe-explain [lf LazyFrame-ptr?]
                            [#:optimized optimized boolean? #t]
                            [#:format format (or/c 'plain 'tree) 'plain])
         string?]{
  The plan under @racket[explain], which wraps it.

  @examples[#:eval ev
(displayln (lazyframe-explain (dataframe-lazy (dataframe-read-parquet "produce.parquet"))))
(eval:error (lazyframe-explain
             (lazyframe-select (dataframe-lazy (dataframe-read-parquet "produce.parquet"))
                               (list (col "colour")))))]}

@deftogether[(@defproc[(lazyframe-select       [lf LazyFrame-ptr?] [exprs (listof Expr-ptr?)]) LazyFrame-ptr?]
              @defproc[(lazyframe-with-columns [lf LazyFrame-ptr?] [exprs (listof Expr-ptr?)]) LazyFrame-ptr?]
              @defproc[(lazyframe-filter       [lf LazyFrame-ptr?] [predicate Expr-ptr?]) LazyFrame-ptr?]
              @defproc[(lazyframe-group-by-agg [lf LazyFrame-ptr?]
                                               [keys (listof (or/c string? Expr-ptr?))]
                                               [aggs (listof Expr-ptr?)]) LazyFrame-ptr?])]{
  The lazy forms of the @secref["ref-expr-contexts"]. Each appends a step to
  the plan and returns the extended plan; nothing runs until
  @racket[lazyframe-collect].}

@defproc[(lazyframe-sort [lf LazyFrame-ptr?]
                         [names (non-empty-listof string?)]
                         [#:descending descending (or/c boolean? (listof boolean?)) #f]
                         [#:nulls-last nulls-last (or/c boolean? (listof boolean?)) #f]
                         [#:maintain-order maintain-order boolean? #f])
         LazyFrame-ptr?]{
  Appends a sort by the columns @racket[names] to the plan. An absent column is reported at
  @racket[lazyframe-collect].}

@defproc[(lazyframe-join [left LazyFrame-ptr?]
                         [right LazyFrame-ptr?]
                         [#:on on (or/c #f (non-empty-listof utf-8-name/c)) #f]
                         [#:left-on left-on (or/c #f (non-empty-listof utf-8-name/c)) #f]
                         [#:right-on right-on (or/c #f (non-empty-listof utf-8-name/c)) #f]
                         [#:how how (or/c 'inner 'left 'outer 'full 'cross 'semi 'anti) 'inner])
         LazyFrame-ptr?]{
  Joins two plans. Give the key columns either as one list with @racket[#:on],
  when they have the same names on both sides, or as parallel
  @racket[#:left-on] and @racket[#:right-on] lists of @racket[utf-8-name/c]
  names. @racket[#:how] selects the join kind; @racket['outer] and
  @racket['full] are synonyms, and a @racket['cross] join takes no keys.
  Omitting the keys for any other kind is an error. Collect the result with
  @racket[lazyframe-collect]:

  @racketblock[
  (lazyframe-collect
   (lazyframe-join (dataframe-lazy users) (dataframe-lazy orders)
                   #:on '("uid") #:how 'inner))
  ]}

@subsection[#:tag "ref-expressions"]{Expressions}

The monomorphic @tt{expr-*} layer that the operators in
@secref["ref-fluent"] are built from. You rarely need these names directly:
@racket[expr-gt] underlies @racket[>], @racket[expr-add] underlies
@racket[+], @racket[expr-sum] underlies the expression arm of @racket[sum].
Reach for them when a generic name is shadowed in your module, or when you
want to be explicit that an expression --- rather than a number --- is being
built.

@defproc[(expr-alias [e Expr-ptr?] [name utf-8-name/c]) Expr-ptr?]{
  Names the column an expression produces, matching @tt{.alias}. The generic
  spelling is @racket[alias], which is the one to reach for:
  @racket[(alias (sum (col "value")) "total")].}

@defproc[(expr-col [name utf-8-name/c]) Expr-ptr?]{
  The column reference @racket[col] is built on: @racket[name] is taken
  literally, except that a name of the form @tt{^...$} is a regex
  projection, which is how the regexp arm of @racket[col] is spelled.

  @examples[#:eval ev
(expr-col "weight")
(expr-col "^.*ght$")]}

@deftogether[(@defproc[(expr-all) Expr-ptr?]
              @defproc[(expr-exclude [e multi-column-expr?]
                                     [names (non-empty-listof (or/c string? regexp?))])
                       Expr-ptr?]
              @defproc[(expr-dtype-col [dtype dtype-spec?]) Expr-ptr?])]{
  The selector leaves under @racket[all], @racket[exclude] and the dtype arm
  of @racket[col]: @tt{pl.all()}, @tt{.exclude(...)} and
  @tt{pl.col(pl.Float64)}. @racket[expr-exclude] takes its names as one
  list where the generic @racket[exclude] is variadic. A regexp
  @racket[col] needs no entry point of its own: it is @racket[expr-col]
  with the pattern rendered in Polars' @tt{^...$} form.
  @racket[expr-dtype-col] takes a @tech{nested dtype} as @racket[col]
  does.

  @examples[#:eval ev
(expr-all)
(expr-exclude (expr-all) (list "id" #rx"^w"))
(expr-dtype-col 'f64)
(select people (expr-exclude (expr-dtype-col 'float64) (list "height")))]}

@deftogether[(@defproc[(expr-meta-output-name [e Expr-ptr?]) string?]
              @defproc[(expr-meta-root-names [e Expr-ptr?]) (listof string?)]
              @defproc[(expr-meta-eq? [a Expr-ptr?] [b Expr-ptr?]) boolean?])]{
  The expression-only forms of @racket[meta-output-name],
  @racket[meta-root-names] and @racket[meta-eq?], which are the ones to
  write: they also accept a column name.

  @examples[#:eval ev
(~> (col "a") (expr-alias "b") expr-meta-output-name)
(~> (col "a") (expr-add (col "b")) expr-meta-root-names)
(expr-meta-eq? (col "a") (expr-col "a"))]}

@defproc[(expr-over [e Expr-ptr?] [keys (listof (or/c string? Expr-ptr?))]) Expr-ptr?]{
  The window expression @racket[over] is built on (@tt{Expr.over}), taking
  its keys as one list where @racket[over] is variadic.

  @examples[#:eval ev
(~> (col "v") expr-sum (expr-over (list "k" (col "h"))))
(~> khv (with-columns (~> (col "v") expr-sum (expr-over (list "k")) (expr-alias "total"))))]}

@deftogether[(@defproc[(expr-add [a any/c] [b any/c]) Expr-ptr?]
              @defproc[(expr-sub [a any/c] [b any/c]) Expr-ptr?]
              @defproc[(expr-mul [a any/c] [b any/c]) Expr-ptr?]
              @defproc[(expr-div [a any/c] [b any/c]) Expr-ptr?]
              @defproc[(expr-mod [a any/c] [b any/c]) Expr-ptr?])]{
  Element-wise arithmetic. At least one operand is normally an expression;
  the other may be a scalar, which is lifted with @racket[lit]. The generic
  @racket[+], @racket[-], @racket[*] and @racket[/] dispatch to these when
  given an expression and are the preferred surface, so write
  @racket[(* (col "value") 2)] --- which reads like @tt{col("value") * 2} ---
  rather than calling @racket[expr-mul] directly.}

@defproc[(expr-neg [e Expr-ptr?]) Expr-ptr?]{
  Negates a numeric expression (@tt{-e}); one-argument @racket[-] dispatches
  to it.

  @examples[#:eval ev #:label #f
(~> (dataframe [x '(1 -2 3)])
    (select (expr-neg (col "x"))))]}

@deftogether[(@defproc[(expr-gt [a any/c] [b any/c]) Expr-ptr?]
              @defproc[(expr-lt [a any/c] [b any/c]) Expr-ptr?]
              @defproc[(expr-ge [a any/c] [b any/c]) Expr-ptr?]
              @defproc[(expr-le [a any/c] [b any/c]) Expr-ptr?]
              @defproc[(expr-eq [a any/c] [b any/c]) Expr-ptr?]
              @defproc[(expr-ne [a any/c] [b any/c]) Expr-ptr?])]{
  Element-wise comparisons producing a boolean expression; scalars are lifted
  with @racket[lit]. The generic @racket[>], @racket[<], @racket[>=],
  @racket[<=], @racket[=] and @racket[!=] dispatch to these when given an
  expression and are the preferred surface: write
  @racket[(> (col "value") 15)] for @tt{col("value") > 15}.}

@deftogether[(@defproc[(expr-and [a any/c] [b any/c]) Expr-ptr?]
              @defproc[(expr-or  [a any/c] [b any/c]) Expr-ptr?]
              @defproc[(expr-xor [a any/c] [b any/c]) Expr-ptr?]
              @defproc[(expr-not [e Expr-ptr?]) Expr-ptr?])]{
  Element-wise boolean logic over boolean expressions, for combining
  predicates. The generic @racket[and], @racket[or], @racket[xor] and
  @racket[not] dispatch to these when given an expression and are the preferred
  surface: @racket[(and (> (col "value") 15) (< (col "cost") 3.0))].}

@deftogether[(@defproc[(expr-sum      [e Expr-ptr?]) Expr-ptr?]
              @defproc[(expr-mean     [e Expr-ptr?]) Expr-ptr?]
              @defproc[(expr-min      [e Expr-ptr?]) Expr-ptr?]
              @defproc[(expr-max      [e Expr-ptr?]) Expr-ptr?]
              @defproc[(expr-median   [e Expr-ptr?]) Expr-ptr?]
              @defproc[(expr-count    [e Expr-ptr?]) Expr-ptr?]
              @defproc[(expr-n-unique [e Expr-ptr?]) Expr-ptr?]
              @defproc[(expr-first    [e Expr-ptr?]) Expr-ptr?]
              @defproc[(expr-last     [e Expr-ptr?]) Expr-ptr?]
              @defproc[(expr-std [e Expr-ptr?] [#:ddof ddof uint8/c 1]) Expr-ptr?]
              @defproc[(expr-var [e Expr-ptr?] [#:ddof ddof uint8/c 1]) Expr-ptr?])]{
  Aggregations. Each reduces the column @racket[e] evaluates to — over the
  whole frame in a @emph{select}, or per group inside @emph{group_by/agg}.
  @racket[expr-count] counts the non-null entries, as Polars' @tt{.count()}
  does. @racket[expr-std] and @racket[expr-var] take a @racket[#:ddof]
  degrees-of-freedom adjustment, defaulting to 1; Polars holds it in a byte,
  so a value past 255 is a contract error. The generic @racket[sum],
  @racket[mean], @racket[min], @racket[max], @racket[median], @racket[count],
  @racket[n-unique], @racket[first], @racket[last], @racket[std] and
  @racket[var] dispatch to these when given an expression or a column name.

  @examples[#:eval ev
(~> (dataframe [v '(2.0 4.0 4.0 6.0)])
    (select (expr-alias (expr-std (col "v") #:ddof 0) "s")))
(eval:error (expr-std (col "v") #:ddof 256))]}

@deftogether[(@defproc[(expr-sort [e Expr-ptr?]
                                  [#:descending descending boolean? #f]
                                  [#:nulls-last nulls-last boolean? #f])
                       Expr-ptr?]
              @defproc[(expr-sort-by [e Expr-ptr?]
                                     [#:by by (or/c string? Expr-ptr?
                                                    (non-empty-listof (or/c string? Expr-ptr?)))]
                                     [#:descending descending (or/c boolean? (listof boolean?)) #f]
                                     [#:nulls-last nulls-last (or/c boolean? (listof boolean?)) #f]
                                     [#:maintain-order maintain-order boolean? #f])
                       Expr-ptr?])]{
  The expression-only forms under @racket[sort] on an expression and
  @racket[sort-by]. Write those instead: they also accept a column name.}

@subsubsection[#:tag "ref-expr-contexts"]{Eager expression contexts}

These run expressions against a @tech{dataframe} and return a new frame in one
step. Each is the eager convenience over the corresponding lazy operation in
@secref["ref-lazy"]: it converts with @racket[dataframe-lazy], applies the
operation, and @racket[lazyframe-collect]s. Like the rest of the low-level
layer they accept a @racket[dataframe] wrapper but return a raw
@racket[DataFrame-ptr?]; the fluent @racket[select], @racket[with-columns],
@racket[filter] and @racket[group-by]/@racket[agg] are the wrapper-returning
equivalents.

@deftogether[(@defproc[(dataframe-select-exprs [df DataFrame-ptr?] [exprs (listof Expr-ptr?)]) DataFrame-ptr?]
              @defproc[(dataframe-with-columns [df DataFrame-ptr?] [exprs (listof Expr-ptr?)]) DataFrame-ptr?]
              @defproc[(dataframe-filter-expr  [df DataFrame-ptr?] [predicate Expr-ptr?]) DataFrame-ptr?])]{
  @racket[dataframe-select-exprs] evaluates @racket[exprs] and returns a frame
  containing only the resulting columns (@tt{df.select(...)}).
  @racket[dataframe-with-columns] evaluates them and adds (or replaces) the
  resulting columns alongside the existing ones (@tt{df.with_columns(...)}).
  @racket[dataframe-filter-expr] keeps the rows for which the boolean
  @racket[predicate] holds (@tt{df.filter(...)}).}

@defproc[(dataframe-group-by-agg [df DataFrame-ptr?]
                                 [keys (listof (or/c string? Expr-ptr?))]
                                 [aggs (listof Expr-ptr?)])
         DataFrame-ptr?]{
  Groups @racket[df] by @racket[keys] — column names, or expressions — and
  evaluates each aggregation in @racket[aggs] once per group, returning a frame
  with one row per group (@tt{df.group_by(...).agg(...)}). The row order of the
  result is not guaranteed.}


@(close-eval ev)
