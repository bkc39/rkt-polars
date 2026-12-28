#lang scribble/manual
@(require "../utils.rkt")

@(define ev (make-polars-eval))

@title[#:tag "expressions" #:style 'toc]{Expressions}

@see-reference["ref-fluent"]{@racket[col], @racket[all], @racket[exclude] and @racket[over],
and @secref["ref-selectors"] for the selectors}

@local-table-of-contents[]

@section[#:tag "expressions-expansion"]{Expression expansion}

One expression can stand for several columns; it expands to one expression
per matched column when a context runs it. The stock prices below are
upstream's.

@examples[#:eval ev #:label #f
(define df
  (dataframe
   [ticker '("AAPL" "NVDA" "MSFT" "GOOG" "AMZN")]
   [company_name '("Apple" "NVIDIA" "Microsoft" "Alphabet (Google)" "Amazon")]
   [price '(229.9 138.93 420.56 166.41 188.4)]
   [day_high '(231.31 139.6 424.04 167.62 189.83)]
   [day_low '(228.6 136.3 417.52 164.78 188.44)]
   [year_high '(237.23 140.76 468.35 193.31 201.2)]
   [year_low '(164.08 39.23 324.39 121.46 118.35)]))
df
]

@subsection[#:tag "expressions-col"]{Function col}

@subsubsection[#:tag "expressions-col-names"]{Explicit expansion by column name}

@racket[col] of several names is the same expression over each.

@examples[#:eval ev #:label #f
(define eur-usd-rate 1.09)
(~> df
    (with-columns (~> (col "price" "day_high" "day_low" "year_high" "year_low")
                      (/ eur-usd-rate)
                      (round #:decimals 2))))
]

@subsubsection[#:tag "expressions-col-dtype"]{Expansion by data type}

A dtype selects every column of that dtype; @racket['f64] and
@racket['float64] are the same selector.

@examples[#:eval ev #:label #f
(~> df (with-columns (~> (col 'float64) (/ eur-usd-rate) (round #:decimals 2))))
]

@racket[col] takes several dtypes, and one no column has matches nothing.

@examples[#:eval ev #:label #f
(~> df
    (with-columns (~> (col 'float32 'float64) (/ eur-usd-rate) (round #:decimals 2))))
]

@subsubsection[#:tag "expressions-col-pattern"]{Expansion by pattern matching}

A string of the form @tt{^...$} is a Polars regex, as in Python.

@examples[#:eval ev #:label #f
(select df (col "ticker" "^.*_high$" "^.*_low$"))
]

A Racket regexp is also accepted, and keeps its Racket meaning: it selects
exactly the names @racket[regexp-match?] accepts, so it is unanchored unless
it says otherwise.

@examples[#:eval ev #:label #f
(select df "ticker" (col #rx"_(high|low)$"))
(select df (col #px"^\\w+_high$"))
]

Polars' engine has no lookaround or backreferences, so @racket[col] rejects
such a regexp. Match the names in Racket instead.

@examples[#:eval ev #:label #f
(define not-day #px"^(?!day_).*_(high|low)$")
(eval:error (select df (col not-day)))
(select df (filter (lambda (name) (regexp-match? not-day name))
                   (column-names df)))
]

@subsubsection[#:tag "expressions-col-mixed"]{Arguments cannot be of mixed types}

@racket[col] takes names and patterns or dtypes, not both. Write separate
expressions, or use a selector.

@examples[#:eval ev #:label #f
(eval:error (select df (col "ticker" 'float64)))
(select df "ticker" (col 'float64))
]

@subsection[#:tag "expressions-all"]{Selecting all columns}

@examples[#:eval ev #:label #f
(select df (all))
]

API gap: no @tt{DataFrame.equals}.

@subsection[#:tag "expressions-exclude"]{Excluding columns}

@racket[exclude] takes what @racket[col] takes, and applies to any
multi-column expression.

@examples[#:eval ev #:label #f
(select df (exclude (all) "^day_.*$"))
(select df (~> (col 'float64) (exclude #rx"^day_")))
(select df (exclude (all) 'float64))
]

@subsection[#:tag "expressions-renaming"]{Column renaming}

An expanded expression keeps each matched column's name, so two
expressions over the same column collide.

@examples[#:eval ev #:label #f
(define gbp-usd-rate 1.31)
(eval:error (select df
                    (/ (col "price") gbp-usd-rate)
                    (/ (col "price") eur-usd-rate)))
]

@subsubsection[#:tag "expressions-alias"]{Renaming a single column with alias}

@examples[#:eval ev #:label #f
(select df
        (~> (col "price") (/ gbp-usd-rate) (alias "price (GBP)"))
        (~> (col "price") (/ eur-usd-rate) (alias "price (EUR)")))
]

@subsubsection[#:tag "expressions-prefix-suffix"]{Prefixing and suffixing column names}

API gap: no @tt{name.prefix} / @tt{name.suffix} (#51). Alias each column,
taking the names from the frame.

@examples[#:eval ev #:label #f
(select df
        (for/list ([name (column-names df)]
                   #:when (regexp-match? #rx"^year_" name))
          (~> (col name) (/ eur-usd-rate) (alias (string-append "in_eur_" name))))
        (for/list ([name '("day_high" "day_low")])
          (~> (col name) (/ gbp-usd-rate) (alias (string-append name "_gbp")))))
]

@subsubsection[#:tag "expressions-name-map"]{Dynamic name replacement}

API gap: no @tt{name.map}; the same loop applies any Racket function to the
names.

@examples[#:eval ev #:label #f
(select df (for/list ([name (column-names df)])
             (alias (col name) (string-upcase name))))
]

@subsection[#:tag "expressions-generating"]{Programmatically generating expressions}

Build the expressions first, then hand them to one context.

@examples[#:eval ev #:label #f
(define (amplitude-expressions time-periods)
  (for/list ([tp (in-list time-periods)])
    (~> (col (string-append tp "_high"))
        (- (col (string-append tp "_low")))
        (alias (string-append tp "_amplitude")))))
(~> df (with-columns (amplitude-expressions '("day" "year"))))
]

@subsection[#:tag "expressions-selectors"]{More flexible column selections}

@racketmodname[polars/selectors] is Python's @tt{polars.selectors}: functions
that pick columns by dtype, name or position, and combine as sets.

@racketblock[
(require (prefix-in cs: polars/selectors))
]

The union of the strings and the names that end with @racket["_high"]:

@examples[#:eval ev #:label #f
(select df (or (cs:string) (cs:ends-with "_high")))
]

@subsubsection[#:tag "expressions-set-operations"]{Combining selectors with set operations}

@tabular[#:sep @hspace[2]
         #:row-properties '(bottom-border ())
         (list (list @bold{Operation} @bold{Racket} @bold{Python})
               (list "Union" @racket[(or _a _b)] @tt{A | B})
               (list "Intersection" @racket[(and _a _b)] @tt{A & B})
               (list "Difference" @racket[(- _a _b)] @tt{A - B})
               (list "Symmetric difference" @racket[(xor _a _b)] @tt{A ^ B})
               (list "Complement" @racket[(not _a)] @tt{~A}))]

@examples[#:eval ev #:label #f
(select df (- (cs:contains "_") (cs:string)))
]

@subsubsection[#:tag "expressions-operator-ambiguity"]{Resolving operator ambiguity}

Between selectors @racket[not] and its kin mean sets, so @racket[not] of
@racket[cs:starts-with] picks the other columns. Python calls
@tt{.as_expr()} to negate the values instead; here @racket[col] does, as it
is never a selector.

@examples[#:eval ev #:label #f
(define people
  (dataframe [name '("Anna" "Bob")]
             [has_partner '(#t #f)]
             [has_kids '(#f #f)]
             [has_tattoos '(#t #f)]
             [is_alive '(#t #t)]))
(select people (not (cs:starts-with "has_")))
(select people (not (col #rx"^has_")))
]

@subsubsection[#:tag "expressions-debugging-selectors"]{Debugging selectors}

@racket[cs:selector?] tells a selector from another expression, and
@racket[cs:expand-selector] lists what one picks.

@examples[#:eval ev #:label #f
(list (cs:selector? (not (cs:starts-with "has_")))
      (cs:selector? (not (col #rx"^has_"))))
(cs:expand-selector people (cs:starts-with "has_"))
(- (cs:boolean) (cs:starts-with "has_"))
]

@racket[meta-root-names] and @racket[meta-output-name] read the plan
without a frame: a named expression reports its inputs and output, and a
selector, by regexp or by dtype, nothing.

@examples[#:eval ev #:label #f
(for/list ([e (amplitude-expressions '("day" "year"))])
  (list (meta-output-name e) (meta-root-names e)))
(meta-root-names (col #rx"^has_"))
(eval:error (meta-output-name (col #rx"^has_")))
(meta-root-names (col 'bool))
(eval:error (meta-output-name (col 'bool)))
]

@section[#:tag "expressions-lists"]{Lists and arrays}

A List column holds a list per row, every element of one data type, of any
length. An Array column holds containers of one fixed shape.

@subsection[#:tag "lists-dtype"]{The data type List}

@examples[#:eval ev #:label #f
(dataframe
 [names '(("Anne" "Averill" "Adams")
          ("Brandon" "Brooke" "Borden" "Branson")
          ("Camila" "Campbell")
          ("Dennis" "Doyle"))]
 [children_ages '((5 7) () () (8 11 18))]
 [medical_appointments (list '() '() '() (list (datetime 2022 5 22 16 30)))])
]

@subsection[#:tag "arrays-dtype"]{The data type Array}

An Array has a fixed shape, which its data type gives; a cell is a vector,
nested for more dimensions.

@examples[#:eval ev #:label #f
(dataframe
 [bit_flags '(#(#t #t #t #t #f) #(#f #t #t #t #t)) #:dtype '(array bool 5)]
 [tic_tac_toe '(#(#(" " "x" "o") #(" " "x" " ") #("o" "x" " "))
                #(#("o" "x" "x") #(" " "o" "x") #(" " " " "o")))
              #:dtype '(array (array str 3) 3)])
]

@subsection[#:tag "lists-or-arrays"]{When to use each}

Prefer an Array: it takes less memory and computes faster. Use a List when
the values have no fixed shape, or for a function only the @tt{list}
namespace has.

@subsection[#:tag "lists-creating"]{Programmatically creating lists}

Weather stations record a temperature, or an error code when a reading
fails. @racket[str-split] turns each string of readings into a list.

@examples[#:eval ev #:label #f
(define weather-text
  (dataframe
   [station (for/list ([i (in-range 1 6)]) (format "Station ~a" i))]
   [temperatures '("20 5 5 E1 7 13 19 9 6 20"
                   "18 8 16 11 23 E2 8 E2 E2 E2 90 70 40"
                   "19 24 E9 16 6 12 10 22"
                   "E2 E0 15 7 8 10 E1 24 17 13 6"
                   "14 8 E0 16 22 24 E1")]))
weather-text
(define weather (with-columns weather-text (str-split "temperatures" " ")))
weather
(explode weather "temperatures" #:empty-as-null #f)
]

@subsection[#:tag "lists-operating"]{Operating on lists}

@racket[list-head], @racket[list-tail] and @racket[list-slice] slice each
list.

@examples[#:eval ev #:label #f
(with-columns weather
  (~> "temperatures" (list-head 3) (alias "head"))
  (~> "temperatures" (list-tail 3) (alias "tail"))
  (~> "temperatures" (list-slice -3 2) (alias "two_next_to_last")))
]

@subsection[#:tag "lists-element-wise"]{Element-wise computation within lists}

@racket[list-eval] runs an expression on each list, with @racket[element]
standing for its elements. @racket[cast] turns an unconvertible value into
null, as @tt{strict=False} does, so counting the nulls counts the errors.

@examples[#:eval ev #:label #f
(define result
  (with-columns weather
    (~> "temperatures"
        (list-eval (is-null (cast (element) 'i64)))
        list-sum
        (alias "errors"))))
result
]

A regular expression finds the same errors. API gap: no
@tt{DataFrame.equals}; compare the columns.

@examples[#:eval ev #:label #f
(define result2
  (with-columns weather
    (~> "temperatures"
        (list-eval (str-contains (element) "(?i)[a-z]"))
        list-sum
        (alias "errors"))))
(equal? (series->list (ref result "errors")) (series->list (ref result2 "errors")))
]

@subsection[#:tag "lists-aggregation"]{Aggregation & sorting}

Each row lists a family's children as structs. @racket[list-eval] sorts
them by @racket[struct-field] and keeps their names; @racket[list-agg]
gives one value per list, here the youngest and oldest ages. API gap: no
@tt{entropy}, so upstream's last example is left out.

@examples[#:eval ev #:label #f
(define families
  (dataframe
   [children (list (list (hash "name" "Anne" "age" 5) (hash "name" "Averill" "age" 7))
                   (list (hash "name" "Brandon" "age" 12) (hash "name" "Brooke" "age" 9)
                         (hash "name" "Branson" "age" 11))
                   (list (hash "name" "Camila" "age" 19))
                   (list (hash "name" "Dennis" "age" 8) (hash "name" "Doyle" "age" 11)
                         (hash "name" "Dina" "age" 18)))
             #:dtype '(list (struct [name str] [age i64]))]))
(select families
        (~> "children"
            (list-eval (~> (element)
                           (sort-by #:by (struct-field (element) "age") #:descending #t)
                           (struct-field "name")))
            (alias "names_by_age"))
        (~> "children" (list-agg (min (struct-field (element) "age"))) (alias "min_age"))
        (~> "children" (list-agg (max (struct-field (element) "age"))) (alias "max_age")))
]

@subsection[#:tag "lists-row-wise"]{Row-wise computations}

@racket[concat-list] gathers a row's columns into one list, and
@racket[list-eval] ranks each station's temperatures across the days. API
gap: @racket[list-eval] has no @tt{parallel} option; the result is the same.

@examples[#:eval ev #:label #f
(define weather-by-day
  (dataframe
   [station (for/list ([i (in-range 1 11)]) (format "Station ~a" i))]
   [day_1 '(17 11 8 22 9 21 20 8 8 17)]
   [day_2 '(15 11 10 8 7 14 18 21 15 13)]
   [day_3 '(16 15 24 24 8 23 19 23 16 10)]))
weather-by-day
(define rank-pct
  (round (/ (rank (element) #:descending #t) (count (element))) #:decimals 2))
(~> weather-by-day
    (with-columns (alias (concat-list (exclude (all) "station")) "all_temps"))
    (select (exclude (all) "all_temps")
            (~> "all_temps" (list-eval rank-pct) (alias "temps_rank"))))
]

@subsection[#:tag "arrays-creating"]{Creating an array column}

A vector is a List row unless the data type names an Array, so an Array
column needs @racket[#:dtype], or @racket[list->array] on a List column. API
gap: no NumPy, so no Array inferred from an n-dimensional array.

@subsection[#:tag "arrays-operating"]{The namespace arr}

The functions from @racket[arr-len] to @racket[arr->list] work on each
array, as their @tt{list} counterparts do on each list.

@examples[#:eval ev #:label #f
(define favourites
  (dataframe
   [first_last '(#("Anne" "Adams") #("Brandon" "Branson") #("Camila" "Campbell")
                 #("Dennis" "Doyle"))
               #:dtype '(array str 2)]
   [fav_numbers '(#(42 0 1) #(2 3 5) #(13 21 34) #(73 3 7)) #:dtype '(array i32 3)]))
(select favourites
        (alias (arr-join "first_last" " ") "name")
        (arr-sort "fav_numbers")
        (alias (arr-max "fav_numbers") "largest_fav")
        (alias (arr-sum "fav_numbers") "summed")
        (alias (arr-contains "fav_numbers" 3) "likes_3"))
]

@section[#:tag "expressions-categoricals"]{Categorical data and enums}

A column of strings drawn from a small set can be stored as a dictionary:
each distinct string once, a code per row. An Enum declares its categories,
in order, up front; a categorical infers them as data arrives. Prefer an
Enum when the categories are known. Both read back as symbols. See
@secref["ref-categorical"].

@subsection[#:tag "categoricals-enum"]{Data type Enum}

@subsubsection[#:tag "categoricals-enum-creating"]{Creating an Enum}

@examples[#:eval ev #:label #f
(define-enum bears-enum Polar Panda Brown)
(define bears (series '(Polar Panda Brown Brown Polar) #:dtype bears-enum))
bears
]

@subsubsection[#:tag "categoricals-enum-invalid"]{Invalid values}

@examples[#:eval ev #:label #f
(eval:error (series '(Polar Panda Brown Polar Shark) #:dtype bears-enum))
]

@subsubsection[#:tag "categoricals-enum-order"]{Category ordering and comparison}

An Enum sorts and compares in the order of its categories.

@examples[#:eval ev #:label #f
(define-enum log-levels debug info warning error)
(define logs
  (dataframe
   [level '(debug info debug error) #:dtype log-levels]
   [message '("process id: 525" "Service started correctly"
              "startup time: 67ms" "Cannot connect to DB!")]))
(define non-debug-logs (filter logs (> (col "level") 'debug)))
non-debug-logs
]

A value outside the categories is an error:

@examples[#:eval ev #:label #f
(eval:error (select logs (> (col "level") "Pretty bad")))
]

An Enum compares with an Enum, or with strings that are its categories:

@examples[#:eval ev #:label #f
(define str-series (series '("info" "debug" "debug" "error")))
(= (ref logs "level") str-series)
]

@subsection[#:tag "categoricals-categorical"]{Data type Categorical}

@subsubsection[#:tag "categoricals-categorical-creating"]{Creating a Categorical series}

@examples[#:eval ev #:label #f
(define bears-cat (series '(Polar Panda Brown Brown Polar) #:dtype 'categorical))
bears-cat
(dtype (series '(Polar Panda)))
]

@subsubsection[#:tag "categoricals-categories"]{Using Categories objects}

API gap: no @tt{pl.Categories}. Every categorical column shares Polars' one
global mapping.

@subsubsection[#:tag "categoricals-lexical"]{Lexical comparison with strings}

A categorical compares with strings by the strings, not by the codes:

@examples[#:eval ev #:label #f
(~> (dataframe (rename bears-cat "categorical"))
    (with-columns (alias (< (col "categorical") "Cat") "categorical < \"Cat\"")))
(~> (dataframe (rename bears-cat "categorical")
               ["string" '("Panda" "Brown" "Brown" "Polar" "Polar")])
    (with-columns (alias (= (col "categorical") (col "string")) "categorical == string")))
]

@subsubsection[#:tag "categoricals-combining"]{Combining categorical columns}

Categorical columns share the global mapping, so they stack with no
re-encoding:

@examples[#:eval ev #:label #f
(define male-bears
  (dataframe [species '(Polar Brown Panda)]
             [weight '(450 500 110)]))
(define female-bears
  (dataframe [species '(Brown Polar Panda)]
             [weight '(340 200 90)]))
(vstack male-bears female-bears)
]

@subsection[#:tag "categoricals-performance"]{Performance considerations}

@subsubsection[#:tag "categoricals-encodings"]{Encodings}

The codes are small integers, so grouping, joining and comparing work on
integers, not strings. They stay inside Polars: Racket sees symbols, which
Racket interns, so a conversion builds one symbol per distinct string.

@subsubsection[#:tag "categoricals-enum-encodings"]{Enum encodings are fixed}

An Enum's codes follow its declared categories, so two columns of one Enum
share an encoding and need no re-encoding.

@subsubsection[#:tag "categoricals-categorical-encodings"]{Categorical encodings}

A categorical's codes come from the global mapping in order of first
appearance, across every categorical column in the process; the mapping
restarts once the last categorical column is gone. API gap: no
@tt{Series.extend}, so stack one-column frames:

@examples[#:eval ev #:label #f
(define cat-bears (series '(Polar Panda Brown Brown Polar) #:dtype 'categorical))
(define cat2-series (series '(Panda Brown Brown Polar Polar) #:dtype 'categorical))
(ref (vstack (dataframe cat-bears) (dataframe cat2-series)) 0)
]

@section[#:tag "expressions-structs"]{Structs}

A Struct column holds a record per row: named fields, each of its own data
type. A Struct cell reads back as an immutable hash, where Python gives a
dict.

@examples[#:eval ev #:label #f
(define ratings
  (dataframe
   [Movie '("Cars" "IT" "ET" "Cars" "Up" "IT" "Cars" "ET" "Up" "Cars")]
   [Theatre '("NE" "ME" "IL" "ND" "NE" "SD" "NE" "IL" "IL" "NE")]
   [Avg_Rating '(4.5 4.4 4.6 4.3 4.8 4.7 4.5 4.9 4.7 4.6)]
   [Count '(30 27 26 29 31 28 28 26 33 28)]))
ratings
]

@subsection[#:tag "structs-encountering"]{Encountering the data type Struct}

@racket[value-counts] gives a Struct per distinct value: the value and its
count.

@examples[#:eval ev #:label #f
(select ratings (value-counts "Theatre" #:sort #t))
]

@racket[unnest] turns the fields into columns. An expression gives one
column, so a result of several columns comes as a Struct.

@examples[#:eval ev #:label #f
(~> ratings (select (value-counts "Theatre" #:sort #t)) (unnest "Theatre"))
]

@subsection[#:tag "structs-inferring"]{Inferring the data type Struct from dictionaries}

A hash has no order, so without @racket[#:dtype] the fields are sorted by
name; Python takes the first dict's order.

@examples[#:eval ev #:label #f
(define rating-series
  (series (list (hash "Movie" "Cars" "Theatre" "NE" "Avg_Rating" 4.5)
                (hash "Movie" "Toy Story" "Theatre" "ME" "Avg_Rating" 4.9))
          #:name "ratings"
          #:dtype '(struct [Movie str] [Theatre str] [Avg_Rating f64])))
rating-series
]

A key a hash lacks is a null field. API gap: @racket[series] has no
@tt{strict}, so a String @racket["4.7"] beside a Float64 is refused where
Python widens the field to String.

@examples[#:eval ev #:label #f
(series (list (hash "Movie" "Cars" "Theatre" "NE" "Avg_Rating" 4.5)
              (hash "Mov" "Toy Story" "Theatre" "ME" "Avg_Rating" 4.9)
              (hash "Movie" "Snow White" "Theatre" "IL" "Avg_Rating" 4.7))
        #:name "ratings")
(eval:error (series (list (hash "Avg_Rating" 4.5) (hash "Avg_Rating" "4.7")) #:name "ratings"))
]

@subsection[#:tag "structs-extracting"]{Extracting individual values of a Struct}

@examples[#:eval ev #:label #f
(struct-field rating-series "Movie")
]

@subsection[#:tag "structs-renaming"]{Renaming the fields of a Struct}

@examples[#:eval ev #:label #f
(define renamed (struct-rename-fields rating-series '("Film" "State" "Value")))
renamed
(unnest (dataframe renamed) "ratings")
]

@subsection[#:tag "structs-use-cases"]{Practical use-cases of Struct columns}

@subsubsection[#:tag "structs-duplicates"]{Identifying duplicate rows}

@racket[as-struct] makes one column of several, so @racket[is-duplicated]
finds the rows whose movie and theatre recur; @racket[is-unique] finds the
others.

@examples[#:eval ev #:label #f
(filter ratings (is-duplicated (as-struct "Movie" "Theatre")))
]

@subsubsection[#:tag "structs-ranking"]{Multi-column ranking}

A Struct ranks by its first field, then the next.

@examples[#:eval ev #:label #f
(~> ratings
    (with-columns (~> (as-struct "Count" "Avg_Rating")
                      (rank #:method 'dense #:descending #t)
                      (over "Movie" "Theatre")
                      (alias "Rank")))
    (filter (is-duplicated (as-struct "Movie" "Theatre"))))
]

@subsection[#:tag "structs-multi-column"]{Using multiple columns in a single expression}

API gap: no @tt{map_elements} (see @secref["expressions-udf"]). A loop over the Struct's cells runs a Racket
function on each row's fields.

@examples[#:eval ev #:label #f
(define (ack m n)
  (cond [(zero? m) (add1 n)]
        [(zero? n) (ack (sub1 m) 1)]
        [else (ack (sub1 m) (ack m (sub1 n)))]))
(define args (dataframe [m '(0 0 0 1 1 1 2)] [n '(2 3 4 1 2 3 1)]))
(with-columns args
  (series (for/list ([mn (in-series (~> args (select (as-struct "m" "n")) (ref "m")))])
            (ack (hash-ref mn "m") (hash-ref mn "n")))
          #:name "ack"))
]

@section[#:tag "expressions-window"]{Window functions}

A window function computes an expression within groups and maps the result
back onto the rows, so the frame keeps its height. The Pokémon below are the
first rows of upstream's table.

@examples[#:eval ev #:label #f
(define-enum types
  Grass Water Fire Normal Ground Electric Psychic Fighting Bug Steel
  Flying Dragon Dark Ghost Poison Rock Ice Fairy)
(define pokemon
  (dataframe
   [Name '("Bulbasaur" "Ivysaur" "Venusaur" "Charmander" "Charmeleon"
           "Charizard" "Mega Charizard X" "Squirtle"
           "Wartortle" "Blastoise")]
   ["Type 1" '(Grass Grass Grass Fire Fire Fire Fire Water Water Water) #:dtype types]
   ["Type 2" (list 'Poison 'Poison 'Poison polars-null polars-null
                   'Flying 'Dragon polars-null polars-null polars-null) #:dtype types]
   [Attack '(49 62 82 52 64 84 130 48 63 83)]
   [Speed '(45 60 80 65 80 100 100 43 58 78)]))
pokemon
]

@subsection[#:tag "window-per-group"]{Operations per group}

@examples[#:eval ev #:label #f
(select pokemon
        "Name" "Type 1"
        (~> (col "Speed")
            (rank #:method 'dense #:descending #t)
            (over "Type 1")
            (alias "Speed rank")))
(select pokemon
        "Name" "Type 1" "Type 2"
        (~> (col "Speed")
            (rank #:method 'dense #:descending #t)
            (over "Type 1" "Type 2")
            (alias "Speed rank")))
]

@subsection[#:tag "window-mapping"]{Mapping results to dataframe rows}

API gap: @racket[over] has no @tt{mapping_strategy}; it always maps as
@tt{group_to_rows}.

@examples[#:eval ev #:label #f
(define athletes
  (dataframe [athlete '("A" "B" "C" "D" "E" "F")]
             [country '("PT" "NL" "NL" "PT" "PT" "NL")]
             ["rank" '(6 1 5 4 2 3)]))
athletes
]

@subsubsection[#:tag "window-group-to-rows"]{group_to_rows}

Each group's result goes back to the rows the group came from. A regexp
@racket[col] stands in for @tt{pl.col("athlete", "rank")}.

@examples[#:eval ev #:label #f
(select athletes
        (~> (col #rx"^(athlete|rank)$")
            (sort-by #:by (col "rank"))
            (over (col "country")))
        (col "country"))
]

@subsubsection[#:tag "window-explode"]{explode}

API gap: no @tt{explode} strategy. Sorting the frame by the key and then the
value gives the same rows, with the groups in key order rather than in order
of first appearance.

@examples[#:eval ev #:label #f
(sort athletes '("country" "rank"))
]

@subsubsection[#:tag "window-join"]{join}

API gap: no @tt{join} strategy. Collect each group's values with
@racket[agg] and join them back.

@examples[#:eval ev #:label #f
(join (drop athletes "rank")
      (~> athletes (group-by "country") (agg (sort-by (col "rank") #:by "rank")))
      #:on '("country")
      #:how 'left)
]

@subsection[#:tag "window-aggregation"]{Windowed aggregation expressions}

An aggregation over a window is repeated on every row of its group.

@examples[#:eval ev #:label #f
(select pokemon
        "Name" "Type 1" "Speed"
        (~> (col "Speed") mean (over (col "Type 1")) (alias "Mean speed in group")))
]

@subsection[#:tag "window-more"]{More examples}

The three fastest, the three strongest and the alphabetical first three of
each type. @racket[agg] collects the lists and @racket[explode] gives them a
row per element, the rows upstream gets from its @tt{explode} strategy.

@examples[#:eval ev #:label #f
(~> pokemon
    (group-by "Type 1")
    (agg (~> (col "Name") (sort-by #:by "Speed" #:descending #t) (head 3) (alias "fastest/group"))
         (~> (col "Name") (sort-by #:by "Attack" #:descending #t) (head 3) (alias "strongest/group"))
         (~> (col "Name") sort (head 3) (alias "sorted_by_alphabet")))
    (sort "Type 1")
    (explode "fastest/group" "strongest/group" "sorted_by_alphabet"))
]

@section[#:tag "expressions-folds"]{Folds}

@racket[sum-horizontal], @racket[mean-horizontal], @racket[min-horizontal] and
@racket[max-horizontal] compute across the columns of each row.

@examples[#:eval ev #:label #f
(define labelled (dataframe [label '("foo" "bar" "spam")] [a '(1 2 3)] [b '(10 20 30)]))
(select labelled
        (alias (sum-horizontal "a" "b") "sum")
        (alias (max-horizontal "a" "b" 15) "at-least-15"))
]

@racket[all-horizontal] and @racket[any-horizontal] make one condition of
several, here the rows where every column is greater than 1:

@examples[#:eval ev #:label #f
(define pairs (dataframe [a '(1 2 3)] [b '(0 1 2)]))
(filter pairs (all-horizontal (> (all) 1)))
]

@racket[concat-str] joins the columns as text:

@examples[#:eval ev #:label #f
(define mixed (dataframe [a '("a" "b" "c")] [b '(1 2 3)]))
(select mixed (concat-str "a" "b"))
(select mixed (concat-str "a" "b" #:separator "-"))
]

API gap: upstream's @tt{fold} takes a function of two columns and has no
equivalent here. A fold with an operator Polars has is an ordinary Racket one
over expressions, such as @racket[(for/fold ([product (lit 1)]) ([name '("a" "b")]) (* product (col name)))].

@section[#:tag "expressions-udf"]{User-defined functions}

Upstream's @tt{map_elements} and @tt{map_batches} call a Python function on a
column's values. These bindings have no equivalent, and none is planned:
Polars evaluates an expression on its own threads inside the native library,
and the bindings give it no way to call a Racket procedure from there. Two
things take their place.

@subsection[#:tag "udf-expressions"]{Write it as an expression}

Most functions of whole columns are already expressions, which run in parallel
and which a lazy query can optimize. Upstream's @tt{diff_from_mean}, over the
column and within each group:

@examples[#:eval ev #:label #f
(define keyed (dataframe [keys '("a" "a" "b" "b")] ["values" '(10 7 1 23)]))
(with-columns keyed
  (alias (- (col "values") (mean "values")) "diff")
  (alias (- (col "values") (over (mean "values") "keys")) "group-diff"))
]

@subsection[#:tag "udf-loop"]{Loop over the column in Racket}

For anything else, read the column with @racket[in-series], call the procedure
on each value, and add the results with @racket[with-columns]. A null arrives as
@racket[polars-null], where @tt{map_elements} skips it, and @racket[#:dtype]
takes the place of @tt{return_dtype}.

@examples[#:eval ev #:label #f
(define (collatz-steps n)
  (let loop ([n n] [steps 0])
    (cond [(= n 1) steps]
          [(even? n) (loop (quotient n 2) (add1 steps))]
          [else (loop (add1 (* 3 n)) (add1 steps))])))
(define starts (dataframe [n (list 6 polars-null 27 97)]))
(define steps
  (for/list ([n (in-series (ref starts "n"))])
    (if (polars-null? n) n (collatz-steps n))))
(with-columns starts (series steps #:name "steps" #:dtype 'u32))
]

The loop runs on one thread and converts every value to Racket and back, so
filter and aggregate first. A lazy query has to be collected before the loop;
@racket[lazy] starts a new one from the result. For a function of several
columns, see @secref["structs-multi-column"].

@(close-eval ev)
