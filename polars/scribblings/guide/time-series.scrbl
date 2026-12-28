#lang scribble/manual
@(require "../utils.rkt"
          racket/runtime-path)

@(define-runtime-path data-dir "../data")
@(define ev (make-polars-eval #:directory data-dir))

@title[#:tag "time-series" #:style 'toc]{Time series}

@see-reference["ref-temporal-values"]{how gregor values map to the temporal dtypes}

@local-table-of-contents[]

The examples read upstream's @filepath{apple_stock.csv}, a hundred closing
prices of Apple stock from 1981 to 2014.

@section[#:tag "ts-parsing"]{Parsing}

Polars has four temporal dtypes, and each crosses into Racket as a gregor
value:

@itemlist[
  @item{@racket['date]: days since the UNIX epoch, as a 32-bit integer; a
    gregor @tt{date}.}
  @item{@racket['(datetime unit #f)]: a 64-bit count of milliseconds,
    microseconds or nanoseconds since the epoch; a gregor @tt{datetime}.
    With a time zone, @racket['(datetime unit "Zone/Name")], a gregor
    @tt{moment} (@secref["ts-time-zones"]).}
  @item{@racket['(duration unit)]: a time delta; a gregor @tt{period}.}
  @item{@racket['time]: nanoseconds since midnight; a gregor @tt{time}.}]

@subsection[#:tag "ts-parsing-file"]{Parsing dates from a file}

Reading a CSV file with its dates parsed, @racket[#:try-parse-dates], is
covered with the other reading options in @secref["io-csv-dates"].

@subsection[#:tag "ts-parsing-cast"]{Casting strings to dates}

@racket[str->date] parses a string column with a chrono format:

@examples[#:eval ev #:label #f
(define df
  (~> (read-csv "apple_stock.csv")
      (with-columns (str->date "Date" #:format "%Y-%m-%d"))))
df
]

@subsection[#:tag "ts-parsing-extract"]{Extracting date features}

@racket[dt-year] and the other @tt{dt-} operations read a field of a date
column:

@examples[#:eval ev #:label #f
(with-columns df (~> (col "Date") dt-year (alias "year")))
]

@subsection[#:tag "ts-parsing-offsets"]{Mixed offsets}

Datetimes with mixed UTC offsets, as on either side of a daylight-saving
change, parse to UTC. Pass @racket[str->datetime] a target zone with
@racket[#:time-zone], or convert after parsing with
@racket[dt-convert-time-zone]:

@examples[#:eval ev #:label #f
(define mixed
  (dataframe [data '("2021-03-27T00:00:00+0100" "2021-03-28T00:00:00+0100"
                     "2021-03-29T00:00:00+0200" "2021-03-30T00:00:00+0200")]))
(define mixed-parsed
  (~> mixed
      (select (~> (str->datetime "data" #:format "%Y-%m-%dT%H:%M:%S%z")
                  (dt-convert-time-zone "Europe/Brussels")))
      (ref "data")))
mixed-parsed
]

@subsection[#:tag "ts-parsing-racket"]{Dates from Racket values}

A series of gregor dates is a date column, and a date column's values come
back as gregor dates:

@examples[#:eval ev #:label #f
(define closes (series (list (date 1995 10 16) (date 1995 11 1)) #:name "Date"))
closes
(series->list closes)
]

gregor datetimes make a microsecond column, as Python's @tt{datetime}s do.
gregor's reach the nanosecond: a value with a sub-microsecond part makes the
column nanoseconds when a nanosecond column, which spans 1677 to 2262, holds
every value, and otherwise the part is floored:

@examples[#:eval ev #:label #f
(series (list (datetime 1995 10 16 9 30 0 123456789) (datetime 1995 11 1)) #:name "precise")
(series (list (datetime 1995 10 16 9 30 0 123456789) (datetime 1600 1 1)) #:name "wide")
]

@subsection[#:tag "ts-parsing-ranges"]{Ranges of dates}

@racket[date-range] and @racket[datetime-range] make evenly spaced dates and
datetimes. They are expressions unless @racket[#:eager] is true:

@examples[#:eval ev #:label #f
(define month-ends (date-range (date 2021 1 31) (date 2021 4 30) "1mo" #:eager #t))
month-ends
(dataframe
 ["time" (datetime-range (datetime 2021 12 16) (datetime 2021 12 16 3) "30m" #:eager #t)]
 [groups '("a" "a" "a" "b" "b" "a" "a")])
]

@section[#:tag "ts-filtering"]{Filtering}

A date column filters like any other. Its comparisons take gregor values,
as Python's take @tt{date}, @tt{datetime} and @tt{timedelta}:

@examples[#:eval ev #:label #f
(define stock (read-csv "apple_stock.csv" #:try-parse-dates #t))
stock
]

@subsection[#:tag "ts-filtering-single"]{Filtering by single dates}

@examples[#:eval ev #:label #f
(filter stock (= (col "Date") (datetime 1995 10 16)))
]

A gregor @tt{datetime} compares with a date column as midnight of that day,
and a gregor @tt{date} works as well.

@subsection[#:tag "ts-filtering-range"]{Filtering by a date range}

@examples[#:eval ev #:label #f
(filter stock (is-between "Date" (datetime 1995 7 1) (datetime 1995 11 1)))
]

@subsection[#:tag "ts-filtering-negative"]{Filtering with negative dates}

Polars parses and stores dates before year 1. Python's @tt{datetime} cannot
hold them, so upstream filters on the year; gregor can, so a Racket date
compares directly too:

@examples[#:eval ev #:label #f
(define negative-dates
  (~> (dataframe [ts '("-1300-05-23" "-1400-03-02")]
                 ["values" '(3 4)])
      (with-columns (str->date "ts"))))
(filter negative-dates (< (dt-year "ts") -1300))
(filter negative-dates (= (col "ts") (date -1300 5 23)))
]

@section[#:tag "ts-grouping"]{Grouping}

@subsection[#:tag "ts-grouping-fixed"]{Grouping by fixed windows}

@racket[group-by-dynamic] groups rows by the day, month, year or any other
window of a date column. The column must be sorted. The mean closing price of
each year:

@examples[#:eval ev #:label #f
(define by-date (sort stock "Date"))
(~> by-date
    (group-by-dynamic "Date" #:every "1y")
    (agg (mean "Close"))
    (with-columns (~> (col "Date") dt-year (alias "year"))))
]

Three durations define the windows:

@itemlist[
  @item{@racket[#:every]: the time from one window's start to the next's, such
    as @racket["2y"] or @racket["6mo"];}
  @item{@racket[#:period]: a window's length, by default that of
    @racket[#:every];}
  @item{@racket[#:offset]: how far to move every window.}]

Windows a day apart and a day long are adjacent:

@verbatim[#:indent 2]{
|--|
   |--|
      |--|
}

With @racket[#:every "1d"] and @racket[#:period "2d"] they overlap by a day, so
a row is in two groups:

@verbatim[#:indent 2]{
|----|
   |----|
      |----|
}

With @racket[#:every "2d"] and @racket[#:period "1d"] they leave gaps, and a row
in a gap is in no group:

@verbatim[#:indent 2]{
|--|
       |--|
              |--|
}

A group is labelled with its window's start. @racket[#:label 'datapoint] takes
its first row's date instead, as upstream's @tt{truncate=False} did; the windows
stay the same:

@examples[#:eval ev #:label #f
(~> by-date
    (group-by-dynamic "Date" #:every "1y" #:label 'datapoint)
    (agg (mean "Close"))
    (head 3))
]

@subsection[#:tag "ts-grouping-expressions"]{Expressions in dynamic groups}

@racket[agg] takes any expression. For each month of 2021, the days left at the
start of its first three days and its number of days. API gap: no
@tt{dt.total_days}, so the latter is the day of its last date:

@examples[#:eval ev #:label #f
(define days-2021
  (dataframe ["time" (date-range (date 2021 1 1) (date 2021 12 31) "1d" #:eager #t)]))
(~> days-2021
    (group-by-dynamic "time" #:every "1mo" #:period "1mo" #:closed 'left)
    (agg (~> (col "time") cum-count reverse (head 3) (alias "day/eom"))
         (~> (last "time") dt-day (alias "days_in_month"))))
]

@subsection[#:tag "ts-grouping-rolling"]{Grouping by rolling windows}

The windows of @racket[rolling] are not fixed: each row has its own, which ends
at the row and is @racket[#:period] long. There are as many groups as rows. For
@tt{2021-01-06} and @tt{2021-01-10} with a period of @racket["5d"]:

@verbatim[#:indent 2]{
2021-01-01   2021-01-06
    |----------|

       2021-01-05   2021-01-10
             |----------|
}

@examples[#:eval ev #:label #f
(~> (dataframe [day (list (date 2021 1 6) (date 2021 1 10))]
               [sold '(3 4)])
    (rolling "day" #:period "5d")
    (agg (sum "sold")))
]

@subsection[#:tag "ts-grouping-keys"]{Combining groups}

@racket[#:group-by] adds ordinary keys to the windows of either function:

@examples[#:eval ev #:label #f
(define half-hours
  (dataframe
   ["time" (datetime-range (datetime 2021 12 16) (datetime 2021 12 16 3) "30m" #:eager #t)]
   ["groups" '("a" "a" "a" "b" "b" "a" "a")]))
half-hours
(~> half-hours
    (group-by-dynamic "time" #:every "1h" #:closed 'both #:group-by "groups"
                      #:include-boundaries #t)
    (agg (len)))
]

@section[#:tag "ts-resampling"]{Resampling}

Downsampling, to a lower frequency, is grouping by windows
(@secref["ts-grouping"]). Upsampling, to a higher one, is @racket[upsample].

@subsection[#:tag "ts-resampling-up"]{Upsampling to a higher frequency}

Readings half an hour apart:

@examples[#:eval ev #:label #f
(define readings (with-column half-hours (series '(1.0 2.0 3.0 4.0 5.0 6.0 7.0) #:name "values")))
readings
]

@racket[upsample] adds a row at each missing step, with nulls in its other
columns. Fill them with the value before, @racket[forward-fill]:

@examples[#:eval ev #:label #f
(~> readings
    (upsample "time" #:every "15m")
    (with-columns (forward-fill (all))))
]

or between the values on either side, @racket[interpolate], which leaves the
nulls of a string column to @racket[forward-fill]:

@examples[#:eval ev #:label #f
(~> readings
    (upsample "time" #:every "15m")
    (with-columns (interpolate (all)))
    (with-columns (forward-fill (all))))
]

@section[#:tag "ts-time-zones"]{Time zones}

Avoid time zones when you can. A datetime column has none (it is naive),
@racket["UTC"], or an area/location zone from the tz database such as
@racket["Asia/Kathmandu"]; its dtype is @racket['(datetime unit "Zone/Name")].
Fixed offsets such as @tt{+02:00} are better avoided: Polars keeps one as
@racket["Etc/GMT-2"], which knows no daylight saving. A column has one zone,
so data with several offsets parses to UTC (@secref["ts-parsing-offsets"]).

@racket[dt-convert-time-zone] converts from one zone to another, keeping
each instant; @racket[dt-replace-time-zone] sets, changes or, given
@racket[#f], unsets the zone, keeping each wall-clock time:

@examples[#:eval ev #:label #f
(define ts '("2021-03-27 03:00" "2021-03-28 03:00"))
(define tz-naive
  (~> (dataframe [tz_naive ts])
      (select (str->datetime "tz_naive"))
      (ref "tz_naive")))
(define tz-aware (~> tz-naive (dt-replace-time-zone "UTC") (rename "tz_aware")))
(define time-zones-df (dataframe tz-naive tz-aware))
time-zones-df
(select time-zones-df
        (~> (col "tz_aware") (dt-replace-time-zone "Europe/Brussels")
            (alias "replace time zone"))
        (~> (col "tz_aware") (dt-convert-time-zone "Asia/Kathmandu")
            (alias "convert time zone"))
        (~> (col "tz_aware") (dt-replace-time-zone #f) (alias "unset time zone")))
]

@subsection[#:tag "ts-time-zones-racket"]{Zoned values from Racket}

A gregor @tt{moment} is an instant in a zone, as Python's aware
@tt{datetime} is, and a zoned column's values come back as moments in its
zone. A list takes the zone of its first moment, as Python's does; a fixed
offset gives UTC:

@examples[#:eval ev #:label #f
(define landings
  (series (list (moment 2021 3 27 9 #:tz "Europe/Brussels")
                (moment 2021 3 28 9 #:tz "Europe/Brussels")
                (moment 2021 3 27 18 #:tz "Asia/Kathmandu"))
          #:name "landed"))
landings
(series->list landings)
(dtype (series (list (moment 2021 3 27 9 #:tz 3600))))
]

A moment read back carries Polars' offset, from chrono-tz's tz database.
gregor reads the system's zoneinfo, which can disagree before 1970 or after
2037, so a moment built there can name another instant than Polars would
(@secref["ref-temporal-values"]).

@(close-eval ev)
