#lang racket/base

;; The high-level, "rackety" UX layer over the monomorphic Series / DataFrame
;; bindings in polars/private/foreign.  The implementation is split across
;; polars/private/generic/; this module is the aggregator that re-exports the
;; public surface.
;;
;; A series/dataframe is a wrapper struct (series? / dataframe?) carrying
;; prop:cpointer (so it still marshals as the raw FFI pointer everywhere) plus a
;; Polars-format prop:custom-write.  Dispatch uses small capability generics
;; (ref / len / shape / dtype / null-count); most operators are plain functions
;; that dispatch on series? / dataframe? / Expr-ptr?.
;;
;; The operators that shadow racket/base (+ - * / and or not xor when) are
;; defined in polars/private/generic/operators under p* spellings and renamed
;; here on the way out.

(require (except-in polars/private/generic/core len)
         (only-in polars/private/generic/clauses dataframe)
         polars/private/generic/convert
         polars/private/generic/csv
         polars/private/generic/json
         polars/private/generic/parquet
         polars/private/generic/printing
         polars/private/generic/reductions
         polars/private/generic/counts
         polars/private/generic/operators
         (rename-in polars/private/generic/math [log p-log] [round p-round])
         polars/private/generic/reshape
         polars/private/generic/combine
         polars/private/generic/strings
         polars/private/generic/datetime
         polars/private/generic/nullable
         polars/private/generic/gaps
         polars/private/generic/horizontal
         polars/private/generic/bins
         polars/private/generic/ranges
         polars/private/generic/rolling
         (except-in polars/private/generic/dynamic-groups positive-duration/c)
         polars/private/generic/upsample
         polars/private/generic/ewm
         polars/private/generic/replace
         polars/private/generic/predicates
         polars/private/generic/cumulative
         polars/private/generic/ordering
         polars/private/generic/top-k
         polars/private/generic/describe
         polars/private/generic/selectors
         polars/private/generic/window
         polars/private/generic/meta
         polars/private/generic/nested
         polars/private/generic/lists
         (only-in polars/private/generic/literals lit)
         polars/private/generic/arrays
         polars/private/generic/names
         polars/private/generic/structs
         (only-in polars/private/generic/dtype define-enum))

(provide series series? series->string
         dataframe dataframe? lazyframe?
         describe ref
         len shape shape/values dtype null-count define-enum
         width height column-name column-names
         write-csv read-csv write-parquet read-parquet write-ndjson read-ndjson
         write-json read-json scan-ndjson
         series->list series->vector series->f64vector in-series
         dataframe->columns dataframe->hash dataframe->f64vector in-dataframe-columns
         in-dataframe-rows dataframe->rows
         gen:has-ref has-ref?
         gen:sized sized?
         gen:has-shape has-shape?
         gen:has-dtype has-dtype?
         gen:has-null-count has-null-count?
         lit
         sum mean min max
         count n-unique first last median quantile std var corr cov alias
         value-counts mode rle rle-id
         over
         > < >= <= = !=
         mod sign ceil log1p pow clip
         filter sort
         head tail slice reverse unique drop-nulls drop-nans
         is-null is-not-null is-nan is-not-nan is-finite is-infinite
         fill-null fill-nan forward-fill backward-fill coalesce interpolate
         sum-horizontal mean-horizontal min-horizontal max-horizontal any-horizontal
         all-horizontal concat-str
         replace replace-strict cut qcut
         int-range date-range datetime-range
         rolling-mean rolling-sum rolling-min rolling-max rolling-median rolling-quantile
         rolling-std rolling-var rolling-rank rolling-skew rolling-kurtosis
         ewm-mean ewm-std ewm-var ewm-mean-by
         is-in is-between
         is-unique is-duplicated is-first-distinct is-last-distinct
         cum-sum cum-prod cum-min cum-max cum-count shift diff
         sort-by arg-sort top-k bottom-k rank gather
         select drop with-column with-columns cast join vstack hstack
         join-asof pivot unpivot
         explode unnest implode as-struct concat-list
         group-by group-by-dynamic rolling upsample agg grouped? lazy collect explain
         scan-csv scan-parquet
         str-to-lowercase str-to-uppercase
         str-contains str-starts-with str-ends-with
         str-strip-chars str-strip-prefix str-strip-suffix
         str-replace str-replace-all str-extract str-extract-groups
         str-split str-split-exact str-splitn str-json-decode
         str-len-bytes str-len-chars str-slice str-head str-tail
         str-find str-find-literal str-count-matches
         str->date str->datetime str->time
         dt-year dt-month dt-day dt-hour dt-minute dt-second
         dt-iso-year dt-quarter dt-week dt-weekday dt-ordinal-day
         dt-is-leap-year dt-date dt-time
         dt-millisecond dt-microsecond dt-nanosecond
         dt-timestamp dt-strftime dt-truncate
         dt-convert-time-zone dt-replace-time-zone
         list-len list-sum list-mean list-median list-std list-var list-min list-max
         list-arg-min list-arg-max list-n-unique
         list-get list-first list-last list-head list-tail list-slice
         list-contains list-any list-all
         list-shift list-diff
         list-sort list-reverse list-unique list-drop-nulls list-join
         list-eval list-agg list-filter list-item list->array list->struct element
         arr-len arr-sum arr-mean arr-min arr-max arr-n-unique
         arr-get arr-first arr-last arr-head arr-tail arr-slice
         arr-contains arr-any arr-all
         arr-sort arr-reverse arr-unique arr-join arr-eval arr->list
         struct-field struct-unnest struct-fields struct-rename-fields struct-json-encode
         field struct-with-fields
         name-keep name-prefix name-suffix name-replace name-to-lowercase name-to-uppercase name-map
         name-prefix-fields name-suffix-fields name-map-fields
         rename rename! clone series-clone
         then otherwise else-when
         all exclude
         meta-output-name meta-root-names meta-eq?
         (rename-out [p-and and] [p-or or] [p-not not] [p-xor xor]
                     [p+ +] [p- -] [p* *] [p/ /] [p-when when]
                     [p-abs abs] [p-round round] [p-floor floor]
                     [p-sqrt sqrt] [p-exp exp] [p-log log]))
