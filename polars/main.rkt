#lang racket/base

(require (only-in polars/private/expr
                  Expr-ptr? col dtype-spec? expr->string expr-drop multi-column-expr?)
         (only-in polars/private/foreign polars-null polars-null? series-name time-zone-name/c)
         polars/private/generic
         (only-in threading ~> ~>> lambda~> lambda~>>))

(provide
 ~> ~>> lambda~> lambda~>>

 Expr-ptr? col lit expr->string expr-drop dtype-spec? multi-column-expr?

 time-zone-name/c polars-null polars-null? series-name

 all exclude meta-output-name meta-root-names meta-eq?
 > < >= <= = != and or not xor + - * / mod
 when then else-when otherwise
 filter sort sort-by select with-columns cast vstack hstack with-column
 head tail slice reverse unique drop-nulls drop pivot unpivot join join-asof
 explode unnest implode as-struct concat-list
 read-csv scan-csv write-csv read-parquet scan-parquet write-parquet
 read-json write-json read-ndjson scan-ndjson write-ndjson
 lazy lazyframe? collect explain group-by group-by-dynamic rolling upsample agg
 grouped? over
 arg-sort top-k bottom-k rank gather shift diff forward-fill backward-fill
 sum mean min max count n-unique median quantile std var corr cov alias first last
 value-counts mode rle rle-id
 abs sqrt exp log log1p floor ceil round pow sign clip
 is-null is-not-null is-nan is-not-nan is-finite is-infinite
 fill-null fill-nan drop-nans coalesce interpolate
 sum-horizontal mean-horizontal min-horizontal max-horizontal any-horizontal all-horizontal
 concat-str replace replace-strict cut qcut
 int-range date-range datetime-range
 rolling-mean rolling-sum rolling-min rolling-max rolling-median rolling-quantile
 rolling-std rolling-var rolling-rank rolling-skew rolling-kurtosis
 ewm-mean ewm-std ewm-var ewm-mean-by
 is-between is-in is-unique is-duplicated is-first-distinct is-last-distinct
 cum-sum cum-prod cum-min cum-max cum-count
 dt-year dt-month dt-day dt-hour dt-minute dt-second
 dt-iso-year dt-quarter dt-week dt-weekday dt-ordinal-day dt-is-leap-year
 dt-date dt-time dt-millisecond dt-microsecond dt-nanosecond
 dt-timestamp dt-strftime dt-truncate dt-convert-time-zone dt-replace-time-zone
 str-to-lowercase str-to-uppercase str-contains str-starts-with str-ends-with
 str-strip-chars str-strip-prefix str-strip-suffix str-replace str-replace-all
 str-len-bytes str-len-chars str-head str-tail str-slice
 str-find str-find-literal str-count-matches str-extract str-extract-groups
 str-split str-split-exact str-splitn str-json-decode
 str->date str->time str->datetime
 list-len list-sum list-mean list-median list-std list-var list-min list-max
 list-arg-min list-arg-max list-n-unique
 list-get list-first list-last list-head list-tail list-slice
 list-contains list-any list-all
 list-shift list-diff
 list-sort list-reverse list-unique list-drop-nulls list-join
 list-eval list-agg list-filter list-item list->array list->struct
 element
 arr-len arr-sum arr-mean arr-min arr-max arr-n-unique
 arr-get arr-first arr-last arr-head arr-tail arr-slice
 arr-contains arr-any arr-all
 arr-sort arr-reverse arr-unique arr-join arr-eval arr->list
 struct-field struct-unnest struct-fields struct-rename-fields struct-json-encode
 field struct-with-fields
 name-keep name-prefix name-suffix name-replace name-to-lowercase name-to-uppercase name-map
 name-prefix-fields name-suffix-fields name-map-fields
 series series? series->string dtype len null-count rename rename! clone series-clone
 series->list series->vector series->f64vector in-series define-enum
 dataframe dataframe? shape shape/values height width column-names column-name
 ref describe
 dataframe->columns dataframe->hash in-dataframe-columns in-dataframe-rows
 dataframe->rows dataframe->f64vector
 gen:has-ref has-ref? gen:sized sized? gen:has-shape has-shape?
 gen:has-dtype has-dtype? gen:has-null-count has-null-count?)
