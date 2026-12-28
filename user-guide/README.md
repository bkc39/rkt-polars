# rkt-polars user guide

Runnable companions to the Scribble user guide, modelled chapter by chapter on
the upstream [Polars user guide](https://docs.pola.rs/user-guide/).

Every topic comes as a matched pair of runnable programs: a Racket version
(`*.rkt`, using these bindings) and a Python version (`*.py`, using upstream
`polars`) that produces the equivalent result, so the two read side by side.
Where the bindings have no spelling for an upstream call, the Racket file says
so in an `API gap` comment and shows the nearest workaround.

## Running

Everything runs inside the dev shell, which provides both Racket and a Python
with `polars`:

```sh
nix develop

# Racket
racket user-guide/getting-started/expressions-and-contexts.rkt

# Python
python user-guide/getting-started/expressions_and_contexts.py
```

`raco test -e user-guide` runs every Racket script; CI does the same.

## Contents

`getting-started/` — [upstream](https://docs.pola.rs/user-guide/getting-started/)

| Topic | Racket | Python |
| --- | --- | --- |
| Reading & writing | `reading-and-writing.rkt` | `reading_and_writing.py` |
| Expressions and contexts | `expressions-and-contexts.rkt` | `expressions_and_contexts.py` |
| Combining dataframes | `combining.rkt` | `combining.py` |

`concepts/` — [upstream](https://docs.pola.rs/user-guide/concepts/)

| Topic | Racket | Python |
| --- | --- | --- |
| Data types and structures | `data-types-and-structures.rkt` | `data_types_and_structures.py` |
| Expressions and contexts | `expressions-and-contexts.rkt` | `expressions_and_contexts.py` |
| Lazy API | `lazy-api.rkt` | `lazy_api.py` |

`expressions/` — [upstream](https://docs.pola.rs/user-guide/expressions/)

| Topic | Racket | Python |
| --- | --- | --- |
| Expression expansion | `expression-expansion.rkt` | `expression_expansion.py` |
| Lists and arrays | `lists-and-arrays.rkt` | `lists_and_arrays.py` |
| Categorical data and enums | `categorical-data-and-enums.rkt` | `categorical_data_and_enums.py` |
| Structs | `structs.rkt` | `structs.py` |
| Window functions | `window-functions.rkt` | `window_functions.py` |
| Folds | `folds.rkt` | `folds.py` |
| User-defined functions | `user-defined-functions.rkt` | `user_defined_functions.py` |

`time-series/` — upstream [Time series](https://docs.pola.rs/user-guide/transformations/time-series/parsing/)

| Topic | Racket | Python |
| --- | --- | --- |
| Parsing | `parsing.rkt` | `parsing.py` |
| Filtering | `filtering.rkt` | `filtering.py` |
| Grouping | `grouping.rkt` | `grouping.py` |
| Resampling | `resampling.rkt` | `resampling.py` |
| Time zones | `time-zones.rkt` | `time_zones.py` |

`io/` — upstream [CSV](https://docs.pola.rs/user-guide/io/csv/),
[Parquet](https://docs.pola.rs/user-guide/io/parquet/),
[JSON](https://docs.pola.rs/user-guide/io/json/) and
[multiple files](https://docs.pola.rs/user-guide/io/multiple/)

| Topic | Racket | Python |
| --- | --- | --- |
| CSV, with the reading options | `csv.rkt` | `csv.py` |
| Parquet | `parquet.rkt` | `parquet.py` |
| JSON and NDJSON, with the reading options | `json-files.rkt` | `json_files.py` |
| Multiple files | `multiple.rkt` | `multiple.py` |

`interop/` — upstream [Arrow producer/consumer](https://docs.pola.rs/user-guide/misc/arrow/) and [Visualization](https://docs.pola.rs/user-guide/misc/visualization/), through `to_list` / `to_dict` / `to_numpy`

| Topic | Racket | Python |
| --- | --- | --- |
| Series to Racket values, iterating, columns | `racket-values.rkt` | `racket_values.py` |
| Numeric buffers (`to_numpy`; the Python side needs numpy) | `numeric-buffers.rkt` | `numeric_buffers.py` |
| Data for a plot | `visualization.rkt` | `visualization.py` |

`data/` holds the small CSV inputs the scripts read; the `io/` and
`time-series/` scripts read the fixtures under `polars/scribblings/data/`,
which the manual uses too.
