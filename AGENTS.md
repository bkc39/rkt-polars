# AGENTS.md

## Project overview

`polars` is a Racket binding to the [Polars](https://pola.rs) DataFrame
library. Racket calls a Rust `cdylib`, `libcompat` (`rust/`, polars crate
**0.55.2**), through `ffi/unsafe`; prebuilt shared objects for Linux x86-64,
Linux arm64 and macOS arm64 ship as the native packages `polars-x86_64-linux`,
`polars-aarch64-linux` (#377) and `polars-aarch64-macosx` (#254), so users
need no Rust toolchain. The
`dtype-decimal` feature is on for Decimal columns, which come from Parquet,
a cast or `str-json-decode`, not from `series`, and because 0.55.2's `sign`
does not compile without it (#106; upstream gates that arm on the feature since
pola-rs/polars#29539, commit c24f464).
`dtype-categorical` carries Categorical and Enum, and `dtype-struct` and
`dtype-array` the nested dtypes, List aside, which needs no feature
(#407); `list_arithmetic` and `array_arithmetic` carry the operators on List
and Array columns (#416), +587,008 B on the x86_64 `dist-linux` build
(80,797,944 B against #439's 80,210,936 B). `rle` carries `rle` and `rle-id`, `extract_groups`
`str-extract-groups`, and `list_to_struct` `list->struct` (#420).
`extract_jsonpath` carries `str-json-decode` (#414), +307,840 B on the x86_64
`dist-linux` build (81,100,408 B against #440's 80,792,568 B); `str-split`, `str-split-exact` and `str-splitn` need no
new feature.
Every IO feature of the crate is on (#176): `csv`, `parquet`,
`json`, `ipc`, `ipc_streaming`, `avro`, `scan_lines`, `decompress` (gzip,
zlib and zstd input) and the cloud sources
`http`, `aws`, `gcp` and `azure`, which bring `cloud`, `async` and the file
cache. The `polars` crate has no `catalog` feature; Unity Catalog is reachable
only through direct `polars-lazy` and `polars-io` dependencies with theirs
(#191 decides). HTTPS is rustls on ring with the system's root certificates
(object_store's `rustls-tls-native-roots`); the `rustls-only` gate
(`scripts/rustls-only.sh`, a flake check and CI's Lint job) fails when
`rust/Cargo.lock` holds OpenSSL or native-tls, which would link the system's
libssl, or aws-lc, rustls' default provider, which is C and assembly built
with cmake. polars' `nightly` feature is on,
as in Python polars' own wheels: its `std::simd` code carries the CSV reader
(a stable build scans nycflights at 2.5× Python). It compiles on the pinned
stable rustc, nixpkgs' at `flake.lock`, with `RUSTC_BOOTSTRAP=1`, which the
flake's build and dev shell and `scripts/build-so.sh` set.
`rust/rust-toolchain.toml` names that release for `scripts/build-so.sh`, and
the `release-toolchain` flake check fails when the two differ. The release
build is rustup's build of the release, whose LLVM can differ from nixpkgs',
so `nix flake check` does not test the shipped code generation. The Linux
builds' manylinux2014 images, x86_64 and aarch64, are pinned by digest in the
script, which runs the one for `BUILD_SO_MACHINE`, or else Docker's machine.
The released
libraries are built with `[profile.dist]` in `rust/Cargo.toml`: release plus
thin LTO, one codegen unit and `opt-level = "s"` for the crates only the cloud
sources reach (#125, #216). The Linux ones are built with `[profile.dist-linux]`,
`dist` with fat LTO, and `scripts/build-so-linux.sh`, which `build-so.sh` runs
in the image, gives their final link alone
rust-lld's `--icf=all` through `cargo rustc`, since a target's `rustflags`
would reach the build scripts too, naming rustc's `gcc-ld` wrapper for
rust-lld, rustc's default linker on x86_64 Linux alone. Against the
release's size gate, GitHub's 104,857,600-byte file limit
(`scripts/release/gates.sh`), an x86_64 `dist-linux` build is 79,977,848 B
since the nested dtypes (#408), whose `dtype-array` feature added 991,872 B
to the 78,985,976 B before them (CI's release builds of the two commits).
Each profile setting's saving was measured against a 78,965,360 B build:
6.2 MB under a thin-LTO `dist` build without the cloud
crates' `opt-level` (fat LTO 4.8 MB, ICF 1.0 MB, the cloud crates 0.9 MB, each
alone). Fat LTO's final step is single-threaded, about 15 minutes and 7 GiB
against 6 minutes and 4.9 GiB thin, whatever the jobs count, which sets only
the dependencies' parallelism; so darwin, whose CI runner has 7 GB and whose
dylib has 33 MB of headroom, stays on `dist`, and ld64 already folds identical
code by default. No other build uses the two profiles. The nix build,
`cargo test` and the bench stay on `release`, because under LTO every test and
example binary links on one core (the nix check went from 30 to 145 minutes on
CI), so the bench measures the release build, not the shipped one. `panic`
stays `unwind`: `guard_panic` depends on it.

Every polars crate comes from the branch `rkt-polars/0.55.2` of the fork
bkc39/polars (#362): `rust/Cargo.toml` takes `polars`, `polars-async`,
`polars-buffer`, `polars-core` and `polars-plan` from it by `git` and one
`rev`, so no polars crate comes from crates.io. The branch is upstream's `0.55.2`
commit, then the crates.io release's `polars-io/src/cloud/options.rs`
(published from a dirty tree, against crates.io's object_store), then one
commit per change. In polars-stream, the streaming CSV source takes a slice
with a comment prefix (#270), slices a CSV scan under `#:ignore-errors`
only after parsing, and a slice from the end of a commented or
`#:ignore-errors` CSV scan is lowered to a buffering slice node above it
(#339, #340), whose cut it corrects: 0.55's node dropped the frames before
the slice's start but still counted them in its stop, so a `(slice lf -k
n)` with `n < k` gave up to `k` rows. `collect` runs polars' default
engine, which cuts a slice above a `filter` itself, so that slice never
reaches the node; Python 1.42.1's `engine="streaming"` sends it there and
returns too many rows. In polars-io, the CSV reader makes an unclosed quote
in a field a parse error (#347), and its line counter skips the comment
lines after its last counted newline before it judges a last line without
a newline (#335; see the `read-csv` facts for all three). Its polars-ops
rechunks a list column once for both its offsets and its values in `is_in`
(#433): upstream took the values unrechunked, so `is-in` against, or
`list-contains` on, a sliced list column of several chunks compared the
wrong rows, as Python 1.42.1 does. Its `list.slice`, `head` and `tail`
(polars-expr's `dispatch/list.rs`, polars-ops' `slice_broadcast_list`) make
a null offset or length a null row in a chunk of any length, and keep the
element dtype when no row has a list (#430): upstream, and Python 1.42.1,
take a one-row chunk's null length for the whole list and refuse its null
offset. For the `arr-` and `struct-` functions (#436), polars-compute's
`fixed_size_list` get kernels and polars-ops' array `min_max` mask null rows,
so `arr-get`, `arr-first`, `arr-last`, `arr-min` and `arr-max` give null
under a null row from a join or `when` (A1), where upstream read the values
beneath it; `array_slice` keeps the logical dtype under `#:as-array` (A5),
where upstream gave a date or category back physical; `is_in_null` gives
null for a null row at the frame's length (L1), where upstream answered
false or dropped the row; and struct `rename_fields` with the wrong number
of names is a `SchemaMismatch` error (polars-plan and polars-expr), where
upstream dropped or kept fields silently. The fork's `arr.to_struct` with
fields raises on a count mismatch too, where upstream warned; nothing binds
it yet. polars-json's struct and fixed-size-list serializers read null
rows from the same offset as their values, so `struct-json-encode`,
`write-json` and `write-ndjson` of a sliced List of Arrays or of Structs
put nulls on the right rows, where upstream and Python 1.42.1's
`json_encode` read them from row 0; and `from_aligned_values` builds a
width-0 Array from the physical dtype, so `arr-eval` over a width-0 date or
categorical array no longer panics. For #428, #430 and #436 the fork also
fixes the following. polars-core's `explode` keeps each row's own values
when exactly one of `#:empty-as-null` and `#:keep-nulls` is off, raises
"matching element counts" for a null beside an empty list there, and keeps a
width-0 Array's rows. The list kernels order a Categorical's `min`/`max` by
name. `contains` of a nested item beside a null row, and of a null one-row
item under `#:nulls-equal #f` (all null), no longer panics, and neither does
`get` at -2^63. `list-join` broadcasts a one-row list over its separators.
The array kernels read `arr-min`/`arr-max` of strings, dates and bools
through the list kernels, give a width-0 `sum`/`min`/`max`, keep null rows
under `#:as-array`, and `reverse` any Array. `arr-get` takes a null index as
null, and an index past 2^63-1 is still out of bounds. An empty gather from
a stacked Array column keeps its dtype (upstream 816ca806, cherry-picked).
polars-json refuses a Binary field instead of panicking. `struct-field` and
`struct-unnest` no longer panic on a field literally named `*` or `^...$`;
`"*"` is still the wildcard. For #414, polars-ops' `json_decode` (F-J1)
checks that it gives one row per row: upstream parses the rows joined as one
JSON array, so a row `1,2` becomes two rows, torn rows `"a` and `b"` join
into one with the rest shifted, a blank row disappears, and the text after a
raw NUL byte is dropped, as in Python 1.42.1. A row with a top-level comma,
an unbalanced bracket or quote, no value, or a raw NUL byte (fork 080ab4b)
raises "row i is not a single JSON value", `i` counting the rows of the
column the expression is given (after a filter, the rows kept); other text
that is not one value, such as `1 2`, raises simd_json's own message, whose
`character N` counts into the joined `[r0,r1,...]` buffer. For #444,
`Expr / Expr` (`RustDivide`) of two structs is true division (polars-plan's
`schema.rs`, polars-expr's `binary.rs`), where upstream floors integer
fields; `TrueDivide`, which Python's `/` builds, is upstream's. For #446,
polars-compute's `f64_to_dec128` (F-D1) checks the scaled value against the
precision: upstream, and Python 1.42.1, check the unscaled one, so a float
between 10^(p-s) and 10^p decoded to a decimal outside its precision, and a
non-strict cast of it raised for the whole column instead of giving null.
A cast between List and Array, or of a flat column to a List, casts the
leaves logically and then changes the container (polars-core's `cast.rs`):
upstream, and Python 1.42.1, cast them to the physical type and relabel the
result, so `(1 2)` became `#(1/10 1/5)` at `(array (decimal 5 1) 2)`, and an
integer column cast to `(list date)` a `(list int32)`.
The strict-cast check nulls the elements an Array keeps below a null row
before it compares, and skips the null rows of lists whose offsets differ
(polars-compute's `find_validity_mismatch.rs`): upstream reports such a row
as a failed conversion, or panics.
For #431, `list.agg` (and `arr.agg`) of a literal gives one value per list
(F-A1, polars-expr's `eval.rs`), where upstream gives one per element or
panics; `deposit` puts null rows back in a Null (F-A2) and a Struct (F-A3)
column, where upstream panics; `diff` with `'drop` past a series' end drops
every element (F-A4), where upstream raises; and `list.diff` gives the dtype
its schema names for an all-null, empty or Decimal column (F-A5).
For #40, a rolling or ewm expression works inside a group (`over`, `agg`,
`list-eval`). A dynamic window's groups are marked as overlapping whenever
they do, `rolling` looks behind only when the offset is minus the period, an
empty frame's boundary columns keep their dtype, and `#:every` must be at
least one unit of the index. Durations are checked: one longer than a date
can move is refused when parsed, adding or truncating past the range of the
column's unit is an error, and a range or a grid of windows ends there.
Upstream wraps around, loops or panics on each. Its
polars-expr and polars-parquet also carry upstream fixes (the `SortExpr` and
`write-parquet` facts). The `polars-fork` flake check holds `Cargo.toml` and
`Cargo.lock` to the one rev, and `polars/native-libs/BUILDING.md` has the
mechanics.

The published package is the **`polars/` subdirectory** (the catalog source is
this repo with `?path=polars`). Package metadata lives in `polars/info.rkt`,
not the repo root, and anything the docs need at build time (fixtures, helper
modules) must live under `polars/` or the catalog's doc build cannot see it.

The manual (`polars/scribblings/`) is published at
docs.racket-lang.org/polars. The package build server rebuilds it from the
catalog's source for `polars`, a `#v<version>` tag, on its own cycle,
roughly daily, not on each merge.

## The three layers

1. **Raw FFI**, under `polars/private/`:
   - `foreign.rkt` (series, dataframe, IO), a facade over `compat-ffi.rkt`
     (`define-compat`, string blocks, C strings), `compat-dtype.rkt` (the C
     dtype struct and its tags), `compat-opt.rkt` (`polars-null`, the
     optional-value structs), `owned.rkt` (the owned pointer types),
     `reason.rkt` (failure reasons, `define-reasoned`), `warnings.rkt`
     (Polars' warnings), `series-core.rkt` (names, dtypes, casts), `series-new.rkt` (constructors),
     `series-ref.rkt` (reads, copies), `series-ops.rkt` (operators,
     reductions, reshapes), `dataframe-core.rkt` (shape, columns, printing)
     and `dataframe-ops.rkt` (sorts, group-bys, joins, pivots);
   - `expr.rkt`, a facade over `expr-core.rkt` (columns, literals),
     `expr-ops.rkt` (operators, null and math functions), `expr-select.rkt`
     (membership, gathers, sorts, slices), `expr-list.rkt` (the `list-`
     namespace and `element`), `expr-array.rkt` (the `arr-` namespace),
     `expr-struct.rkt` (the `struct-` namespace), `expr-selectors.rkt`
     (the selectors and their set operations), `expr-names.rkt` (the
     renames; `name-maps.rkt` keeps their procedures), `expr-str.rkt`,
     `expr-dt.rkt` and `lazyframe.rkt` (plans);
   - `dtype-spelling.rkt`, the dtype spellings `series #:dtype` and `cast`
     take (`dtype-spec?`, `flat-dtype-spec?`, `nested-dtype-spec?`,
     `normalize-dtype`); `expr.rkt` re-exports `dtype-spec?` through
     `expr-core.rkt`, `foreign.rkt` neither;
   - `dtype-text.rkt`, the printer and reader of a nested dtype's text
     (`dtype->text`, `text->dtype`), the form in which one crosses;
   - `bulk.rkt`, the column copies behind `series->list`,
     `in-dataframe-rows` and their siblings, flat and nested (a List or
     Array as offsets plus its inner series, a Struct as its fields' frame
     plus validity).

   A facade is one `define-facade` (`facade.rkt`) and defines nothing: it
   re-exports its parts, and its `internal` submodule its parts' `internal`
   submodules, less an `except-in` of a part and the names it lists under
   `#:hide` and `#:hide-internal`. A test in `polars/tests/resource.rkt`
   holds each facade's exports to its parts'.

   `define-compat` (`compat-ffi.rkt`, which `expr-core.rkt` re-exports)
   binds a C symbol; the Racket name is the symbol with `_` → `-`, or an
   explicit `#:c-id`. The procedure it binds, after its `#:wrap`, is renamed
   to the Racket name once, at definition (`procedure-rename`), so its
   `object-name` and the arity error of a call name the binding, never the
   C symbol. A ctype's own conversion error still names the C symbol
   (`dataframe_column_name_v2: given value does not fit primitive C type`),
   so a public binding that takes a primitive argument takes a contract,
   as `dataframe-column-name` takes `size/c`. Bindings whose Racket name
   carries a `/raw` or `/c` suffix are wrapped by a checking function of
   the plain name, except the `series-ref-<type>/raw` readers, which carry
   an index contract and which `series-ref` reads through unchecked.
2. **Monomorphic** — `series-sum-i32`, `dataframe-select-exprs`, `expr-gt`,
   `expr-str->date`: one binding per operation and dtype. Those the
   reference's `Low-level API` section documents are exported, by the public
   module `polars/ffi` (`polars/ffi.rkt`), but not the surface users write.
3. **Generic / fluent** — `polars/private/generic/*.rkt`, aggregated by
   `generic.rkt`, re-exported by `main.rkt`. This is the surface: `series` and
   `dataframe` wrapper structs with `prop:custom-write`, and verbs that
   dispatch at runtime on series / dataframe / expression / plain value. The
   operators `+ - * / > < >= <= = and or not xor when abs round floor sqrt exp
   log filter sort min max first last reverse list-tail` **shadow
   `racket/base`** and fall back to it on plain values. `~>` from `threading`
   is re-provided so `(require polars)` is enough. `read-json` / `write-json`
   keep Python's names (owner's decision, 2026-10-07), which the `json`
   library also provides: `(require polars json)` fails with "identifier
   already required", and `(prefix-in js: json)` or `(except-in json
   read-json write-json)` is the fix the docs give. `element` (#412) clashes
   with the `element` of `xml` and of `scribble/core` the same way, and
   `(except-in xml element)` is its fix; `list->array` (#413) clashes with
   `math/array`'s, and `(except-in math/array list->array)` is its fix;
   `field` (#419) clashes with `racket/class`'s: the reference's "Shadowed
   bindings" gives the fixes.

   `polars/selectors.rkt` is the public module for Python's
   `polars.selectors`, apart because its names collide with
   `racket/base`'s and `polars`'; the docs and tests require it as
   `(prefix-in cs: polars/selectors)`, and its manual entries are written
   under that prefix. A selector is an `expr` whose `selector?` field is set
   by `as-selector`; every other constructor leaves it unset, which is what
   makes `and`, `or`, `xor`, `not` and `-` set operations between two
   selectors and element-wise everywhere else. A new entry returning a
   selector is a `define-selector-entry`.

- **Layer 1 never requires layer 3.** No module directly under
  `polars/private/` but `generic.rkt` requires `generic.rkt`, a module under
  `polars/private/generic/` or `polars` (`main.rkt`, which re-exports them),
  by `require`, `local-require`, `lazy-require` or a `dynamic-require` of a
  literal path: a test in `polars/tests/resource.rkt` reads each module as
  data and resolves each path it names.

`main.rkt`, `selectors.rkt` and `ffi.rkt` each `provide` an explicit list, never
`all-from-out`. `polars/tests/main.rkt` reads the manual's `.scrbl` files as
data, attributing each entry to its part's `defmodule` or
`declare-exporting`, and fails on an export of any of them without an entry
there, an entry none exports, or a name with two entries; so every entry
is written out, never generated by a macro. The same file splits each
module's exports by `module->exports`: the syntax exports are the macros it
lists (`and`, `or`, `when`, `define-enum`, threading's four forms, the
`gen:` interfaces and `dataframe`, a macro whose bare identifier is its
procedure) and the contracted procedures; every other export is a
procedure but `polars-null`. It holds every exported procedure, a
contracted one included, to its exported name as its `object-name`, with
no exceptions (#323), and neither module to any `polars:` name: the
shadowing operators have no `polars:+` or `polars:abs` alias. A binding
exported under another name than its definition's is a named `define`,
never `(define name other)`.

A pipeline reads as `(~> df (filter (> (col "v") 15)) (group-by "g") (agg (sum "v")))`.
Every fluent verb takes the frame — or the expression — as its **first**
argument so it threads; a bare column-name string is accepted wherever an
expression is and is lifted with `col`.

### Adding a fluent verb

Imitate the neighbouring module in `polars/private/generic/`. `->col-expr`
(in `generic/expr-util.rkt`) does the name-or-expression lift; `define-expr-unop`
and `define-math-unop` generate the two common unary shapes. A new name is
added to the module's `provide`, the list in `generic.rkt` and `main.rkt`'s
`provide`, and it
gets a `@defproc` with a live example in `polars/scribblings/reference.scrbl`,
guide coverage and a numbered example in the same change (see
Documentation). Tests go in the module's file under `polars/tests/`, or its
inline `test` submodule until #256 moves it (see Verification). Contracts go
in the module's `contract-out`, never as `unless`+`error`: `generic/meta.rkt`
is the shape; the older modules predate it and still rely on `->col-expr`'s
`error`.

### Macros

`define-syntax-parse-rule`, or `define-syntax-parser` for several clauses;
never `define-syntax-rule` or `syntax-rules`. Put a syntax class on each
pattern variable (`name:id`, `op:expr`). Require the whole of
`syntax/parse/define`: it also provides the syntax classes, and with only an
`only-in` of `define-syntax-parse-rule` an annotation fails with "not defined
as syntax class" (a `define-syntax-parser` clause also needs `(for-syntax
racket/base)` for `#'`). `define-syntax-parse-rule` leaves each expansion at
the template's source location, where `define-syntax-rule` moved it to the
use site; a macro whose location shows (a rackunit helper, a template that
is a `lambda`) is a `define-syntax-parser` clause returning
`(syntax/loc this-syntax ...)`. The `no-syntax-rule` gate rejects both old
forms; the `resyntax` gate's suite rewrites the ones it can.

Three macros cover the nested namespaces. `define-reasoned-expr`
(`expr-core.rkt`, internal) binds a reasoned entry and provides its `/who`
variant from the module's `internal` submodule, so a namespace's module
requires that submodule whole; `define-unary-exprs` binds several
one-argument ones at once, as `expr_list_len` or `expr_arr_sum`.
`define-column-op` (`generic/expr-util.rkt`) defines a namespace function
whose first argument is a series, an expression or a column name: the body
sees `e`, the argument as an expression, and `who`, the function's name. On a
series it calls `(on-series who s build)` with the body as `build`, a
procedure of `e`; `on-series` is `#:series`'s, by default
`series-through-expr`, which runs `build` over the series as a one-column
frame. The contract alone decides whether a function takes a series:
`column/c` does and `col-expr/c` does not. `define-column-unops` defines
several one-argument ones at once.
`define-nested-namespace` (`generic/nested-namespace.rkt`) defines and
provides, under its prefix, the functions `list-` and `arr-` share, from the
prefix's `expr-<prefix>-.../who` entries; `#:eval` and `#:eval-to-list` give
the evaluation `-reverse` and `-unique` run over `(element)`.

### Adding an FFI entry point

Rust side: `#[no_mangle] pub extern "C"`, in the module for its family under
`rust/src/`; the `expr_unop!` / `expr_binop!` macros in `rust/src/expr/macros.rs`
cover the common expression shapes. `cargo fmt` before committing — CI checks
it. Racket side: `define-compat` with `#:c-id`.

## Ownership across the boundary (invariants)

- A binding declared `-> _Series-ptr` / `_DataFrame-ptr` / `_Expr-ptr` /
  `_LazyFrame-ptr` takes `#:wrap (allocator <type>-drop)`, which registers
  the release.
- **A binding that can return NULL is declared `-> _X-ptr/null` with
  `#:wrap (allocator <type>-drop)`** (`expr-exclude`, `expr-dtype-col`).
  `allocator` skips a `#f` result, so the wrapper sees `#f` and raises. The
  non-null `_X-ptr` type itself raises a useless `argument is not non-null`
  error on NULL, before any reason can be reported. Never `cast` +
  `register-finalizer` by hand: that breaks the pairing with the
  `deallocator`-wrapped `<type>-drop/raw`, which `<type>-drop` wraps,
  refusing a dropped value, so an explicit drop frees twice (#47). A
  wrapper reads the reason of an entry point that records one through
  `call/foreign-error`; #320 retired `allocator/or-fail`, which raised
  `who: operation failed` over any reason. Four wrappers still read `#f`
  from an entry point that records none and raise a text of their own
  (#353): `dataframe-new` and `expr-dtype-col` (`operation failed`),
  `expr-sort` and `expr-sort-by`. A test in
  `polars/tests/foreign.rkt` reads every `define-compat` under
  `polars/private` and `polars/tests` and fails on one of these four result
  types without `allocator` and its drop, or on a `_pointer` result.
- The `series`, `dataframe` and `lazyframe` wrappers carry
  `prop:owned-pointer`, so `series-drop` and its siblings given a wrapper
  release the pointer the allocator registered, once. A new wrapper struct
  around an allocated pointer needs the property too.
- `define-owned-cpointer-type` defines each of the four pointer types
  (`_Series-ptr`, `_DataFrame-ptr`, `_Expr-ptr`, `_LazyFrame-ptr`), its
  predicate and its drop around the `-drop/raw` `define-compat` it is given,
  which stays a subform so the ownership audit reads it. A drop retags the
  pointer, which the raw value and every wrapper of it share. The predicate
  still accepts a retagged pointer, as `port?` accepts a closed port, so every
  contract and dispatch passes it on to the conversion into Polars, which
  refuses it on its failure path: the live path costs nothing, a later use
  raises `series: series has been dropped` (`expr: expression has been
  dropped`; the kind is the `who`, since no verb is known there), a second
  drop raises under the drop's own name, and the native release still runs
  once (#131). The check is made as a call converts its arguments, inside
  `call/foreign-error`'s `call-as-atomic` for a reasoned call and outside
  any atomic region otherwise, so a drop must not run while another thread
  uses the same value: a drop between the conversion and the native call of
  an unreasoned one frees memory the call then reads.
- Strings from Rust come back as a block (`str_out` / `str_list_out`,
  `rust/src/ffi/strings.rs`). A block is native-endian 64-bit words, and
  word 0 is its size in words. A single string has its UTF-8 length in word
  1 and its bytes from word 2. A list has its count in word 1, `count + 1`
  offsets from word 2, and then the bytes. `_rsstr` and `_rsstr-list`
  (`compat-ffi.rkt`) read a block by length, so a NUL in a name, a reason or
  printed text survives. They free it at once through `str_block_drop`, in
  atomic mode, so a thread killed during the read is killed after the free.
  NULL reads as `#f`. `str_block_drop_count` counts the releases. No export
  returns a C string: `rust/src/tests/c_strings.rs`, on the guard audit's
  walk, fails on one.
- **Failure reasons travel out of band** (#45): an entry point that can fail
  calls `clear_last_error()` on entry (the shared `write_frame`,
  `collect_frame` and `scan` helpers do it) and records the **cause alone**;
  the Racket wrapper names the operation and the path. Racket reads it with
  `call/foreign-error`, which makes the call and reads the reason inside one
  `call-as-atomic` (given no format, the reason alone follows the verb;
  `call/polars-reason` is that call). `define-reasoned` binds a public name,
  keyword formals allowed, over `call/foreign-error`, with optional `#:ok?`
  and `#:result`, and a `name/who` variant taking the verb, named by
  `#:who-variant` (as for the series operators) or else hidden. Its binding is
  a `define-compat` subform, or a `_fun` type ending in `_Series-ptr/null` or
  `_DataFrame-ptr/null`, from which it makes a hidden `name/raw` with that
  type's `allocator`, at `#:c-id` or else the name with `_` for `-`;
  `define-reasoned-expr` (`expr-core.rkt`) does the same for a type ending in
  `_Expr-ptr/null`. The slot
  is per OS thread and every Racket thread in a place shares one. Only wrap an
  entry point whose Rust side participates — today the `dataframe_read_*` /
  `dataframe_write_*` IO entry points, the `scan_*` family,
  `lazyframe_collect`, `lazyframe_explain_v2`, `dataframe_to_string_v2`,
  `expr_to_string_v2`, `series_cast`, `dataframe_pivot_v2`,
  `dataframe_unpivot_v2`, `dataframe_unpivot_only`,
  `dataframe_sort_with_options_v2`,
  `series_sort_with_options`, `series_new_str_packed`, the nested constructors
  (`series_new_list`, `series_new_array`, `series_new_struct`), the `_v2`
  constructors (`series_new_<dtype>_v2` and `series_new_opt_<dtype>_v2` over
  the ten numeric dtypes, `bool` and `ymdhms`, and `series_new_null_v2`),
  `series_enum_categories_v2`, `expr_lit_temporal_v2`, `expr_lit_scalar`,
  the three that take
  a dtype's text (`series_cast_text`, `expr_cast_text`,
  `expr_dtype_col_text`), the selectors (`expr_cols`, `expr_dtype_cols`,
  `expr_exclude_selector`,
  `selector_{by_name,by_index,matches,dtype_family,list,array,datetime,duration,combine}`),
  the nested copies and cell text
  (`series_copy_list`, `series_copy_struct`, `series_cell_text`), the nested
  verbs (`lazyframe_explode`, `lazyframe_unnest`, `expr_explode`,
  `expr_implode`, `expr_as_struct`, `expr_concat_list`, `series_explode`,
  `series_implode`), the list namespace (`expr_element`,
  `expr_list_{eval,agg,item,len,sum,mean,min,max,median,std,var,arg_min,arg_max}`,
  `expr_list_{get,slice,tail,shift,diff,contains,sort,join}`)
  and the element reductions it is composed with (`expr_unique`,
  `expr_bool_any`, `expr_bool_all`), the array namespace
  (`expr_arr_{len,sum,mean,min,max,to_list,get,slice,tail,contains,sort,join,eval,agg}`
  and `expr_list_to_array`), the window (`expr_over_with_options`), the renames
  (`expr_name_{prefix,suffix,replace,to_lowercase,to_uppercase,map,map_fields}`,
  `expr_named_as`, `name_map_next_owner`, `name_map_take_dropped`,
  `name_map_answer`, `name_map_take_wanted`, `lazyframe_probe_names`),
  the struct namespace (`expr_struct_field`,
  `expr_struct_field_by_index`, `expr_struct_rename_fields`,
  `expr_struct_json_encode`), the struct results (`expr_value_counts`,
  `expr_rle`, `expr_rle_id`, `expr_str_extract_groups`,
  `expr_list_to_struct`), the string splits and JSON decode
  (`expr_str_split`, `expr_str_split_exact`, `expr_str_splitn`,
  `expr_str_json_decode`, and `series_str_json_decode`, which infers),
  the rolling and exponentially weighted functions (`expr_rolling`,
  `expr_rolling_by`, `expr_ewm`, `expr_ewm_mean_by`),
  the windows on an index column (`expr_rolling_index`,
  `lazyframe_group_by_dynamic`, `lazyframe_rolling`), `dataframe_upsample`,
  `expr_meta_output_name_v2`, the series-by-series
  operators (`series_add`, `series_sub`, `series_mul`, `series_div`,
  `series_mod`, `series_eq`, `series_ne`, `series_gt`, `series_ge`,
  `series_lt`, `series_le`, `series_and`, `series_or`, `series_xor`,
  `series_not`), the scalar operators
  (`series_{add,sub,mul,div,mod}_{i32,i64,u32,u64,f64}` and
  `series_{lt,le,gt,ge,eq,ne}_{i32,f64}`), the reductions
  (`series_{sum,min,max,mean}_<dtype>_v2` over the ten numeric dtypes,
  `series_n_unique_v2`, `series_std_v2`, `series_var_v2`,
  `series_quantile_v2`), which mark a failure in the result (`valid` -1, or -1
  for `series_n_unique_v2`) and are read with `#:ok?`, the series and frame
  reshapes and masks
  (`series_{head,tail,slice,reverse,drop_nulls,unique,is_null,is_not_null}`,
  `dataframe_{head,tail,slice,filter,unique,drop_nulls,with_column}`),
  `dataframe_vstack`, `dataframe_hstack`, `dataframe_join_v2`,
  `dataframe_join_asof_v2`, `dataframe_join_asof_options_v2`, every other
  entry point that takes a `_str` or `_str-list` block (`series_rename_v2`,
  `dataframe_select_v2`, `dataframe_drop_columns_v2`, `dataframe_rename_v2`,
  `dataframe_column_v2`, the five `dataframe_group_by_*_v2`,
  `lazyframe_sort_with_options_v2`, `lazyframe_sort_by_exprs`,
  `lazyframe_join_v2`, `expr_col_v2`,
  `expr_lit_str_v2`, `expr_alias_v2`, `expr_exclude_v2`,
  `expr_str_to_date_v2`, `expr_str_to_datetime_v2`, `expr_str_to_time_v2`,
  `expr_dt_strftime_v2`), the three Enum entry points (`series_cast_enum_v2`,
  `expr_cast_enum_v2`, `expr_dtype_col_enum_v2`) and the nine that take a time
  zone's name (`series_cast_datetime_tz`, `expr_cast_datetime_tz`,
  `expr_dtype_col_datetime_tz`, `expr_lit_datetime_tz`,
  `series_dt_convert_time_zone`, `series_dt_replace_time_zone`,
  `expr_dt_convert_time_zone`, `expr_dt_replace_time_zone`,
  `expr_str_to_datetime_tz_v2`) — or it attaches a stale reason from an
  unrelated call. A fluent verb that diagnoses a refusal itself (`ref`,
  `drop`, `with-column` and `rename` on a frame) passes `#:problem`, a thunk
  giving its diagnosis or `#f`, to the `name/who` variant: on a failure the
  diagnosis is raised as `exn:fail:contract` under the verb, and otherwise the
  respelled reason, as for any call. `call/foreign-error` also respells the
  Python keyword names in Polars' "You might want to try" hints (`null_values`
  → `#:null-values`, `missing_columns='insert'` → `#:missing-columns 'insert`,
  `ambiguous` → `#:ambiguous`, ...; `non_existent='null'` becomes
  `dt-replace-time-zone`'s `#:non-existent 'null`, since `str->datetime` and
  the other verbs that can raise it lack the keyword, `strict=False` →
  `#:strict #f`, `str.strptime` → `str->date` or `str->datetime` with a
  `#:format`) and in the JSON readers' advice to increase
  `infer_schema_length` or give a schema. It drops the `LazyFrame.` names
  from the duplicate-name and multiple-predicate messages, and turns
  `all_horizontal` into `all-horizontal` or `any-horizontal`. It drops the multi-file scan's hints
  to pass `extra_columns` or a schema and to pass `cast_options`, which the
  bindings lack, and the hint to set `POLARS_IGNORE_TIMEZONE_PARSE_ERROR`: the
  nine take a zone's name through `named_time_zone`, which checks it with
  `TimeZone::validate_time_zone` after `opt_try_new`, and only `opt_try_new`
  reads that variable, so setting it changes nothing here.
- **A polars panic becomes the failure reason, not an abort.** A panic that
  unwinds out of an `extern "C"` function aborts the Racket process, and
  polars panics on some inputs where it could return an error (crate 0.41.3
  did so on a nulls-last boolean sort and a null-dtype `arg_sort`; 0.55.2
  does neither, and `rust/src/tests/crate_sort.rs` pins that, so the sorts
  call the crate directly).
  An entry point that runs polars on caller data wraps that work in
  `guard_panic` (`rust/src/ffi/errors.rs`), which records
  `polars panicked: <cause>` as the reason and returns NULL. The panic hook
  stays quiet for a panic on a thread inside a guard, or on a polars worker
  (a rayon thread, polars' async executor or a tokio thread) while any
  guard runs, so a caught panic prints nothing to stderr; every other panic
  reaches the previous hook. The worker test is process-wide, which assumes
  one place calls polars: while a guard runs in one place, a panic on a
  worker from an unguarded entry point in another prints nothing and then
  aborts. #129 guarded the eager compute entry points; whether a `builder`,
  `constructor` or `accessor` entry point runs polars on a worker is not
  checked, and some do (`series_copy_cat` casts its codes). A
  streaming task that panics after an earlier error cancelled it is dropped
  with its payload, so the reason is that error's and the panic prints
  nothing. 0.41.3 aborted Racket on a Parquet Categorical or Decimal column
  (#93), a `scan-csv` that reads the header (`#:schema-overrides`) aborted it
  on a compressed file (#177), and printing, a `cast` to a string, `pivot` and
  `unpivot` did on a date or datetime outside chrono's range (#141). Which
  entry points are guarded is the audit's to say, not this file's:
  `rust/src/tests/guard_audit.rs` parses every file under `rust/src` with
  `syn`, expands the crate's own `macro_rules!` invocations (nested ones
  too; a repetition, an unknown macro wrapping an export, or a recursion
  past depth 32 is a failure), and takes every function with `no_mangle` or
  `export_name` (bare or under `unsafe(...)`) and a non-Rust ABI as an entry
  point. One is guarded when the value its body returns flows from a call to
  `guard_panic` or to a guarding helper: the body's tail is such a call, a
  method call on one, a call or method call taking one (or a closure whose
  body is one) as an argument, a `match` on one, or a local bound to one by
  `let`; a helper is guarding when every function of its name is guarded in
  that sense. It does not check what runs before the guard or in an adapter
  after it. A second walk holds every guarded entry point to clearing the
  last error before anything that can return (#291): its body opens with
  `clear_last_error()` or a call to a helper that does (`boxed_result`,
  `scalar_result`, `write_checked_frame`, ...), whose arguments cannot
  return, after nothing but `let`s that cannot return (no `else`, `?`,
  `return` or macro, whose expansion it does not read). Every other entry point is listed in `rust/src/tests/unguarded.txt`,
  one `name class` per line: `drop` and `count` (which must be the `_drop`
  and `_drop_count` names), `accessor`, `builder`, `constructor` and
  `error`. The audit fails on a stale or misclassified line, so guarding an
  entry point means deleting its line.
- `dataframe_drop_count`, `expr_drop_count`, `lazyframe_drop_count` and
  `series_drop_count` count native releases; the reclamation tests assert on
  them because Racket cannot otherwise observe a native free
  (`polars/tests/foreign.rkt` has a case for each Series- and
  DataFrame-returning binding but the file readers, `tests/bulk.rkt` one for
  `series_copy_cat` and the nested copies, and `tests/expr.rkt` one for each
  plan helper), and
  pairing tests check that an explicit drop, of a pointer or a wrapper,
  releases it exactly once.
- The bulk copies (`series_copy_*`, `series_copy_as_f64`) write into memory
  Racket allocated: a raw buffer of the column's native type (bound with
  `with-raw-buffer`, freed when the conversion's extent exits), byte strings,
  and the `f64vector` a caller gets back. `in-dataframe-rows` binds one raw
  scratch buffer per block of rows, 16 bytes a row, which holds what any dtype
  needs, and each column's copy reuses it in turn: a `with-raw-buffer` costs a
  finalizer registration, several microseconds, which a buffer per column
  would pay for each column of each block. `series_copy_cat` also returns the
  copy's category strings as a new series, held with `with-release` while the
  conversion reads them. A nested read (`series_copy_list`,
  `series_copy_struct`) allocates its own offsets buffer, never the row
  scratch, and releases every inner series and field frame with
  `with-release` before it returns or raises. The byte strings and the
  `f64vector` may move: those bindings are never `#:blocking?`. Every destination travels with its
  length, Rust checks the rows it writes against it, and a refused copy writes
  nothing.
- **Strings cross into Rust in one allocation, never as `(_list i _string)`.**
  That type turns each element into a fresh byte string and stores its
  address in an array the collector does not trace, so a collection while the
  array fills moves or frees the strings already stored, and Rust reads stale
  memory (#143: wrong values from about 300,000 strings, an abort at a
  million).
  - A string series is the bulk copy in reverse: `series-new-str` passes one
    UTF-8 byte string, row offsets in a `with-raw-buffer` and a validity byte
    string to `series_new_str_packed`, which checks every offset against the
    buffer and a character boundary. The byte strings may move, so the
    binding is never `#:blocking?`.
  - A name, a list of names (`by`, `on`, `#:columns` of `dataframe-select`,
    ...) and a `lit` string cross as an argument block in the result blocks'
    layout: `_str`, `_str/null` and `_str-list` (`resource.rkt`). The block is
    `'atomic-interior` and holds no address, so a NUL in a name survives every
    lookup (`ref`, `col`, `select`, `drop`, `sort`, `join`, `pivot`, ...), and
    a name read back finds its own column, never one named by its prefix
    (#165).
  - Each element is `utf-8-name/c` (`resource.rkt`): a string (as UTF-8), or
    a byte string or path that is UTF-8 (#248). The syntax refuses any other
    value under its own name, before any call, so every public verb that
    takes a name contracts it with `utf-8-name/c` (`series`, `rename!`, the
    `series-new-*` constructors, ...) and the error names that verb.
    `_str-list` passes NULL for `'()`.
  - Rust's `str_arg` / `str_list_arg` check every bound against the block's
    size, the offsets' order and every element's UTF-8. The v2 entry points
    that take them record the cause and fail, so a malformed block is an
    error, never a read past the block. Those that run polars code on caller
    data share `boxed_result` / `scalar_result` (`rust/src/ffi/results.rs`);
    a builder or accessor that runs none uses `boxed_unguarded`.
  - The numeric, Boolean, Null and `ymdhms` `series-new-*` constructors call
    `_v2` symbols that take no name, and `series_new_str_packed` takes the
    constant empty name; the wrapper renames the fresh series with
    `series_rename_v2`. The old symbols, which take a name, stay exported.
  - `series-eq-str` and `series-ne-str` compare against a one-row String
    series through `series_eq` / `series_ne`, so they take what `=` takes
    beside a series: a Categorical or Enum operand compares by value (a value
    outside an Enum's categories is `#f` for `series-eq-str`), and a
    `polars-null` right-hand side gives a null on every row.
  - These are `_fun` argument syntaxes, not ctypes, because a callout retains
    the values it is given and not what a ctype converts them to: as a ctype
    the block could be freed by a collection during a `#:blocking?` call or a
    callback.
  - The IO verbs' names and string keywords cross as blocks too.
  - `series-ref` reads a String value by length, through `series_copy_str`,
    and a Categorical or Enum value as one block, through `series_ref_cat`,
    so a NUL a value holds survives. An Enum's categories are read in one
    `series_copy_str` over the categories series.
  - Enum categories cross as one `_str-list` block, so a categorical or Enum
    value or category may hold a NUL, as in Python.
  - A `strptime` or `strftime` format (`str->date`, `str->datetime`,
    `str->time`, `dt-strftime`) crosses as a `_str/null` or `_str` block, so
    it keeps a NUL, as in Python, and so do `write-csv`'s `#:date-format`,
    `#:datetime-format` and `#:time-format`. A zone's name with a NUL is a
    contract error (see the zoned datetime fact).
  - A C string still crossing is `_c-string` / `_c-string/null`
    (`compat-ffi.rkt`), which refuse a NUL: a path, a zone's name, the
    `#:ambiguous` / `#:non-existent` names and the String constructor's
    empty name.
  - A test in `polars/tests/resource.rkt` reads every module under
    `polars/private` and `polars/tests` as data and fails on a
    pointer-holding ctype (`_string`, `_bytes`, `_path`, `_file`, `_symbol`,
    `_gcpointer`, `_racket`, their `/` and `*` variants, or a name `define`d
    as one, directly or through `make-ctype`) as the element of a `_list` /
    `_vector` / `_ptr` in mode `i` or `io`, of an `_array`, `_array/list`,
    `_array/vector`, `_box` or `_list-struct`, as a `define-cstruct` field
    or a `define-compat-opt` value, or in `define-series-constructors`. It
    also fails on a `define-compat` in `polars/private` whose result is `_string`, `_string/utf-8` or
    `_string*/utf-8`, and on a `_fun` or a `define-series-constructors` there
    naming `_rsstring` or `_c-string-result`, the C-string result type #165
    retired, `_string-list`, the `const char **` table #165 retired, or any
    other C-string ctype (`_string`, `_string/locale`, `_bytes/nul-terminated`,
    `_path`, `_symbol`, ..., or a name `define`d as one) but `_c-string` and
    `_c-string/null`.
  - `rust/src/tests/c_strings.rs`, on the guard audit's walk of the exports,
    holds the Rust side: no export takes or returns a pointer to `c_char`,
    directly or through a `type` alias, but the C strings it lists, and only
    the modules it lists name `CStr`. Each rule has planted offenders and
    fails on a stale exemption.
- **A scoped native resource is never paired by hand.** A buffer or owned
  result used only for the length of a computation is bound with
  `with-raw-buffer`, `with-release`, `with-releases` for a list acquired by
  a `for` loop, or `with-release-pool` for the values a computation hands to
  the procedure it binds (`polars/private/resource.rkt`), which expand into
  `dynamic-wind`, so the release runs on return, raise and escape (a raise
  part way through a `with-releases` loop releases what it acquired, and a
  release that raises does not stop the others, as with nested
  `with-release`s); the buffer's finalizer backs up a thread killed inside
  the extent. Each clause's acquire sees the bindings outside it, as `let*`
  does; its release sees the name bound to what the acquire returned, and
  that value is the one released. `with-release`,
  `with-releases` and `with-release-pool` are one-shot, through one helper
  (`one-shot-binding`), and `with-raw-buffer` is a `with-release`:
  the name each binds (a `with-releases` list, a `with-release-pool`
  procedure) is `#f` once released, and the extent is entered once: a
  continuation that re-enters it raises under the form's name. A
  `with-release-pool` procedure that escaped its extent raises when called
  after the release, so no value it is handed goes unreleased. A value that
  may or may not be owned (a variadic operator's
  running result) is released with `drop-owned` (`expr-core.rkt`), which
  dispatches on the four pointer types' predicates and ignores any other
  value; a pointer already dropped raises under that type's drop name, as
  `series-drop` does.
  No `(malloc …)` or `(free …)` appears under `polars/private` or
  `polars/tests` outside `polars/private/resource.rkt`: a test in
  `polars/tests/resource.rkt` fails on one. Nor does `dynamic-wind`, but
  at the sites `polars/tests/dynamic-wind-sites.rktd` lists, one entry
  `(file definition reason)` per site, the definition a symbol, so a site
  outside any `define` cannot be listed (a thread kill, an environment
  variable restored). A test in `polars/tests/resource.rkt` reads each
  module as data and finds each reference to `dynamic-wind`, a call or a
  reference such as `(apply dynamic-wind ...)`, under that name and under the names
  the module's `prefix-in`, `rename-in` and `only-in` give it in a `require`
  or `local-require` (`base:dynamic-wind`), in a definition's formals (a default such as
  `[w dynamic-wind]`) and body, in quoted data and in box, hash and prefab
  literals, under its outermost definition, and holds those sites and the
  entries to each other exactly: an unlisted site, an entry without its
  own site and a malformed entry each fail. It reads
  `polars/tests/resource.rkt` too, all but the quoted modules it hands
  `module-text` to plant. The `no-dynamic-wind` gate
  (`scripts/no-dynamic-wind.sh`, a push gate, a flake check and a step of
  CI's Lint job) is a grep that exempts the files the list names and
  `polars/tests/resource.rkt`, whose audit plants sites; it catches a name
  prefixed with a `:` (`base:dynamic-wind`), not the keyword
  `#:dynamic-wind`, and leaves any other prefix (`rkt-dynamic-wind`) and a
  rename to the audit. Neither sees, for example, `dynamic-wind` reached
  through `eval`, `dynamic-require` or `namespace-variable-value` with a
  computed name, a name `filtered-in` computes, or a re-export under another
  name from another module (`prefix-out`).
- **One loader** finds `libcompat` for `compat-ffi.rkt` and `expr-core.rkt`
  (`polars/private/native-library.rkt`, over `native-location.rkt`, which
  the pre-installer shares), in this order: `$RKT_POLARS_COMPAT_LIB_PATH/lib`;
  a staged `polars/native-libs/libcompat.*`; the native package for the
  platform, found with `collection-file-path` and `dynamic-require` (no
  static require, so `polars` compiles anywhere). A native package that
  holds a library outranks a staged copy whose dev marker does not match it,
  so a stale staged copy never shadows it. `polars/info.rkt` depends
  on the packages by `#:platform` (`x86_64-linux`, `aarch64-linux`,
  pkg-build's `x86_64-linux-natipkg` and `aarch64-linux-natipkg`,
  `aarch64-macosx`) at `native-version`, which the
  `#:version` only bounds below; the loader requires the package's version
  to equal it, read when `native-library.rkt` is compiled
  (`register-external-file` recompiles it when `info.rkt` changes).
  `raco exe` and `raco distribute` carry a staged copy and read
  `RKT_POLARS_COMPAT_LIB_PATH`, but not the native package (#375); with
  neither, the executable's failure names the variable. Each failure is
  an `exn:fail` naming the remedy (the platforms, `raco pkg install`, `raco
  pkg update polars polars-<platform>`, the variable in an executable, the
  dlopen reason). A package's skeleton
  is `native/polars-<platform>/`, under `native/` so the repo root's `'multi`
  package does not make it a collection (the dev shell's hook removes a
  root `polars-<platform>/` that git tracks nothing under and that holds
  only `compiled/`, which a `raco setup` before the move left and whose
  `main_rkt.zo` `collection-file-path` would find, and names one it keeps
  that holds a `main.rkt` or a `compiled/` beside anything else:
  `scripts/remove-stale-skeletons.sh`); no binary is committed there, and
  `scripts/stage-native-package.rkt` adds the library and `manifest.json`
  (native version, the `rust/` tree and commit it was built from, each
  regular file's sha256; see `polars/native-libs/BUILDING.md`). Its
  manifest is checked only by the pre-installer, so only when `polars` is
  set up: installing or updating the native package alone leaves the
  version check at load.
- **A native release is a tag** `v<native-version>`: `release.yml` builds,
  gates (`scripts/release/gates.sh`), packages and tests the three native
  packages and drafts their Release; `gates-test.sh` is the `release-gates`
  gate. The `Catalog` workflow (`catalog.yml`) checks an install from
  pkgs.racket-lang.org. The jobs and the checklist are in
  `polars/native-libs/BUILDING.md`.
- **An export never changes its signature under the same symbol.** A new
  signature gets a new symbol (`dataframe_read_csv` became
  `dataframe_read_csv_with_options`, then `dataframe_read_csv_v2`, `_v3` and
  `dataframe_read_csv_v4`), so a stale library fails at load, when
  `define-compat` cannot resolve the symbol (`libcompat lacks the export
  for <binding>`, through `#:default-make-fail`), instead of misreading its
  arguments.
- **A change to any `#[no_mangle]` export reaches catalog users only
  through a native release.** No binary is committed: the catalog installs
  the native packages from a published Release, and `define-compat`
  resolves every symbol at module load, so a polars that binds an export
  its native version lacks breaks `raco setup` for them. Before `polars`'
  catalog source moves to a tag, any `rust/` change since the tag
  `v<native-version>` needs `native-version` and every
  `native/*/info.rkt` version bumped and that `v<native-version>` released;
  `scripts/release/draft-tag.sh` refuses a Racket-only tag `v<version>`
  whose `rust/` tree differs from the native tag's. The Release build
  workflow builds and installs the packages on a PR that touches `rust/`
  or the release's inputs. `scripts/test-local.sh LIBCOMPAT` packs a
  built library as the native package and runs
  `scripts/release/catalog-test.sh --full` on it, which installs `polars`
  through a `file://` catalog holding it, in front of pkgs.racket-lang.org
  alone, with `--auto`, and fails unless `polars` loads it from there. See
  `polars/native-libs/BUILDING.md`.

## Behavioural facts to know before changing semantics

- `series #:dtype`, `cast` and `series-cast` accept short and canonical
  spellings (`'f64`, `'float64`) (#64); `dtype` returns the canonical one.
- `/` on integer operands (integer, Boolean or Null) is integer division,
  unlike Python's `/` (#65), two Null operands aside, which give Float64.
  On two series it is Python's `//`: a signed integer series beside a UInt64
  one, whose supertype is Float64, gives the floored Float64 quotient
  (`series-true-div` floors it through `expr-floor`). So does the expression
  form, beside a UInt64 column or a literal from 2^63 (#303).
  Any other `/` divides as Python's does: an integer, Boolean or Null series
  is cast to Float64 first, and so is the series under a plain number on the
  left (`(/ 1 f32)` is Float64) and a Decimal series under a boolean or a
  temporal value on the left (`(/ (hours 1) decimals)` is a duration).
- `expr_div` is the `RustDivide` quotient under `floor_if_integer`
  (`rust/src/expr/binary.rs`), an elementwise function that floors a Float64
  quotient when both of its other inputs, witnesses of the operands' dtypes,
  are integer-like. A column or literal operand is its own witness, and so is
  one that expands (a selector) or reads no column. Any other operand's
  witness is a null cast to the operand's dtype (`null.cast(dtype_of(...))`),
  which polars resolves at plan time, with each `floor_if_integer` inside
  read as `null_as_float` of its quotient, which has the floor's dtype. So
  each operand is evaluated once, but for a selector or literal-only one,
  which is evaluated twice; a plan grows quadratically with nesting; and a
  witness is a literal beside the quotient in `agg` or `over`, where polars
  keeps the function elementwise (a value per group beside a value per row
  would apply it group by group). A dtype expression materialises a dynamic
  dtype, as Int32 or Float64, which keeps it integer-like or not. Every
  division shares one function value, so two equal divisions are `meta-eq?`
  and CSE merges them; `meta-root-names` reads the quotient alone. Polars
  asks the function's output dtype once while it converts the plan, before
  any coercion, and asserts a known one (`expr_to_ir.rs`), so a dynamic
  quotient comes out materialised. A quotient whose operands read no column
  and each type as a dynamic integer, or one as a dynamic integer and the
  other as Null, is therefore polars' `floor_div`, Python's `//`, with no
  function, and keeps that typing beside a column (`(+ (/ (lit 7) (lit 2))
  u8)` is UInt8). The Null operand is cast
  to the other's dynamic dtype first, as Python's coercion does, since
  0.55's `floor_div` refuses a Null operand that its `/` would coerce, so
  `(+ (/ (lit 7) polars-null) u8)` is UInt8 nulls. One beside a Null column
  cannot: `(+ (/ n 2) u8)` is Int32 and
  `(/ (/ n 2) u64)` Float64, all null, where Python's `//` gives UInt8 and
  UInt64, since one known dtype cannot be both Python's Int32 for `(/ n 2)`
  alone and its neighbour's. A type error inside a compound operand is
  reported at the division, `(/ (+ s 1) u64)` as `str and u64` naming the
  operand's expression, as Python reports a `//` below a plan's root; at the
  root Python names the inner `+`. A plan-time choice
  (`DataTypeExpr::matches` in a `when`) fails on a regex selector, and a
  function of the operands alone loses the typing polars gives a dynamic
  literal, which keeps `(/ u8 3)` UInt8.
- `read-csv` and `scan-csv`:
  - `read-csv` returns what `(collect (scan-csv ...))` returns for the same
    keywords, as Python's `read_csv` does: `dataframe_read_csv_v4` reads a
    glob pattern, or a regular file given `#:n-rows`, `#:comment-prefix` or
    an empty `#:columns` (which the eager reader calls malformed), by scan
    and collect, and any other single file with 0.55's eager `CsvReader`,
    about three times faster on nycflights. A path that is not
    a regular file (a named pipe, a device) reads eagerly whatever the
    keywords, since the scan memory-maps a single file, so what follows
    holds for regular files. Given `n_rows`, the eager reader stops spawning
    chunks once the chunks already parsed hold more rows, so whether it
    reaches a later chunk that fails (a late `NA` in an inferred integer
    column) depends on thread timing (#147). The scan cuts line batches in
    order (the first is what schema inference read, at least 32 KiB or the
    whole file with `#:infer-schema-length #f`, plus 32 KiB; each later one
    larger, up to 512 KiB), decodes them in parallel, and stops at the
    first batch past the slice, so a bad value beyond it is not reported:
    deterministic, but dependent on the file's size. Both are built
    from one decoded request, and a table-driven Rust test holds the eager,
    one-file-glob and scan reads to identical frames and error texts, with
    one listed exception, a malformed-quote error's chunk locator. The
    eager reader's chunk splitter counts the quotes in comment lines, so a
    quote in one can cut a chunk inside a row and fail the read: a
    commented read goes through the scan, whose counter skips comment
    lines (#341), where Python's `read_csv` of a single file fails.
  - With `#:comment-prefix` the scan pushes the slice into the CSV source
    too, through the fork's polars-stream (#270), whose line counter
    skips comment lines. With a prefix the source cuts batches where the
    full read does, whatever the slice, and parses every batch before the
    slice's end, and every batch with no counted rows up to the first batch
    past the slice, checking each one's height against its count, so a
    `head` or a slice gives the rows the full read gives at those
    positions, or fails. A `tail`, or any slice counted from the end, is
    not resolved from per-file row counts: the fork's lowering gives the
    scan no slice and cuts its output with a buffering slice node above the
    row index, so it parses every file of a glob and gives the full read's
    last rows, row index included, or fails as the full read does (#340).
    That costs one parse of every file and a buffer of the tail's rows.
    Given `#:ignore-errors`, with or without a prefix, a batch whose height
    differs from its count is only a warning, so the counter cuts no slice:
    a `tail` is taken from the end in the same way, and a `head` or a slice
    parses up to its end and slices afterwards, so each gives the full
    read's rows at those positions (#339). The source is given no slice
    there and reads ahead of the node that stops it, so the read stays
    bounded but costs more than the slice: a `head` of 5 rows of a 500 MB
    file takes about 60 ms under `#:ignore-errors`, against 5 ms without
    it, and about 150 MB more memory than a strict `head`, which does not
    grow with the file: a 97 MB file costs the same. A first read from a cold page cache is much
    slower. A last line without a newline is a row unless what
    follows the counter's last counted newline is comment lines alone
    (#335): the counter skips comment lines from there, as at the start of
    any line, and its quote state carries over, so in `a\n1\n"x\n#y"` the
    `#y` is inside a field and the file has two rows. 0.55 judged the last
    physical line alone, quote-blind, so a whole-file scan or a `tail` of
    such a file could fail with `CSV malformed`, as Python's does. The
    fork's fast count (`count_rows_from_reader_par` /
    `count_rows_from_slice_par`) applies the same rule, and starts a chunk
    inside a quoted field without skipping a comment there. A binding
    reaches it only through a scan's schema inference over a cloud path (or
    under `POLARS_FORCE_ASYNC`), to size a fetch, and through
    `(select (scan-csv f) (len))`. That count and a full read can disagree
    on a file with stray or unclosed quotes, as Python's do.
  - A field that opens a quote and never closes it, which only the last
    field of a file can (`"`, `"12`, `"ab""`, `"a"b"`, a quote before a
    final `\r`), is a parse error naming its column and dtype on every
    path that parses that column (an eager read of one file that projects
    it away with `#:columns` returns the row, and with `#:n-rows` returns
    none; a glob or a scan fails with `CSV malformed`, #350), or a null
    under `#:ignore-errors` in a numeric, Boolean, Decimal, date or
    datetime column (#347). The
    error gives no "You might want to try" list: no null marker matches the
    field, and `#:ignore-errors` cannot read it in every column. The
    splitter toggles on every quote, so the fork's polars-io counts a
    quoted field's quote bytes and an odd count is unclosed. A String,
    Categorical or Time column refuses it either way, as polars' String
    reader does; a Time column is read as
    String and cast, so its error names `str`. A null marker never
    matches an unclosed field: `"NA` is the null of neither
    `#:null-values '("\"NA")` nor `'("N")`, which 0.55 and Python match
    against `N`, the field less its first and last bytes. A closed field
    is matched on the field less its first and last bytes, escapes kept,
    as in 0.55 and Python: `"NA"` is the null of `'("NA")`, `"N""A"` of
    `'("N\"\"A")`. A closed field with bytes after its close (`"ab"c`)
    reads as in 0.55 and Python: `ab` in a Categorical column, an error in
    a String one. A header name left unclosed (`x,"ab`) is refused as
    `Column name ... is not properly escaped`, even under
    `#:ignore-errors`, since a name is not a value. Every 0.55
    reader took an escaped pair or a reopened quote for the close (`"ab""`
    read as `ab`); all but the String reader dropped an unclosed field's
    first and last bytes (`"12` read as 1, `"ab` as `a`, the header as
    `a`), and the numeric, Boolean and Decimal readers panicked on a lone
    quote, as Python 1.42.1 does.
  - `#:columns` is `read-csv`'s alone, as `columns` is Python's
    `read_csv`'s; the scan entry point applies it too, so the test covers it.
  - `read-csv` and `read-parquet` share one `#:columns` (#215): `columns/c`
    and `columns->arguments` (`io-contracts.rkt`), then `ColumnsArg` and
    `ColumnSelection` (`lazyframe/selection.rs`), which also give both the
    same error texts. `#f` is every column and `'()` none, where Python's
    `read_csv` reads every column for `[]`. As in Python, CSV keeps the
    file's order and always the row index, which positions do not count;
    Parquet keeps the order given and treats the row index as a column.
    Names go through `Expr::Column`, never `col`, which reads `*` and
    `^...$` as patterns. A pipe's header cannot be read twice, so a pipe
    parses every column and then selects.
  - Every keyword that names a column names it as `#:new-columns` leaves it,
    as Python's `scan_csv` does; Python's `read_csv` selects and applies a
    `null_values` mapping by the file's names and renames afterwards.
    `#:new-columns` reads the header, finds `#:columns` in the renamed one,
    translates every other by-name keyword back to the file's names, reads,
    and renames (`df.set_column_names` eagerly,
    `LazyFrame::rename` in a scan), with any row index added after the
    rename. So a per-column null marker counts during type inference, and
    the eager and scan paths stay independent for the parity test. A row
    index named like a column is an error on every path.
  - Every reader numbers the row index from 0 and adds `#:row-index-offset`
    afterwards, checked (`offset_rows` / `offset_frame_rows` in
    `lazyframe/scan.rs`): 0.55's eager `CsvReader` adds later chunks'
    offsets unchecked and wraps past `u32::MAX`, and the streaming row-index
    node panics.
  - The separator guard is the one read/scan difference: when
    `#:separator` and `#:columns` are `#f` and `#:new-columns` is empty, a
    one-column result (a row index aside) whose header splits on a tab, `;`
    or `|` (and whose first row agrees) raises.
  - The eager readers glob like the scans, CSV, Parquet and NDJSON (#44);
    `#:glob #f` takes a CSV or Parquet path literally, and NDJSON has no
    opt-out (#36). An eager CSV read of a directory is an error, as in
    Python; a scan reads every file in it.
- `write-csv` is the eager `CsvWriter`; Python 1.42.1's `write_csv` runs
  `sink_csv`, and a Racket test holds the two to the same bytes for 18
  option sets (`polars/scribblings/data/write-csv-expected.rktd`), one of
  them a batch size of 1. The writer clamps the batch size to the frame's
  height, which writes the same bytes, because 0.55 multiplies it by the
  thread count unchecked (`write_impl.rs`), and a wrapped product loops
  forever.
- The IO keyword procedures come from `define-io-options`
  (`polars/private/io-options.rkt`): one option list gives each entry's
  `->i` contract, its sorted keyword list, the options procedure, and the
  `#:arguments` table the reference's `defproc/arguments` renders. A `_fun`
  type shared by two entry points is a macro used as
  `(define-compat name (_csv-fun -> _DataFrame-ptr/null) ...)`, so the
  ownership audit in `polars/tests/foreign.rkt` still reads the result type
  and the `#:wrap`.
- A `scan-csv` / `scan-parquet` / `scan-ndjson` only builds a plan; a
  missing or malformed file, an invalid glob pattern, or one that matches
  no file is reported at
  `collect`, as in Python (0.55 expands a pattern at collect). Reported at
  scan instead: with `#:schema-overrides`, an override naming a column the
  header lacks. That check reads the header because 0.55 applies overrides
  by name and ignores an absent one, as Python 1.42.1 does; a misspelt
  override would otherwise do nothing. `scan-ndjson` makes the same check
  (inferring the schema when none is given), since 0.55 reports an absent
  override at collect as a bare column name. `#:new-columns` reads the header at
  scan too, to translate names, as Python's `scan_csv` does, so
  either keyword reports a file that cannot be opened at scan, with the
  cause alone. `call/foreign-error` respells 0.55's
  empty-expansion reason, which carries the pattern, as `no files match the
  pattern`.
- polars reserves 24 bytes a row for a CSV `#:infer-schema-length` before
  it reads (`streaming.rs`), so `rows_to_infer` (`lazyframe/csv.rs`) reads
  every row instead when a count over 2^20 reserves more than the host's
  memory or 2^47 bytes, or more rows than the local inputs could hold. The
  memory is `POLARS_OVERRIDE_TOTAL_MEMORY`, parsed by `host_memory` as
  polars does, or else polars' `total_memory()` (`polars_utils::sys`: a
  container's cgroup limit where one is set, since sysinfo reads the cgroup
  mount's root, not the process's own cgroup). A malformed override counts
  as 0 bytes, and `total_memory()` is not called: it panics on one and
  poisons its `LazyLock` for every later read.
- A count kept still reserves up to all of memory per file, for up to
  min(cores, files) files at `collect` and 10 during inference: harmless
  under the default heuristic overcommit, an abort under
  `vm.overcommit_memory=2`, as in Python polars.
- The input bound is fixed when the plan is built, not at `collect`: it
  expands the paths with polars' `expand_paths`, stats each file, opens a
  regular one with `O_NONBLOCK` and checks the handle is still one (a file
  swapped for a FIFO would block the open inside `call-as-atomic`), and
  reads its first four bytes. So a pipe, a device, an unexpanded cloud path
  or a file created later gives no bound, and a count past a file's size
  then reads every row even if the file grows (or reports a size of 0
  though it has content). One poll of `expand_paths` suffices: its local
  branch never awaits, and a `Pending` poll counts as no bound (`block_on`
  could hang under `POLARS_FORCE_ASYNC` inside `call-as-atomic`).
- IO paths resolve against Racket's `current-directory`, not the process's
  (`path->complete-string` in `dataframe-core.rkt`). For a globbing reader
  it escapes `[`, `*` and `?` in the directory part, so only the part the
  caller wrote is a pattern.
- `read-json` / `write-json` are Python's `read_json` / `write_json`: one
  JSON array of objects (a lone object reads as one row), eager only, since
  the crate has no JSON-array scan or sink. The path is literal (no glob) and
  a directory is an error. `#:infer-schema-length` must be positive or `#f`:
  Python panics on 0. An override naming a column absent from the file (or
  from `#:schema`) is an error, as in Python, reworded from 0.55's bare
  `SchemaFieldNotFound`. The schema dtypes are `series`' `#:dtype` spellings
  but an Enum and a nested dtype, which `CompatDType` cannot carry.
  `write-json` refuses a binary column, where polars hits a `todo!()`.
- Every writer goes through `write_checked_frame` (`write_frame` when there
  is nothing to check; `rust/src/dataframe/io.rs`).
  Its checks on the frame, the path and the options (a JSON writer's binary
  column, say, or a malformed block of `write-csv`'s) run before the target
  is opened. It follows a symlink to the file it
  names; a dangling link is written through in place, creating that file.
  A directory target is refused, and a FIFO or device is written in place.
  For a regular or missing file it writes `.rkt-polars-<pid>-<n>.partial`
  in the target's directory (`create_new`, so never through a planted link)
  and renames it onto the target once the write succeeds, so a failed write
  leaves an existing file as it was. That directory, for a symlink the
  pointee's, must be writable. A read-only target is refused before
  anything is staged. A replaced file keeps `mode & 0o777`, set before any
  data is written: its set-ID and sticky bits, owner, ACLs, extended
  attributes and hard links are not kept. A staging file left by a killed
  process is skipped by an extension glob such as `dir/*.parquet` and read
  by a bare `dir/*`; a read of the directory itself skips it while it is
  empty (polars-io drops zero-length files) and otherwise fails with
  polars' "different file extensions" error.
- `read-ndjson` is `(collect (scan-ndjson ...))`, as Python's `read_ndjson`
  is, through `dataframe_read_ndjson_with_options_v2`; a directory reads every
  file in it, and they must share one extension (a README or `.DS_Store`
  fails with "directory contained paths with different file extensions",
  in Python too). Its schema dtypes exclude Int8, Int16, UInt8, UInt16, Time,
  Duration, Enum and the nested dtypes: 0.55's NDJSON buffer panics on the
  first six, which Python passes through. Null is allowed, as in
  `read-json`: a column the file lacks reads as nulls, and a value for a
  Null column is an error, as in Python. `#:batch-size` and `#:low-memory` reach
  `LazyJsonLineReader` as in Python, and 0.55 reads neither.
  `#:row-index-name` and `#:include-file-paths` must differ (polars panics
  otherwise). With `#:schema`, `#:schema-overrides` is applied to it in
  Rust, as for `read-json`: Python's `read_ndjson` ignores the overrides
  once a schema is given. The eager NDJSON verbs and `lazyframe_collect`
  strip the "Resolved plan until failure" dump polars appends to a planning
  error (`without_plan`). A fluent verb that builds a plan and collects it
  (`select`, `with-columns`, `filter`, `agg`) reports the cause under its own
  name, through `lazyframe-collect/who` (the `internal` submodule of
  `lazyframe.rkt`, re-exported by `expr.rkt`'s), and `collect` under
  `collect`.
- `write-ndjson` is Python's `lazy().sink_ndjson()`, through
  `dataframe_write_ndjson_with_options`, through `write_frame` like the
  other writers: the sink writes to the staged file (`SinkTarget::Dyn`), and
  since the staging name has no extension `#:check-extension` matches the
  target's name to `#:compression` in Rust (`ndjson_extension`, polars'
  own messages) and the sink gets `check_extension: false`. gzip and zstd
  need the `decompress` feature (#176) and a `flate2` newer than 1.0.30, whose
  `zlib-rs` 0.1.1 aborts the process on some gzip streams (#199). Readers
  sniff compression from the first four bytes, not the name
  (`SupportedCompression::check`): no valid JSON starts with a signature,
  so a plain file that does fails with a decompression error.
- `read-ndjson` reads an Array column back as a List (Int8 as Int64, a Date
  as a String, an all-null position as Null). Polars 0.55.2's NDJSON writer
  already writes an Array row after a null row as its values (#425's case);
  the fork's serializers also put the nulls of a sliced List of Arrays or of
  Structs on their own rows (the fork paragraph above).
- Parquet reads add hive (`key=value`) columns only for a directory path,
  never for a single file or a glob, matching Python (`HiveOptions {
  enabled: None }`, which 0.55 resolves at collect).
- `read-parquet` is `scan-parquet` with the same keywords, collected, as
  Python's `read_parquet` is; its `#:columns` selects after the scan, so a
  position counts the row index column. The names and positions are checked
  against the scan's schema first, so a missing name, a position out of
  range or a column picked twice reports one line (Python's `select` reports
  the plan as well), and a name is a name, never Python's regex or `*`.
  `write-parquet` runs the eager `ParquetWriter`, where Python's goes
  through the streaming sink: given `#:row-group-size`, it writes groups of
  exactly that many rows, as the sink does (the eager writer alone splits
  the frame into equal parts); by default its groups are about 512² rows,
  the sink's about 122,880. The frames read back are the same. As in
  Python, `#:row-group-size 0` is the default and a codec without levels
  ignores `#:compression-level`. As in Python, `#:statistics` takes any
  list of `'min`, `'max`, `'null-count` and `'distinct-count`; the page
  index needs min and max, and null counts are written only with
  `'null-count`. The fork carries upstream's Parquet statistics fixes
  (pola-rs/polars#29868, #29140, #29364; #203).
- The Parquet verbs report under the verb's own name (`read-parquet:`),
  the low-level bindings under theirs (#153). The C surface is the three
  `_with_options` entries (the read and the scan `_v2`); Rust tests reach
  them through the default-option helpers in `tests/dataframe/io.rs`.
- The Parquet reader and scan number the row index from 0 and add
  `#:row-index-offset` afterwards, checked, as the CSV readers do; polars'
  streaming row-index node would panic past `u32::MAX`.
- The separator guard is stricter than Python, whose `read_csv` returns the
  one column; the #86 scoreboard (check C1) requires the error.
- A duration schema override is a contract error: polars cannot parse a
  `Duration` column from CSV, in Python either.
- `round` rounds ties to even, as Python Polars and `racket/base` do.
- `sign` keeps the column's dtype: a float column gives `-1.0` / `0.0` / `1.0`.
- A `join` promises no row order except `'cross`, as Python's default
  `maintain_order='none'`; sort the result when order matters.
- `pivot` sorts the new columns by value, as Python's `sort_columns=True`; its
  aggregates are Python's (`'sum` of a missing cell is 0, `'count` is `len`).
- An expression `sort` is `Expr::sort` on every input and prints as
  `sort`. Inside `agg` or `over`, a sort of one value per group (an
  aggregation, `len`, a literal) leaves it as it is: the fork carries
  upstream's fix for 0.55.2's `SortExpr`, which read out of bounds there,
  as Python 1.42.1's does (pola-rs/polars#30327, #167).
- `unpivot #:on '()` melts every non-index column, as Python's `on=None`; a
  selector that matches none melts none (`dataframe_unpivot_only`).
- A column name, a frame's, an expression's or a plan's text and a failure
  reason come back from Rust with any NUL they hold, and print it raw, as
  Python's `str(df)` does (#165). A name or a string literal given to a verb
  keeps its NUL too, as in Python: `series #:name`, `rename`, `ref`,
  `col`, `alias`, `exclude`, `lit` and every verb that names a column, so a
  frame may hold both `"a"` and `"a\u0000b"` and each finds its own. A
  `strptime` or `strftime` format keeps its NUL as well, which matches a NUL
  in the text, as in Python, and so does every IO keyword that names a
  column or gives a marker, a prefix, a terminator or a format (`read-csv`'s,
  `scan-csv`'s and `write-csv`'s, the JSON, NDJSON and Parquet readers'
  schema names, row index and file path columns, `#:columns`); a path
  cannot hold one.
- What Polars warns of is printed to `current-error-port` as `who: warning:
  ...` by the call it came from (`warnings.rkt`, from `call/answered`,
  which takes them in the call's atomic section), each text once a call. The
  queue is the process's, since polars warns from its workers: a call of one
  place may print a warning of another's. `warning-spellings` turns Python's
  spellings into ours; a warning a verb can reach that names one has a rule
  and a test there. Replace the spelling a warning names (a string cast to
  `'date` is `str->date`).
- Error wording follows the crate version. A test matches our `who:` prefix
  and the name, pattern or path the error carries, not the crate's phrasing.
- `dataframe` (#217, `generic/clauses.rkt`) is a macro of column clauses,
  whose grammar the reference gives. A clause's head names the column when
  it is a string or an identifier with no binding where the clause is, so a
  parenthesized `(serie vals)` with `serie` unbound is a column, and so is
  `(vals #:name n)`; a `#:name` is a string, byte string, path or symbol. At
  module level and in a body the form expands to `(#%expression (dataframe
  ...))`, so its clauses are read once every later definition and `require`
  is known. At the top level an identifier with no binding when the form is
  expanded is looked up each time the clause runs: a variable defined by then
  heads an expression, and in brackets raises the syntax error at run time.
  Two clauses of one literal name are a syntax error in a module; at the top
  level an identifier head is looked up at run time, so a duplicate is
  polars' run-time error, as are names that meet only at run time. Contract
  errors name `dataframe` and blame the caller's module and, for a clause,
  its location. A number, string, byte string or hash as values is refused.
  A series value is cloned natively, renamed, and with `#:dtype` cast
  non-strictly, as `cast` is (an Enum strictly); the caller's series is
  never renamed or dropped.
- `filter` takes one predicate; combine with `and` (#62). `join #:on` takes a
  list, not a bare name (#62).
- An empty list or vector is an empty series of `#:dtype`, or `'null` without
  one, as Python's `pl.Series([])` (#98); every constructor, native ones
  included, takes zero rows. A list or vector of `polars-null` alone infers
  `'null` too, as `pl.Series([None])` does, and a null among other values
  takes their dtype; `#:dtype 'null` (`series_new_null_v2`) takes `polars-null`
  elements only. `is-in` reads a list the same way, so `(list polars-null)`
  is a Null literal, and an empty list is a member of nothing (`#f`, null for
  a null), as Python's `is_in([])` is; a list holding an exact integer and
  a flonum or exact non-integer is a contract error naming one of each, in
  either order, as Python's `is_in([1, 2.5])` raises a `TypeError`
  (Python reads a list whose first element is a float, `[2.5, 1]`, as
  floats).
  `(lit polars-null)` is
  `expr_lit_null`, Python's `pl.lit(None)`: a null of dtype Null, so a
  comparison with it is null on every row and arithmetic keeps a numeric
  operand's dtype; with a temporal operand (date, datetime, zoned, time,
  duration) arithmetic raises, as Python's expression form does. An
  arithmetic or comparison operator given a `polars-null`, or a `'null`
  series and a plain value, runs its expression form (see the operand fact
  below); Python's eager `s - None` on a date series gives null durations
  where its expression raises, and ours raises like the expression. `and`,
  `or` and `xor` lift `polars-null` beside a series to a Boolean null, which
  gives the expression form's Kleene result; with `polars-null` on the left
  and an expression or series after it, `and` and `or` combine as Python's
  `pl.lit(None) & e` does, not as Racket's short-circuit (so an `or`
  evaluates its rest to know). On a `'null` series `sum`, `mean`, `min`, `max`, `std`
  and `var` give `polars-null`, through the expression engine (the typed
  `series_sum_<dtype>_v2` have no Null case), and `n-unique` is the native
  count, `series_n_unique_v2`: 1, or 0 for an empty series. A `'null`
  column does not vstack or join with a typed one, and `and`, `or`, `xor`
  and `not` refuse a `'null` series, as Python's eager operators do, and any
  other non-Boolean series, where Python's `& | ^` are bitwise on integers.
- `+` of a string and a temporal concatenates the temporal's text, as
  Python 1.42.1's eager `+` does (`"on 2024-01-01"`,
  `2024-01-01 00:00:00.000000+01:00` for a zoned value): a String series
  and a date, time or datetime series (naive or zoned) in either order, a
  String series and a date or datetime value on either side, and a date,
  time or datetime series with a string or symbol on its right. A string
  left of a temporal series runs the expression form, which raises, as
  Python's does, and a time value beside a String series is a contract
  error. A Null series in `-` beside a date, time, datetime or duration
  series, in either order, or in `+` beside a duration series, gives nulls
  of the duration dtype the pair takes: `(duration microseconds)` beside a
  date, the datetime's or duration's unit, `(duration nanoseconds)` beside a
  time. 0.55's kernels raise on both, so the temporal series is cast to
  String, and the Null one to the other's dtype, before the kernel runs.
  Inside an expression neither holds: `(+ (col "s") (col "d"))` raises, as
  Python's expression form does.
- A plain value beside a typed series in an operator follows Python
  1.42.1's eager operators (decision (b) of #261). It is a constant of the
  series' dtype when it fits: a boolean beside a numeric series is 1 or 0 and
  a number or boolean compared with a string series is its string, as
  Python's `str` spells it (`1e-05`, `True`; a tie in the shortest digits
  goes to the even one, as in Python's `repr`); a gregor value keeps its own
  dtype (but `mod` of a float series and a datetime reads the datetime's
  physical integer, as Python does, and a date there is a contract error), a
  duration series divided by a number is Python's true division, a
  non-integer real beside an integer, boolean or string series is Float64,
  and in
  arithmetic a string or symbol is a String constant (`(+ ints "x")` is
  `"1x" "2x"`). Otherwise the operator runs its expression form,
  `(op (col name) (lit v))` on a one-column frame (`series-through-expr`),
  with that form's dtypes, as Python's expressions give them: beside an Enum
  series a string or symbol (`=` with a value outside the categories is
  `#f`, null on a null, and `<` raises polars' reason, as in Python), beside a
  Decimal series a real or a boolean (compared as 1 or 0), beside a
  duration series a number in `*`, a string before a series in `+`, beside
  an integer series an Int64 integer past the dtype's range (`(+ u8 300)`
  is UInt16; a row whose exact result falls outside the result's dtype is
  a contract error naming the value and both dtypes, never a wrapped
  series: in `+`, `-` and `*` read from the series' min and max, in `/`
  with the value on the left when it is the result dtype's minimum and the
  series holds -1, the one quotient that overflows), in `/`
  a negative integer beside an unsigned series (integer division,
  `(/ u8 -1)` is Int16), and beside a Boolean series an
  integer in `/`. `lit` takes an integer from
  2^63 to 2^64 − 1 as `expr_lit_u64`, a dynamic integer that materialises
  as UInt64, as `pl.lit(2**63)` does, and below 2^63 as `expr_lit_i32` /
  `expr_lit_i64`. Such an integer beside a series follows Python's eager
  operators, which raise `OverflowError` past Int64 except beside UInt64
  (where they wrap), beside Decimal and in `/`: it is a constant beside a
  UInt64 series, the expression form beside a Decimal series, and a
  contract error beside any other integer or Boolean series and a Null one
  (Python raises a `TypeError` beside Null), except in `/`, where Python gives
  Float64 (Float64 nulls beside Null) and ours refuses, since its `/` of
  integers is integer division (the `past-int64` deviation); beside a float
  or string series it is what any integer is there, and it is refused
  wherever a smaller integer is. Contract errors naming the value and the series' dtype, where Python
  raises `TypeError`, `ValueError` or
  `OverflowError`: a negative integer beside an unsigned series outside `/`,
  an integer past Int64 beside a series other than those, an integer
  outside −2^63 to 2^64 − 1, which no literal carries, a gregor value
  compared with a series of another kind (a naive datetime beside a date
  series and a date or time beside a string series aside), a time in
  arithmetic, and a value no literal takes. `mod` refuses a temporal series
  (the left one when both are series), as Python's `%` does, whatever the
  other operand. The special cases are one table in `generic/operands.rkt`,
  `operand-rules`, keyed by operator class, dtype class and operand class.
  The result takes the series' name on either side; Python's eager
  operator instead names it `literal` for a plain value left of `+`, `-`,
  `*` or `/` on a Decimal series, left of `*` on a Duration series, and for
  a string left of `+` (the `result-name` class).
  `scripts/operand-audit-expected.py` writes Python's outcome of every
  (operator, dtype, operand) row to `polars/tests/generic/operand-audit.rktd`,
  with the expression form's and, for `/`, `//`'s where they differ.
  `scripts/operand-audit-deviations.rkt` records ours, for each row where it
  differs, in `polars/tests/generic/operand-deviations.rktd`, under the first
  class of `polars/tests/generic/operand-audit-classes.rkt` that holds;
  `operand-audit-table.rkt` beside it reads both records,
  `operand-audit-record.rkt` holds what this audit and the nested one share
  (the record format, the checks and the recorder's verdict), and the library
  requires none of them. Each class is a predicate on the row, Python's
  outcome (with its expression and `//` forms) and ours, which says what
  kind of outcome the class admits; the record, not the predicate, says
  which rows are in it. The recorder is a ratchet: a row that
  fits no class, or one not already recorded under its class with the same
  outcome (a new deviation, a changed outcome, a changed class), makes it
  print the row, ours and the record and exit 1 without writing. `--accept`
  records the new and changed rows, never an unclassified one. A recorded row
  that now gives Python's outcome counts as changed too, so undoing a
  documented deviation (`integer-division`, `racket-short-circuit`,
  `result-name`) also needs `--accept`, which drops the row from the record.
  `polars/tests/generic/operand-audit.rkt` holds every row to Python's outcome
  or the recorded one, name, dtype and values exactly, and reclassifies every
  recorded row, so a change to any row fails and names it. After a
  deliberate change, rerun the recorder. On an unclassified row, fix ours to
  Python's outcome, or add a class with its predicate and reason (and a
  forged-outcome row in the test that the predicate refuses). On a row not
  recorded, fix ours, or rerun with `--accept` and review the diff of the
  recorded rows and the class counts it prints.
- The rows with a List, Array or Struct operand (#443) are a second audit with
  records of its own, so a change to one leaves the other's alone:
  `scripts/operand-audit-nested-expected.py` writes Python's outcomes to
  `operand-audit-nested.rktd`, the same recorder ours to
  `operand-deviations-nested.rktd` (one run, and one `--accept`, does both
  audits), and `operand-audit-nested.rkt`, `-nested-table.rkt` and
  `-nested-classes.rkt` read, run and classify them. Its fixtures have three
  rows with lists of unequal length, or one row, which broadcasts. Beside the
  flat audit's `series`, `right` and `left`, a side can be `columns` (two
  columns in `select`, a one-row fixture read by `first`), `column-right` or
  `column-left` (a column and a literal), since struct operands behave
  differently in an expression. The operands are chosen, not a full product:
  the script's `PAIRS`, `MASK_PAIRS` and label lists say which. A row's `leaves`
  form is Python's `list.eval` or `arr.eval` of the operator, the flat
  column's outcome over the leaves, and the `leaf-dtype` and `leaf-wraps`
  classes admit only that. A class named `fault-<issue>` holds rows ours gets
  wrong; fixing the issue empties it, so rerun with `--accept` and delete it.
  `+`, `-`, `*` and `mod` of two `(list null)` series, or of a
  `(list boolean)` one and `polars-null`, panic inside Polars in Python and
  in ours, which raises the panic as its reason; the test holds our panics to
  exactly Python's rows.
- Eager reductions on a series return what Python 1.42.1's do (owner's
  decision, 2026-10-16; before it the typed paths gave `#f`): `polars-null`
  where the reduction is undefined (`mean`, `min`, `max`, `std`, `var` of an
  empty or all-null series, `std` / `var` below `ddof + 1` values, `mean`
  of a string or categorical series), `sum` 0 for an empty or all-null
  numeric, boolean or duration series, a boolean `sum` the count of `#t`,
  and an error under the verb's name for a `sum` of a string, temporal or
  categorical series and a `std` / `var` of a string, temporal (but a
  duration's `std`) or categorical one. An Int8, Int16, UInt8 or UInt16
  `sum` is an Int64 total, a Float32 `std` / `var` the Float32 value and a
  Decimal reduces as Python's does, all through the expression engine. The
  expectations are `polars/scribblings/data/reductions-expected.rktd`,
  written by `scripts/reductions-expected.py` from Python on empty,
  all-null and partly null series of each dtype;
  `polars/tests/generic/reductions.rkt` reads it. The typed low-level
  `series-sum-i32` and kin return `#f` for an undefined result and raise on
  the wrong dtype.
  A constructor reads its arrays through `slice_or_empty`
  (`rust/src/ffi/slices.rs`): NULL with length 0 is empty, NULL with rows
  is refused, and the `_v2` constructors record that as the reason.
- `series` infers int64 / float64 / string / bool, uint64 for integers when
  one is 2^63 or more and none is negative (as Python does; a list of
  integers neither holds, or an integer outside `#:dtype`'s range, is a
  contract violation naming `series`, as is a non-real under a float
  `#:dtype` or a non-boolean under `'boolean`), `'categorical` from a list of
  symbols, and the temporal dtypes from gregor values (#63): `'date`,
  `'time`, `'(datetime microseconds #f)`, and `'(duration microseconds)` from
  a `period` without years or months (a day is 24 hours). A datetime or period
  that carries nanoseconds makes the column nanoseconds instead, where
  Python's `datetime` stops at microseconds, but only when a nanosecond column
  holds every value (datetimes 1677-09-21 to 2262-04-11, durations under
  2^63 ns); otherwise it stays microseconds and drops the finer part as
  `#:dtype` does, so `(series (list (now) (datetime 1600 1 1)))` builds
  although `(now)` nearly always carries nanoseconds. Values no one dtype
  holds are one `exn:fail:contract` line, not blame: `series: cannot infer a
  dtype from 'a beside "b"`, or `cannot infer a dtype from X` for one kind
  none holds (a char, a byte string, a month period). `#:dtype` drops a finer
  part as a polars cast does: a datetime floors, a duration truncates toward
  zero. A datetime `#:dtype` takes a gregor `date` as its midnight, midnight
  UTC for a zoned dtype, as Python's `pl.Series([date(...)],
  dtype=pl.Datetime)` does (#168), and a list that mixes dates with
  datetimes or moments is refused, with or without `#:dtype`, as in Python.
  A `'date` `#:dtype` refuses a datetime, where Python ignores it. A date or
  datetime outside chrono's years (-262143 to 262142) is refused, since
  polars panics printing one, and so is a zoned datetime whose UTC clock is
  inside them but whose local clock in the column's zone is not (#334), which
  polars cannot read back: Python 1.42.1 builds one by a cast or
  `convert_time_zone`, prints it, and panics in `replace_time_zone(None)`
  (its constructors stop at year 9999). Only an instant on chrono's first or
  last day can be one, since chrono bounds an offset below a day, so for
  those alone `series` and `lit` (`zoned-temporal-encoder`, `series.rkt`)
  build a one-row column and read its wall clock as `ref` does, through
  polars' offset, and refuse the value when polars cannot. A `cast` still
  makes one (#141):
  `ref`, the conversions and the series printer read it as gregor's value
  (`ref` reads a date through the bulk copy, as `series->list` does, so the
  two agree; a zoned series prints without its zone abbreviations when
  polars cannot format them). In a zone other than UTC polars cannot give
  its local clock: `ref` and the conversions raise under their own names
  with polars' reason, and the series printer shows that cell as
  `#<cannot print: ...>`. A frame or an expression that holds one
  prints as `#<dataframe: cannot print: polars panicked: ...>` (or
  `#<expr: ...>`): a custom-write never raises, since an error message that
  shows the value would hide its own error. `display-dataframe`,
  `dataframe->string`, `expr->string`, a `cast` to a string, `pivot` and
  `unpivot` raise under their own names with polars' panic as the reason. `lit`, and so every comparison,
  `is-between` and `is-in`, takes the same values as literals of the same
  dtypes (`expr_lit_temporal_v2`, `expr_lit_datetime_tz`).
- A zoned datetime (#140, polars' `timezones` feature) is the datum
  `'(datetime unit "Zone/Name")`, with an explicit unit; its values are gregor
  `moment`s in the column's zone. `CompatDType`'s has-timezone flag carries no
  name, so the zone crosses as a string through its own exports
  (`series_time_zone_v2`, the `_datetime_tz` cast / selector / literal entry
  points, `series_dt_*` / `expr_dt_*` convert and replace,
  `expr_str_to_datetime_tz_v2`) as a `_c-string`. A zone's name is
  `time-zone-name/c` (`compat-dtype.rkt`, public): a non-empty string
  without a NUL. `dt-convert-time-zone`, `dt-replace-time-zone` and
  `str->datetime #:time-zone` take it in their contracts. `datetime-zone/c`
  (`compat-dtype.rkt`), in the dtype contracts of `cast`, `series #:dtype`,
  `col`, `series-cast`, `expr-cast` and `expr-dtype-col`, refuses a zoned
  dtype datum whose zone is not one, naming the verb. Python raises a
  `ComputeError` there; the `zones` section of `scripts/nul-expected.py`'s
  record holds it. Each export that takes a
  zone canonicalises it with polars' `TimeZone::opt_try_new` (`+01:00`
  becomes `Etc/GMT-1`), validates
  it with `TimeZone::validate_time_zone` (which, unlike `opt_try_new`, ignores
  `POLARS_IGNORE_TIMEZONE_PARSE_ERROR`) and records why it fails;
  `->compat-dtype` refuses a zoned datum. A list of moments settles
  its zone as Python does: the first non-null value decides, a named zone is
  kept, a fixed offset gives UTC, a naive datetime among moments is read as
  UTC, and a list that starts naive makes a naive column of UTC clock times.
  `#:dtype` is the column's dtype outright (a naive one takes each moment's
  UTC clock time), where Python's `pl.Datetime("us")` keeps the values' zone.
  A value whose local clock in the zone falls outside chrono's years is
  refused, by its local clock and polars' offset (#334; see the `series`
  fact). `%z` parses to UTC; on an expression, an offset with no `#:format` and no
  `#:time-zone` is an error, as in Python. Every reading is polars'
  (chrono-tz's compiled database), never tzinfo's: a moment read back is built
  with the offset polars gives, through gregor's private `make-moment` (#172;
  `temporal.rkt` checks at compile time that gregor still provides it). The
  offset is the wall clock `replace_time_zone(None)` gives on a microsecond
  view of the column, less the floored instant: on a nanosecond column polars'
  clock overflows i64, unchecked, within a day of either end of the range
  (1677, 2262), and offsets change on whole seconds, so the floored instant
  has the value's offset. The series printer takes `%Z` from polars. tzinfo,
  behind gregor's own functions, ignores the TZif footer (no daylight saving
  after 2037, or sooner with slim zoneinfo) and some systems lack the
  backward-compatible names (`US/Pacific`). Series operators refuse datetimes
  in different zones before the native call, naming the operator, and `is-in`
  refuses a list whose datetimes differ in zone (or mix naive and zoned), as
  Python's `is_in` does, though `series` builds a column from the same list. A
  zoned CSV schema override is refused (the reader would drop the zone).
- Categorical and Enum values surface as symbols (`ref`, every conversion);
  `lit` and `is-in` read a symbol as its name's string. An Enum dtype is the
  datum `'(enum sym ...)`, as `dtype` prints it; user code and the docs define
  one with `(define-enum id category ...)`, which checks the categories at
  compile time and binds that datum. Every categorical shares polars'
  one global mapping (no named `Categories`), whose codes restart when the
  last categorical column drops: the codes never leave Rust, and
  `series_copy_cat` re-encodes each copy densely with its own category table.
  A cast to an Enum is strict, as Python's default is; every other `cast`
  stays non-strict (a value that does not convert becomes null). The eager
  form, `series_cast_enum_v2`, runs `enum_cast_checked`
  (`series/categorical.rs`), which records the misses as a tagged payload
  that `call/foreign-error` renders: it counts the whole column's non-null
  values and names the first ten distinct missed values in sorted order,
  counting the other distinct ones as `, and K more`. The lazy
  form, `expr_cast_enum_v2`, is polars' own strict cast, so the optimizer
  treats it as fallible, as Python's does: a filter on another column is
  pushed past it, a filter that casts stays above an earlier filter, and
  inside `agg` or `over` it casts only the values the groups keep after a
  `filter`, `head` or `slice`. Its failure is polars' reason, which
  `enum-cast-reason` (`enum-misses.rkt`) respells, under the verb that runs
  the plan, as `M of N values are not in the enum: v ...` when polars' value
  list parses unambiguously (no value holds a `"` or a NUL, the column's name
  holds no `'`, and the list has polars' default length), and otherwise
  leaves as polars' text. It counts what polars' cast was given at once, as
  Python does. On a frame of several chunks (a `vstack` does not rechunk)
  `with-columns` counts each chunk, `select` each chunk once the frame is
  taller than twice polars' thread count, and `filter` each chunk;
  otherwise `select` and `with-columns` count the whole column, and
  `filter` the whole column of a frame narrower than the thread pool and
  each thread's part of one at least as wide. That holds when every
  expression the verb is given is elementwise; any other (a `count`, say)
  makes it count the whole column. In `agg` or `over` it counts all the
  groups' values together, in row order (or one value per group, for an
  aggregated input). N counts nulls, and the values are polars' first
  missed rows in row order, one per row, repeats kept (all of them up to
  three, else the first two, with the other rows counted as `, and K more
  rows`; the eager form names distinct values and counts the other
  distinct ones). The message names no categories, since polars' reason
  carries none.
- A Decimal is `'(decimal precision scale)`, which `CompatDType` carries in
  `array_width` and `time_unit`; its values read as exact rationals. It is
  spelled as a cast target, a nested leaf and a `str-json-decode` dtype
  (`decimal-spec/c`: precision 1 to 38, scale 0 to the precision; #446);
  `series #:dtype` does not build one. A cast to it goes through the dtype
  text (`text-cast?`). It rounds half to even, a string from its digits and a
  float once scaled as a double, so from a precision of 25 up a float at
  10^(p-s) can land just inside the precision instead of overflowing, as in
  Python (`decimal-casts.rkt`).
- A nested dtype (#408) is spelled `(list T)`, `(array T width)` or
  `(struct [name T] ...)`, a name a symbol or a string, distinct once a
  symbol is read as its string, and `T` any flat spelling, `'binary`,
  `'duration` or a nested one. `dtype` returns the canonical datum: long
  leaf names, string field names, a datetime's unit and zone written out
  (`'(list (struct ("a" int64)))`), so a nested leaf is `equal?` to the
  same column's flat `dtype`. `CompatDType` tags a List, Array or Struct
  column without its children, so `series-dtype` then reads the dtype's
  text, `series_dtype_text`; a cast or a selection sends it
  (`series_cast_text`, `expr_cast_text`, `expr_dtype_col_text`). The text
  is the canonical datum's Racket syntax with single spaces, enum
  categories as strings, strings escaping only `"` and `\`, and at most
  256 levels; `dtype-text.rkt` and `rust/src/types/dtype_text.rs` print
  and read it, and a dtype Rust cannot spell prints as `unknown`, which
  no cast takes. A target with an Enum anywhere casts strictly, as a cast
  to an Enum does (Rust's `holds_enum`), and every other nested cast
  non-strictly; polars has one flag per cast. A flat column cast to a
  list wraps each row, and 0.55 prints a deprecation on stderr for it,
  where Python 1.42.1 prints none; a String one cast to a list of an Enum
  skips the strict check and gives `'(list uint8)` of nulls, as Python's
  does. Construction never casts to a List, so it never prints that
  deprecation (#410): `series` and a `dataframe` clause build a nested column
  bottom-up from leaf series (`generic/nested-build.rkt`) through
  `series_new_list`, `series_new_array` and `series_new_struct`, which
  borrow their inner and field series. The row shapes and the inference
  rules are the reference's (`ref-nested`); a series cell sets its position
  to `(list <its dtype>)`. A check pass walks every value against the dtype
  before any native call, so a shape, width, key or leaf refusal leaves
  nothing allocated. It reads a hash's fields sorted by name, so which of two
  bad keys is reported does not depend on hash order, and a series cell
  only when every leaf of its dtype is one the flat constructors build
  (`buildable-leaf?`, `generic/construction-errors.rkt`). Each refusal is one
  `exn:fail:contract` line, not blame, naming the position as a skeleton
  (`series: expected int8/c, given 300 at '(list _)`). A `dataframe` clause
  whose values are a series with a nested `#:dtype` is still a cast. The
  reader schemas
  (`csv-dtype/c`, `json-dtype/c`, `ndjson-dtype/c`) take flat dtypes only.
  The series printer's header labels a nested dtype as Python does, but
  with `us` for `μs`, as the flat labels do. Single-cell access (`ref`,
  `in-series`, a `for` over a series) gives a series per List or Array cell,
  as Python's `s[i]` gives a `Series` (D3a on #407): named `""`, of the inner
  dtype, cut from one `series_copy_list` per block by a zero-copy slice; the
  bulk readers give plain values at every depth. The conversions read a
  nested column back (#409): a List cell is a fresh list, an Array cell a
  fresh mutable vector of its width (a width-0 cell is Racket CS's one
  shared empty vector, so no test asserts its freshness), a Struct cell an
  immutable `equal?` hash from each field's name (an immutable string) to
  its value, each leaf as its flat reader gives it. `#:null` replaces a null at every depth, a
  list, element, struct or field alike. A nested dtype with a leaf the
  readers refuse (`binary`) is refused as a whole, before any copy, naming
  the column's datum. A List's inner values are cut and rebased per chunk
  in Rust, since a sliced `ListArray` keeps its unsliced values. The series
  printer shows a nested cell as polars' own `AnyValue` text
  (`series_cell_text`), byte for byte Python's repr cell, so its leaves
  print as Python's (`true`, unescaped strings) where a flat cell prints as
  Racket's. A nested series' `first` and `last` read the cell as the bulk
  readers do, not as `ref` (#423); its `mean` is `polars-null`, as Python's
  eager `mean` is None, and `sum`, `min`, `max`, `std` and `var` run the
  expression and raise Polars' reason under the verb, without Python's eager
  `sum` hint to call `concat_list`.
- The operators on List and Array columns (#416) follow Python 1.42.1;
  the parity table is `nested-operators-expected.rktd`. Two series pair rows
  and leaves, a flat series broadcasts into each row, and a one-row series
  over the rows; inner lengths must match (no one-element broadcast). A
  plain value beside a List or Array series runs the expression form, as
  Python's `//` does, where Python's eager operator refuses an int or a bool
  (TypeError). `operand-action` classifies the value against the innermost
  leaf dtype and keeps only the flat table's `refuse` and
  `checked-expression`, so an eager integer past the leaf's range is checked
  over the exploded leaves (`series-extremes`) and refused as beside the
  flat series; the nested operand audit (#443) holds every row to Python's
  outcome or a recorded one. A Racket list or hash beside a series stays
  refused, as Python refuses one under every operator but `=` and `!=`. `/`
  is true division with float leaves, unlike the flat integer `/` (#65),
  since flooring needs dtypes the plan does not know; `quotient_field`
  declares the float leaves Polars' `a / b` produces, where it declares the
  supertype leaf. A number beside a List or Array column keeps the leaf
  dtype, as beside a flat column (`(+ (col "u") 1)` on `(list uint8)` is
  `(list uint8)`), where Python 1.42.1 widens it to Int32 or Float64 in the
  nested case only; the parity rows `u8-add-1` and `f32-div-real` are
  recorded deviations (`deviations` in `nested-operators-table.rkt`).
- A Struct series combines with a Struct series, by position. `/` is
  true division, every leaf of the quotient a Float64. Eagerly
  `series-true-div` casts both to a struct of Float64 leaves; in an
  expression the fork's `RustDivide` does the same (#444), and
  `get_struct_div_dtype` declares it at plan time and refuses a field that is
  not a number or a Struct. Both cast to a struct dtype, never to Float64,
  since polars casts an all-null or empty struct to a flat Float64 column:
  Python 1.42.1 raises on an all-null operand and collects a Float64 column
  from no rows (`deviations` in `nested-operators-table.rkt`). Nested structs
  divide too, where Python's expression raises and its eager operator
  divides. Eagerly a plain value beside a Struct series is refused,
  `polars-null` too, as Python's eager operator raises; in an expression it
  goes to Polars, which casts it to the first field's dtype
  (`process_struct_numeric_arithmetic`; `{a: -7} + 1.5` is `{a: -6}`), as
  Python's does.
- `lit` of a list, vector or immutable hash builds that one row as `series`
  does (fields in `string<?` order, where Python keeps a dict's) and a
  scalar literal of it (`expr_lit_scalar`, Python's `lit` path), which
  broadcasts where a literal series does not; `then`, `otherwise` and
  `fill-null` still take flat values only.
- `explode`, `unnest`, `implode`, `as-struct` and `concat-list` (#411) give
  Python 1.42.1's columns. `#:empty-as-null` decides whether an empty row
  becomes a null or no row, `#:keep-nulls` the same for a null row; both
  default to `#t`, where Python deprecates omitting `empty_as_null`, whose
  default Polars 2.0 changes to `False`: ours changes with that crate bump.
  In `as-struct` and `concat-list` a string names a column and any other
  value is a literal, so an integer is a constant there and a column index in
  `select`, `explode` and `unnest`; a symbol is refused, since `lit` would
  read it as a string, and a list is spliced, where Python reads a later one
  as a list literal. On a series `implode` refuses `#:maintain-order`, as
  Python's has none. When exactly one keyword is `#f`, upstream `explode`
  returns wrong rows (#428): with several columns it can pair values from
  different rows, and a width-0 Array column can keep the wrong row. Our fork
  fixes it: each row keeps its own values, a null beside an empty list raises
  "matching element counts" when the columns' row counts then differ, and a
  width-0 Array keeps its rows. The parity table,
  `nested-verbs-expected.rktd`, asserts the right rows where Python's differ.
  `explode` and `unnest` unite their columns as a balanced tree
  (`selector_arg`), since Polars resolves a selector union by recursion and a
  chain of 14,000 overflowed the stack.
- The `list-` functions, `list-eval` and `element` (#412) give Python 1.42.1's
  columns, on a series too (the namespace fact below). A string names a
  column as a position or a
  count (`list-get`, `list-head`, `list-tail`, `list-slice`) and is a literal
  as a value (`list-contains`, `list-join`), as in Python. A negative or null
  literal length, and a float index, are contract violations, where Python
  takes them; a column holding a negative one gives Polars' result, and one
  holding a null a null row, in a chunk of any length (#430), where Python's
  one-row chunk gives the whole list or raises. With no length, `list-slice`
  from a column's offset of exactly -2^63 loses the last element, which Python
  keeps. `list-tail` on a list or pair is `racket/base`'s, which drops
  elements where the namespace's keeps them. `list-reverse`, `list-drop-nulls`
  and `list-unique` are `list.eval`, and `list-n-unique`, `list-any` and
  `list-all` `list.agg`, over `(element)`; `list-first`, `list-last` and
  `list-head` are `get` and `slice`. `list-sum` of Int8, Int16, UInt8 or
  UInt16 elements is Int64, and `list-n-unique` counts null as a value. Polars
  evaluates a nested `list-eval` by recursion: about 250 levels overflow the
  stack and end the process, as in Python. `list-filter` is `list.eval` of a
  filter, as Python's is, so its errors say `list.eval`, and `list-item` is
  `list.agg` of `item`. An integer literal in `list-agg` is Int32, as in
  Python. `list-arg-min` over nested lists counts a null inner list as the
  least, `list-std` of dates is null Float64 though the lazy schema names a
  temporal dtype, and `list-diff` of a UInt64 above 2^63-1 is null, all as in
  Python. `list-agg` of `(std (element) #:ddof 0)` over a list of one null is
  0.0, as in Python, where `list-std` gives null. Our fork fixes Polars'
  faults here (#430, #431: F-A1 to F-A5, the fork paragraph), and the
  parity table, `list-namespace-expected.rktd`, asserts the right result where
  Python's differs: `list-min` and `list-max` compare categories by name, not
  code; `list-contains` of a list or struct beside a null row gives null, and
  of a null one-row item under `#:nulls-equal #f` gives all null, where
  upstream panics; `list-get` at -2^63 is out of bounds, where upstream
  panics; `list-agg` of a literal, and of an aggregate over Null or Struct
  elements beside a null row, gives a value per list; `list-diff` with
  `'drop` past a list's end gives `()`, and of all-null rows its schema's
  dtype; and `list-join` broadcasts one row over several separators, where
  upstream keeps only the first.
- Every `str-`, `dt-`, `list-`, `arr-` and `struct-` function takes a series
  (#431), as Python's `Series.str` and the rest do, through
  `series-through-expr`: the result keeps the series' name, one that reads as
  a pattern too, where Python raises. A string argument names a column of a
  frame that holds only the series, and a series as any other argument is a
  contract violation, where Python lifts it. `struct-field` on a series takes
  one name or index and gives the field's name; a pattern gives its first
  field, as Python's does, and raises when no field matches.
  `str-json-decode` on a series infers a missing dtype
  (`series_str_json_decode`) from `#:infer-schema-length` rows, 100 by
  default, so a float past row 100 is truncated in an integer column, as in
  Python. `name-prefix-fields` and `name-suffix-fields` take no series. The
  record is `series-receivers-expected.rktd`, and
  `polars/tests/generic/series-receivers.rkt`'s table names every function of
  the five namespaces: a new one needs a row.
- The `arr-` and `struct-` functions (#413) give Python 1.42.1's columns;
  `struct-unnest` of a series is `(unnest (dataframe s) name)`. A
  string names an index or count column (`arr-get`, `arr-head`, `arr-tail`,
  `arr-slice`) and is a literal as a value (`arr-contains`, `arr-join`), as
  for lists. `#:as-array` on `arr-head`, `arr-tail` and `arr-slice` needs
  literal counts, since the width must be known; without it they give a List,
  as Python's do. `struct-field` takes one exact integer (a position) or names
  and regexps, and gives the fields in the struct's order, not the
  argument's. `arr-n-unique`, `arr-any` and `arr-all` are `arr.agg`, and
  `arr-reverse` and `arr-unique` `arr.eval`, over `(element)`; `arr-first`,
  `arr-last` and `arr-head` are `get` and `slice`; `arr->list` is
  `arr.to_list`, not a cast. Our fork fixes Polars' faults here (#436), and
  the parity tables, `arr-namespace-expected.rktd` and
  `struct-namespace-expected.rktd`, assert the right result where Python's
  differs. `arr-min`, `arr-max`, `arr-get`, `arr-first` and `arr-last` read
  null under a null row from a join or `when` (A1); `#:as-array` keeps a
  temporal or categorical leaf (A5) and a null row (A4); `list-contains` and
  `arr-contains` of null on Null lists answer every row (L1);
  `struct-rename-fields` with the wrong number of names is an error;
  `arr-eval` of a width-0 date or categorical array works (A6);
  `struct-json-encode`, `write-json` and `write-ndjson` read a sliced List of
  Arrays' or of Structs' nulls from the right rows; `arr-min` and `arr-max`
  read any element (A2) and, with `arr-sum`, width 0 (A3); `arr-contains` of a
  nested value beside a null row gives null (A7); `arr-get` at -2^63 is out of
  bounds (A8), a null index gives null and an index past 2^63-1 is out of
  bounds (A9); `arr-reverse` and `arr-unique` of a width-0 nested array over
  several chunks work (A10); `struct-json-encode` of a binary field raises
  (S2); and a field literally named `*` or `^...$` no longer panics in
  `struct-field` and `struct-unnest` (S3), though `"*"` is still the wildcard
  there. An elementwise `arr-eval` with a temporal or categorical result,
  which Python panics on, is upstream 0.55.2's `from_aligned_values`; the fork
  fixes only its width-0 branch. `arr-mean` of a temporal leaf is Float64,
  where `list-mean` keeps the dtype (Python's too). An index series longer
  than a one-row frame gives one row per index (A11): that is Polars' one-row
  broadcasting, as for `+` and `list-get`. `cast` from an Array of List to a
  List of List after `when`, which panics in Python 1.42.1 (A12), is right on
  0.55.2 and has a test.
- `struct-with-fields` and `field` (#419) are Python's `struct.with_fields` and
  `pl.field`: every spec reads the **original** struct, a replaced field keeps
  its place and new ones follow in order, and a null outer row stays null. A
  string spec is a **frame column**, lifted with `col` (so `"*"` and `^...$`
  are `col`'s), not a field. `field` takes names only: `"*"` and `^...$` are
  literal field names, as in Python, and in a nested `struct-with-fields` it
  sees only the innermost struct. Outside one, Polars' "`pl.field()` called
  outside of struct context" is respelled "`field` called outside of
  struct-with-fields" (`reason.rkt`), under every verb. `name-prefix-fields`
  and `name-suffix-fields` rename a struct's top-level fields and keep the
  column's name. Around a `struct-with-fields` nested in another,
  `name-prefix-fields` leaves the inner `field` unresolved, "field not found",
  as in Python (`with-fields-nested-prefix-raises`).
- A `name-map` procedure (#51) never runs inside a foreign call: on Racket CS
  an escape, a blocked thread or a full pipe there aborts the process. The
  Rust map holds answers only. A query that meets an unanswered name fails
  with "name map #<id> has no answer for", and `call/answered`
  (`reason.rkt`), under every `call/foreign-error`, takes the names the map
  wants, asks the procedure (`name-maps.rkt`) and runs the thunk again; so a
  thunk given to `call/foreign-error` must be safe to run twice.
  `lazyframe_probe_names` first has that map want all the names one stage of
  the plan asks it for: the first that fails, so no made-up name comes from an
  earlier stage, and up to one an inner map makes up (an owner numbers inner
  maps first). The first answer to a name is kept, whichever query asked. Each place owns its maps. A procedure is let go at the
  next `name-map` after Polars drops its map, and never if it refers to the
  expression or plan that holds the map.
- `(/ e)` divides 1 by `e`, so Polars would name it after the literal;
  `expr_named_as` gives it `e`'s name with the renamings `e` carries.
- `value-counts`, `rle`, `rle-id`, `str-extract-groups` and `list->struct`
  (#420): reference entries and `struct-results-expected.rktd`. Deviations:
  `list->struct` resolves its names in Racket, so a repeated name from the
  `#:fields` procedure raises at the call, not when the plan runs; on a series
  the three counts run over `all()`, so a name that reads as a pattern is its
  name, and `rle`/`rle-id` work where Python raises.
- `str-split`, `str-split-exact`, `str-splitn` and `str-json-decode` (#414)
  give Python 1.42.1's columns: reference entries and
  `str-nested-expected.rktd`. A string `by` is the separator itself, a
  literal, never a column name. `#:strict` needs `#:literal #f`, where Python
  ignores it. The struct of `str-split-exact` and `str-splitn` is never null:
  a null row gives null fields. A literal `#:inclusive` split of `""` is `()`
  where a regex one is `("")`, as in Python (`split-regex-inclusive`). A
  number that does not fit `str-json-decode`'s integer dtype is null. An Array
  at any depth is decoded as a List and strictly cast (#446), so a row of
  another length raises and a scalar is an array of width 1; Python panics on
  it, and the record's `jd-array` cases are its `json_decode` to lists and
  `cast`. A Decimal that does not fit raises, a float too (F-D1, the fork
  paragraph), where Python gives a value outside the precision
  (`jd-decimal-float-overflow`). A binary dtype is refused by
  `json-decode-dtype/c`, where Python panics, and a count `n` above 1024 by
  `field-count/c`, as is `list->struct`'s
  `#:upper-bound`: Polars sets aside a column
  of the frame's height per field before it splits. A row that is not one
  JSON value raises (F-J1, the fork paragraph), where Python moves values
  between rows (`jd-blank-row`, `jd-comma-row`, `jd-torn-rows` record
  Python's columns), as does a raw NUL byte, after which Python drops the
  rest of the row (`jd-nul-in-number-raises` and its two neighbours). Also
  refused is a datetime zone other than `"UTC"` and the spellings Polars
  reads as it (`"utc"`, `"+00:00"`,
  `"00:00"`): Polars decodes no other zone, and Python raises "timezone offset
  must be of the form" when the plan runs, even on an empty column
  (`jd-named-zone-raises`). A bare `'duration` is microseconds, as
  `pl.Duration` is.
- `ref` and the bulk conversions (`series->list`, `in-series`, …) return a
  datetime with its column's full precision (#100), as the gregor `datetime`
  of that instant, where Python's `to_list` stops at microseconds; `ref` reads
  the physical value through the bulk copy, so the two cannot disagree. The
  conversions raise on an unsupported dtype, `binary` included (#99), even
  when every entry is null. The series printer shows a binary value as
  Python 1.42.1's series repr does, read through `series_copy_binary` for
  the shown rows only and at most 61 bytes of each value (its
  `max_value_len`; the copy still reports each value's full length): bytes
  `!` to `~` as themselves, any other as `\xNN`, cut after 60 bytes with
  `"…` (Python's `POLARS_FMT_STR_LEN`, doubled, is not read). It is total: a cell that raises prints `#<cannot print:
  ...>`, and a series whose header raises `#<series: cannot print: ...>`
  (#250).
- A regexp given to `col` / `exclude` keeps its Racket meaning:
  `polars/private/column-pattern.rkt` rewrites `#rx` and `#px` syntax into the
  Rust regex crate's, and the oracle test in
  `polars/tests/generic/selectors.rkt` checks the selection against
  `regexp-match?`. It never emits the crate's `(?i`, whose Unicode folding
  differs from Racket's; it expands case-insensitive literals and ranges
  itself. `\p{...}` classes follow each side's Unicode tables, and Racket
  misjudges some classes above U+00FF (#85), so the oracle's names stay out of
  both. `\p{C}` is the general categories the running Racket reads it as,
  probed when the module is instantiated from one character of each
  category (Cs has none): Cc, Cf, Cn and So on 9.3, Cc, Cf, Cn and Co on
  9.4's pre-release, where Unicode's C is Cc, Cf, Cs, Co and Cn (#146);
  every other name reads the same on both. Lookaround, backreferences,
  atomic groups and conditionals, which the crate lacks, are rejected by
  `col` and `exclude`, naming the construct (#151).

## Documentation

- Scribble only; nothing explanatory in source comments. A comment survives
  only if it states an invariant the code cannot show.
- `polars/scribblings/utils.rkt` is the `mz.rkt` analogue: it re-exports
  `scribble/manual` and `scribble/example`, holds the `for-label` shadowing
  list once, and builds the evaluator (`make-polars-eval`).
- **Examples run at doc-build time.** Write `@examples[#:eval ev #:label #f ...]`,
  never hand-pasted `@verbatim` output; `eval:error` for an expected failure;
  `#:hidden` for setup. A broken example fails the build, on the package
  server too.
- **Every guide or reference example is a test case.** The PR that adds or
  changes an example adds a test in the module's file under `polars/tests/`
  (or its inline `test` submodule until #256 moves it) asserting the same
  result, or, for an `eval:error`, the failure and its `who:`. The examples
  themselves run under `raco test`, so one that raises unexpectedly or
  writes to stderr fails the run, but their results are not asserted
  (#152). An `eval:error` shows a failure that is the behaviour being
  documented, with a message that names the function the reader called; an
  example that errors because of a gap, or blames an internal binding, is a
  bug (#151).
- Every `@section` has an explicit `#:tag`. Guide chapters mirror the upstream
  user guide in fluent style with terse prose; where a binding has no
  spelling for an upstream call, say so in an "API gap" note rather than
  quietly working around it.
- **Every new public name or keyword ships in the same PR with** (a) a
  reference entry whose live `@examples` exercise it, including an
  `eval:error` for a failure it reports; (b) guide coverage wherever the
  upstream user guide covers the feature: a snippet in the matching chapter
  of `polars/scribblings/guide/` and in its paired `user-guide/` `.rkt` and
  `.py` scripts; and (c) a numbered example `examples/NN-<area>-<topic>.rkt`
  at the next free number, which the `examples` gate runs. An example is
  self-contained, prints its results, needs no network, and deletes any file
  it writes.

## Verification

- **`nix flake check` is the CI-equivalent** (sixteen checks: cargo tests, the
  Racket build with docs, tests, guide scripts, examples and bench tests,
  `cargo fmt --check`, the Racket version floor, `no-syntax-rule`,
  `no-inline-tests`, `rustls-only`, `no-dynamic-wind`, `shell-lint`,
  `grep-gates-test`, `docs-check-test`, `install-native-libs`, `devshell-home`,
  `release-toolchain`, the rustc pin, `build-so-darwin`,
  `scripts/test-build-so.sh`'s stub test of `build-so.sh darwin`, and
  `polars-fork`, every polars crate from the fork at one rev).
  `nix build .#racket` runs only the second and is not enough. It does not
  cover CI's Lint job (`raco test lint` and the Resyntax run).
- CI's `Racket pre-release tests` job (`nix.yml`) runs `raco test -e
  --timeout 600 -c polars` on Racket's current pre-release
  (`Bogdanp/setup-racket`, `version: pre-release`), so a release
  candidate's regression shows before pkg-build reports it (#146). It runs
  after the flake checks and takes their Linux leg's library, which that
  leg copies out of its store (`nix build .#rust --max-jobs 0`, which
  builds nothing) and uploads as the artifact `libcompat-nix-x86_64-linux`,
  kept a day; magic-nix-cache is no hand-off, since the Actions cache
  behind it throttles uploads. Without the artifact (that leg failed before
  the upload) the job fails at `Check libcompat`. The job downloads it
  under `$RUNNER_TEMP`, outside the linked package, and has no nix. The
  library's RUNPATH names nix's glibc and gcc in a store the runner lacks,
  so its NEEDED entries (`libgcc_s.so.1`, `libm.so.6`, `libc.so.6`,
  `ld-linux-x86-64.so.2`) resolve from the system's, and it needs
  `GLIBC_2.39` (`pidfd_spawnp`, `pidfd_getpid`), which ubuntu-24.04 has.
  That floor is nixpkgs' glibc's, whatever image the flake leg runs on,
  so a nixpkgs refresh can raise it.
- nix builds from the **git-tracked tree**: `git add -A` before any nix
  command, or a new file fails with "file not found for module".
- Each worktree gets its own `PLTUSERHOME`, keyed on its root as
  `git rev-parse --show-toplevel` gives it (`scripts/devshell-home.sh`, which
  the dev shell's hook sources), so a trailing slash, a symlink or a
  subdirectory reaches the same home (#158), inside a git hook too, whose
  `GIT_DIR` it ignores. Outside git the key is the
  directory's real path, so a subdirectory has its own. With no home to key
  (`HOME` unset, say) the hook says so in one line and skips the setup. The
  `devshell-home` gate and flake check hold it there. In a fresh
  one, `raco setup --pkgs threading-doc` once, or the manual's `~>` link is an
  undefined tag, which fails the `docs` gate, and `threading-doc` looks unused.
- `scripts/docs-check.sh` (the `docs` gate, and the flake's Racket build) runs
  `raco setup` over `rkt-polars` and fails on an `undefined tag` or a key
  collected `multiple times` in its log, or a `badlink` in the rendered
  manual: `raco setup` and `raco scribble` only warn about these and exit 0.
  It sees the warnings only on a run that renders the manual, so that run
  records them in `polars/doc/polars.docs-check-warnings` (the dev shell's
  setup on entry too, through `--record`, which writes no GitHub Actions
  annotations) and a run that does not reads them back. The record starts
  with a copy of Scribble's build stamp, `stamp.sxref`, which names the
  render's inputs, since a render within the record's second has its mtime.
  With no record, or one whose stamp is not the manual's or that is older
  than `index.html` (a render after a dependency's manual changes, such as
  installing `threading-doc`, keeps the stamp), it deletes `stamp.sxref` and
  renders the manual again. Each run holds
  `polars/doc/polars.docs-check-lock` (a symbolic link naming its pid,
  created by `ln -s`, since macOS has no `flock`) while it renders and
  records, waiting up to `DOCS_CHECK_LOCK_TIMEOUT` seconds for a holder that
  is running, and releases it only while it names its own pid; it removes a
  lock whose pid is not running, which a `SIGKILL` leaves behind, holding
  the lock's `.reap` link meanwhile. `--scan LOG DOC-DIR`
  checks a saved log, and `scripts/docs-check-test.sh` (the `docs-check-test`
  gate, a push gate and a flake check) runs it on the fixtures in
  `scripts/docs-check-fixtures/`.
- After any Rust change: `nix run .#copy-native-libs`, or the Racket tests run
  against the stale library. It and the dev shell's hook copy through
  `scripts/install-native-libs.sh`, which leaves an identical library alone
  and replaces a differing one by a rename, never in place, so a racket in
  another shell that has the old one mapped keeps running (#265); the
  `install-native-libs` gate and flake check hold it there. The script also
  writes a marker beside each library, `.<name>.dev` (gitignored), holding
  the installed bytes' sha256 as exactly 64 lowercase hex digits and a
  newline (any other content, or a directory, is a stale marker), by rename
  after hashing the source, and leaves it alone when it already holds that
  hash (#306). A hash, not mtimes, since a checkout or a copy rewrites
  those. The pre-installer (`polars/private/install-compat.rkt`) stages a
  library only from `RKT_POLARS_COMPAT_LIB_PATH`, by the same rename, at
  mode `0755`, leaving an identical one and its mode alone (#267). With a
  native package holding a library installed, it keeps a copy whose marker
  matches and prints one line naming it, or else fails `raco setup` unless
  the package's version, its manifest's native version and every
  `libcompat.*` sha256 match. With neither a package nor a staged copy, it
  only warns, naming the package to install or, on another platform, the
  supported ones; building the manual, whose evaluator requires `polars`,
  then fails `raco setup`, and `raco pkg install --no-docs` installs without
  it. The dev shell does not export
  `RKT_POLARS_COMPAT_LIB_PATH`, which the loader would prefer to the copy
  `nix run .#copy-native-libs` stages; the nix build does.
- The library's module tests live in `polars/tests/`, in the file at the
  module's path under `polars/private/` (`tests/generic/csv.rkt` tests
  `private/generic/csv.rkt`); `tests/main.rkt` tests `polars/main.rkt` and
  `polars/ffi.rkt`. A facade's parts are tested through the facade's file
  (`tests/foreign.rkt`, `tests/expr.rkt`), but `compat-dtype.rkt` and
  `reason.rkt`, which have their own. Three have no library counterpart:
  `generic/csv-options.rkt`, `generic/verb-errors.rkt` and
  `generic/operand-audit.rkt` (with `generic/operand-audit-nested.rkt`); `scribblings/utils.rkt` tests the manual's
  helpers in `polars/scribblings/utils.rkt`. No module under `polars/private/` has a `test`
  submodule: the `no-inline-tests` gate (`scripts/no-inline-tests.sh`, a flake
  check and CI's Lint job) fails on one; it is a grep, which a form split
  across lines escapes, and the exact check is a test in
  `polars/tests/resource.rkt` that reads each module as data. The guide's
  `*-test.rkt`, `bench/` and `lint/` keep theirs. A test file is `#lang
  racket/base` whose body is one `(module+ test ...)`, so `raco test -x` runs
  it, with every require in one `require` at its head. That `require` takes
  every project module through `only-in` or `prefix-in`, never bare:
  `(prefix-in contracted: polars/private/<path>)` for the contracted exports,
  `only-in` for the plain ones, and `(only-in (submod polars/private/<path>
  internal) ...)` for a binding the module does not export or a test calls
  uncontracted. The module's last form, `(module+ internal (provide ...))`,
  provides those, only what a test uses; never `require/expose`. The test-only
  helpers, which test no module, live there too: `test-helpers.rkt`,
  `gc-pressure.rkt`, `generic/test-fixtures.rkt` (its `test` submodule holds
  the reader checks), `generic/operand-audit-record.rkt` and the
  `-table.rkt` and `-classes.rkt` of each operand audit. The `test` blocks of one file
  **merge**: a definition name used in one block collides with the same name
  in another. Rust tests live in `rust/src/tests/`.
- `raco test -e --timeout 600 -c polars` (Racket), `raco test -y -e user-guide` (the
  guide's paired scripts), `raco test -x bench` (strict mode's comparison),
  `cargo test --manifest-path rust/Cargo.toml` (Rust).
- The Racket run takes the modules pkg-build's `raco test --drdr` takes,
  under its stderr rule (#365): every module but those `polars/info.rkt`'s
  `test-omit-paths` lists, the manual's `.scrbl` and their live examples
  included (no `-x`), each in its own process, failing on any write to
  stderr (`-e`): a native one, or a polars warning such as a read's under
  `#:ignore-errors`. `test-omit-paths` leaves the manual's examples to `scribblings/polars.scrbl`, which includes every chapter, so
  each runs once. Unlike pkg-build it allows 600 s a module, where
  `--drdr`'s default is 90 s (`test-timeouts` aside), and it keeps the
  shell's `PLTUSERHOME`, `TMPDIR` and stdin, where pkg-build gives each
  module a fresh home and temporary directory and empty stdin. A single
  file given to `raco test` runs in-process, where `-e` sees only Racket's
  port. A test of a form's native stderr runs it through
  `call-each-in-child` (the `test` submodule of `generic/test-fixtures.rkt`),
  which returns each form's value and stderr, with the forms' stdout
  discarded, or `#f` and the number of forms that returned. The nix sandbox
  has no `/etc/fonts`, and Fontconfig reports the missing config on stderr
  when a module draws (the manual, the guide's `interop-test.rkt` and
  `nycflights-test.rkt`), so the flake's Racket build sets `FONTCONFIG_FILE`
  to a config of its own.
- `raco test -y -e -Q --empty-stdin -j 8 examples` runs every `examples/*.rkt`
  (the `examples` gate, in `push-gates` too; about 12 s). No `-x`: the
  examples have no `test` submodule, so `-x` would run nothing. An example
  is red if it raises, exits non-zero or writes to stderr. The flake's
  Racket check runs it too (`-j 4`), so a broken example fails CI.
- The gates in `.racket-dev.rktd` run all of the above through the
  racket-dev plugin's runner.
- The lint gates are `scripts/no-syntax-rule.sh`,
  `scripts/no-inline-tests.sh` and `scripts/no-dynamic-wind.sh` (greps; no
  shell needed; the last exempts the files
  `polars/tests/dynamic-wind-sites.rktd` names, and the read audit in
  `polars/tests/resource.rkt` holds each of its `(file definition reason)`
  entries to one site), `scripts/shell-lint.sh` (#332: a push gate, a
  flake check and a step of CI's Lint job, run under `nix shell
  --inputs-from . nixpkgs#shfmt nixpkgs#jq`: every file under `scripts/`
  with a shebang is executable, and in shfmt's syntax tree (`--to-json`) no
  `if`, `elif`, `while` or `until` whose condition list ends in a negated
  statement reads `$?` in the first statement of its body, where it is the
  negation's status, not the command's: `cmd || st=$?` first; a script
  shfmt cannot parse is a hit too; it exits 1 on a hit, 2 without `shfmt`
  or `jq` or on a file it cannot list or read), and
  `scripts/resyntax-lint.sh` (dev shell; `fix` applies what it reports).
  The last runs the project's Resyntax suite, `lint/`: the default
  recommendations minus the rules it disables, plus the project's own rules,
  each tested by a `#lang resyntax/test` file (`raco test lint`). `lint/` is
  outside the published package and the nix build never compiles it. A
  review comment that is a semantics-preserving local rewrite becomes a rule
  there; anything else becomes a grep gate. Resyntax is branch `fast` of
  bkc39/resyntax, pinned in `flake.nix`: upstream, faster, with `--jobs`,
  `--cache` and `--make`. The script analyzes `RESYNTAX_JOBS` files at a time
  (default: every core) and, outside CI, skips files unchanged since an
  earlier run, through `~/.cache/resyntax`; the cache misses a change to a
  macro that an unchanged file uses. Never run `resyntax --make` here: it
  compiles `lint/`, and `raco setup --check-pkg-deps` then reads Resyntax as a
  dependency. CI runs the script on every PR; `scripts/resyntax-lint-test.sh`
  (the `resyntax-lint-test` gate, a push gate and a step of CI's Lint job)
  holds its arguments and exit status against a stub.
- A grep that reads files never hides its exit status: in a grep gate 1 is
  no match, and above 1 (a missing directory or file, an unreadable one)
  fails the gate with 2 and says so. `scripts/grep-gates-test.sh` (the
  `grep-gates-test` gate, a push gate and a flake check) runs
  `no-syntax-rule`, `no-inline-tests`, `rustls-only`, `no-dynamic-wind`
  and `shell-lint` on a scratch tree to hold them there, and
  `dependency-catalogs-test`'s check that `scripts/release/catalog-test.sh` reads its catalogs through
  `release_catalogs` and passes no `--from-config`. `docs-check.sh`'s `scan` fails with
  1, as for any warning, on a log it cannot read or a grep error over the
  rendered manual, and `docs-check-test` plants both.
- `nix run .#bench` (the `bench` gate, not in the push subset) fetches the
  nycflights file into `bench/data/` (gitignored) and prints the scoreboard
  (`bench/blog-test.rkt`) and the rkt-polars / Python polars ratio table
  (`bench/perf.rkt`, `bench/perf.py`) for the working tree. Each nycflights
  leg (#88) reports it before and after, from a quiet host: the table's
  header prints the load average, and a Rust build alongside moves ratios
  several-fold. `bench/` is outside the published
  package; nothing under `polars/` may depend on it. A check for API a leg
  has not landed yet resolves it at run time and reports FAIL with the
  reason, so the harness compiles against master.
- `nix run .#bench -- --strict` (the `bench-strict` gate, not in the push
  subset) is the exit gate of the nycflights arc (#88, #90). It exits 1 unless
  every scoreboard check PASSes and every op's rkt/py ratio, as printed to
  two decimals, is within its allowance, and it lists each violation with the
  ratio, the allowance and the issue that owns it. The allowance is 1.2×
  unless the one table in `bench/allowances.rkt` names the op, with its
  issue and the measurement it was set from (today only the f64 matrix, #115).
  An entry is tightened when a run on master moves its op's ratio, and
  deleted once the op is within 1.2×. An op over its allowance is timed
  again, on both sides, before it fails. Each ratio is a median of 5 runs,
  so strict mode needs a quiet host even more than the table does; the
  verdict repeats the load average, the first thing to read on a red run.

## Process

- Arc = an epic issue listing its legs; leg = one PR on a branch
  `<area>/<slug>-<issue>`, title `area: what lands (#issue)`, review packet as
  the first comment, a comment on the epic when it opens.
- Preflight before the first push: gates green, an adversarial review and a
  style read of the diff applied locally.
- `master` requires one review and the maintainer is the only reviewer, so
  merges are `gh pr merge --squash --admin` once the owner approves.
- Follow-ups become issues, never TODO comments.
- A PR that adds a public export bumps `version` in `polars/info.rkt` (the
  third number; the second for a breaking change), so that a dependent can
  require a polars new enough to have it. One bump covers every export up to
  the next release. Racket's version form has no
  trailing `.0`: `0.1`, `0.1.1`, `0.2`. The repo-root `info.rkt` and
  `flake.nix`'s `version` carry the same string. `rust/Cargo.toml` keeps its
  own, and `flake.nix` reads it for the `rkt-polars-compat` derivation, so a
  Racket-side bump does not rebuild the native library. A release is a tag
  of that version, `v<version>`; when `rust/` changed since the published
  Release `v<native-version>`, bump `native-version` and every
  `native/*/info.rkt` version together, and tag and publish
  `v<native-version>` first (`polars/native-libs/BUILDING.md`).
- The toolchain (nixpkgs, the release rustc, the manylinux2014 images, the
  crates within the polars minor) moves only in a refresh PR of its own,
  `scripts/refresh-toolchain.sh`, and a native release ships its build
  (`polars/native-libs/BUILDING.md`); a new polars minor is its own leg.
  A polars bump, a patch release included, starts a fork branch
  `rkt-polars/<version>` at upstream's release commit, reproduces any
  difference between the crates.io release and that commit, and rebases
  onto it each of the old branch's change commits upstream has not made;
  `rust/Cargo.toml` and the flake's `outputHashes` move to its tip.
