"""Writes polars/scribblings/data/arr-namespace-expected.rktd: the columns Python polars gives
for each case of polars/tests/generic/arr-namespace-table.rkt, or the class of the exception
it raises.

Run from the repo root with Python polars 1.42.1:
    python3 -I scripts/arr-namespace-expected.py
"""

import datetime as dt
import pathlib
import sys

import polars as pl

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from rktd import write_frame_table

I64 = pl.Int64
NAN, INF = float("nan"), float("inf")


def arrays(cells, inner, width):
    return pl.Series(cells, dtype=pl.Array(inner, width))


FRAMES = {
    "main": pl.DataFrame({"v": arrays([[3, 1, None], [2, 2, 5], None, [None, None, None]], I64, 3),
                          "i": [0, -1, 0, 5], "n": [2, 1, 1, None], "k": [3, 2, 1, None]}),
    "bools": pl.DataFrame({"b": arrays([[True, False], [False, False], None, [None, True],
                                        [None, None]], pl.Boolean, 2)}),
    "tags": pl.DataFrame({"t": arrays([["b", "a"], ["c", None], None, [None, None]], pl.String, 2),
                          "sep": ["-", None, "+", "/"]}),
    "floats": pl.DataFrame({"v": arrays([[NAN, 1.0], [INF, -INF], [-0.0, 0.5], [NAN, NAN], None],
                                        pl.Float64, 2)}),
    "small": pl.DataFrame({"a": arrays([[127, 127], [-128, -1], None], pl.Int8, 2),
                           "u": arrays([[4294967295, 2], [1, 1], None], pl.UInt32, 2),
                           "f": arrays([[0.1, 1.5], [2.5, 0.5], None], pl.Float32, 2)}),
    "dates": pl.DataFrame({"v": arrays([[dt.date(2024, 3, 1), dt.date(2023, 1, 2)],
                                        [None, dt.date(2020, 1, 1)], None], pl.Date, 2)}),
    "cats": pl.DataFrame({"v": arrays([["tern", "heron"], ["auk", "tern"]], pl.Categorical, 2)}),
    "enums": pl.DataFrame({"v": arrays([["a", "c"], ["b", None], None],
                                       pl.Enum(["c", "a", "b"]), 2)}),
    "deep": pl.DataFrame({"l": arrays([[[1], [2, 3]], [[], None], None], pl.List(I64), 2),
                          "a": arrays([[[1, 2], [3, 4]], [None, [5, 6]], None],
                                      pl.Array(I64, 2), 2),
                          "s": arrays([[{"a": 1}, {"a": 2}], [None, {"a": 3}], None],
                                      pl.Struct({"a": I64}), 2)}),
    "nulls": pl.DataFrame({"v": arrays([[None, None], None], pl.Null, 2)}),
    "width0": pl.DataFrame({"v": arrays([[], []], I64, 0)}),
    "full": pl.DataFrame({"v": arrays([[1, 2, 3], [4, 5, 6]], I64, 3)}),
    "lists": pl.DataFrame({"v": [[1, 2], None], "l": [[1, 2, 3], None],
                           "d": [[dt.date(2024, 1, 2), None, dt.date(2023, 1, 1)], None]}),
    "short": pl.DataFrame({"l": [[1, 2], [3, 4, 5]]}),
    "empty-lists": pl.DataFrame({"l": pl.Series([[], []], dtype=pl.List(I64))}),
    "flat": pl.DataFrame({"v": [1, 2]}),
    "one-row": pl.DataFrame({"v": arrays([[1, 2]], I64, 2)}),
    "width0-nested": pl.concat([pl.DataFrame({"v": arrays([[]], pl.Array(I64, 2), 0)})] * 2,
                               rechunk=False),
    "no-rows": pl.DataFrame(schema={"v": pl.Array(I64, 3), "l": pl.List(I64)}),
    "all-null": pl.DataFrame({"v": arrays([None, None], I64, 2)}),
    "keyed": pl.DataFrame({"g": ["a", "b", "a"],
                           "v": arrays([[2, 1], [3, None], [None, 4]], I64, 2)}),
}
main, keyed = FRAMES["main"], FRAMES["keyed"]

element = pl.element()
v = pl.col("v").arr
t = pl.col("t").arr
b = pl.col("b").arr

FUNCTIONS = {
    "len": v.len(), "sum": v.sum(), "mean": v.mean(), "min": v.min(), "max": v.max(),
    "n-unique": v.n_unique(), "get": v.get(0), "first": v.first(), "last": v.last(),
    "head": v.head(), "tail": v.tail(), "slice": v.slice(1), "contains": v.contains(1),
    "any": v.any(), "all": v.all(), "sort": v.sort(), "reverse": v.reverse(),
    "unique": v.unique(), "join": v.join("-"), "eval": v.eval(element), "to-list": v.to_list(),
}
REDUCTIONS = ["len", "sum", "mean", "min", "max", "n-unique"]
NUMERIC_FRAMES = ["main", "floats", "no-rows", "all-null"]
WIDTH0 = ["len", "mean", "n-unique"]

PART_COUNTS = [("0", 0), ("2", 2), ("9", 9), ("column", "n")]

SELECTIONS = [
    *((f"{name}-{frame}", frame, FUNCTIONS[name])
      for name in REDUCTIONS for frame in NUMERIC_FRAMES),
    *((f"{name}-width0", "width0", FUNCTIONS[name]) for name in WIDTH0),
    ("sum-bool", "bools", b.sum()),
    ("sum-int8", "small", pl.col("a").arr.sum()),
    ("sum-uint32-wraps", "small", pl.col("u").arr.sum()),
    ("mean-float32", "small", pl.col("f").arr.mean()),
    ("mean-strings", "tags", t.mean()),
    ("n-unique-tags", "tags", t.n_unique()),
    ("get-1", "main", v.get(1)),
    ("get-3-raises", "main", v.get(3)),
    ("get-3-oob", "main", v.get(3, null_on_oob=True)),
    ("get-column-oob", "main", v.get("i", null_on_oob=True)),
    ("get-column-null-raises", "main", v.get("n")),
    ("get-minus-1", "main", v.get(-1)),
    ("get-deep", "deep", pl.col("l").arr.get(1)),
    ("first", "main", v.first()),
    ("last", "main", v.last()),
    ("first-width0", "width0", v.first()),
    ("last-all-null", "all-null", v.last()),
    ("head-default", "main", v.head()),
    ("tail-default", "main", v.tail()),
    *((f"{name}-{tag}", "main", part(n))
      for name, part in [("head", v.head), ("tail", v.tail)] for tag, n in PART_COUNTS),
    ("slice-1", "main", v.slice(1)),
    ("slice-minus-2-1", "main", v.slice(-2, 1)),
    ("slice-minus-9-7", "main", v.slice(-9, 7)),
    ("slice-9-1", "main", v.slice(9, 1)),
    ("slice-columns", "main", v.slice("i", "n")),
    ("as-array-head-2", "full", v.head(2, as_array=True)),
    ("as-array-head-9", "full", v.head(9, as_array=True)),
    ("as-array-head-0", "full", v.head(0, as_array=True)),
    ("as-array-tail-2", "full", v.tail(2, as_array=True)),
    ("as-array-slice-1", "full", v.slice(1, as_array=True)),
    ("as-array-slice-9-1", "full", v.slice(9, 1, as_array=True)),
    ("as-array-width0", "width0", v.head(1, as_array=True)),
    ("contains-2", "main", v.contains(2)),
    ("contains-column", "main", v.contains(pl.col("k"))),
    ("contains-null", "main", v.contains(None)),
    ("contains-null-unequal", "main", v.contains(None, nulls_equal=False)),
    ("contains-string-raises", "main", v.contains("x")),
    ("contains-nan", "floats", v.contains(NAN)),
    ("contains-categorical", "cats", v.contains("tern")),
    ("contains-enum", "enums", v.contains("a")),
    ("contains-enum-outside-raises", "enums", v.contains("z")),
    ("any", "bools", b.any()),
    ("any-keep-nulls", "bools", b.any(ignore_nulls=False)),
    ("all", "bools", b.all()),
    ("all-keep-nulls", "bools", b.all(ignore_nulls=False)),
    ("any-strings-raises", "tags", t.any()),
    ("all-strings-raises", "tags", t.all()),
    ("sort-main", "main", v.sort()),
    ("sort-descending", "main", v.sort(descending=True)),
    ("sort-nulls-last", "main", v.sort(nulls_last=True)),
    ("sort-descending-nulls-last", "main", v.sort(descending=True, nulls_last=True)),
    ("sort-strings", "tags", t.sort()),
    ("sort-dates", "dates", v.sort()),
    ("sort-categoricals", "cats", v.sort()),
    ("reverse-main", "main", v.reverse()),
    ("reverse-tags", "tags", t.reverse()),
    ("unique-main", "main", v.unique().list.sort()),
    ("unique-stable", "main", v.unique(maintain_order=True)),
    ("unique-tags", "tags", t.unique(maintain_order=True)),
    ("join-default", "tags", t.join("-")),
    ("join-keep-nulls", "tags", t.join("-", ignore_nulls=False)),
    ("join-column", "tags", t.join(pl.col("sep"))),
    ("join-integers-raises", "main", v.join("-")),
    ("join-categorical-raises", "cats", v.join("-")),
    ("eval-double", "main", v.eval(element * 2)),
    ("eval-rank", "main", v.eval(element.rank())),
    ("eval-cum-sum", "main", v.eval(element.cum_sum())),
    ("eval-cast", "main", v.eval(element.cast(pl.String))),
    ("eval-filter", "main", v.eval(element.filter(element > 1), as_list=True)),
    ("eval-sum", "main", v.eval(element.sum(), as_list=True)),
    ("eval-implode", "main", v.eval(element.implode(), as_list=True)),
    ("eval-sum-raises", "main", v.eval(element.sum())),
    ("eval-literal-raises", "main", v.eval(pl.lit(5))),
    ("eval-column-raises", "main", v.eval(pl.col("k"))),
    ("to-list", "main", v.to_list()),
    ("to-list-deep", "deep", pl.col("a").arr.to_list()),
    ("to-array-3", "lists", pl.col("l").list.to_array(3)),
    ("to-array-0", "empty-lists", pl.col("l").list.to_array(0)),
    ("to-array-wrong-width-raises", "short", pl.col("l").list.to_array(2)),
    ("to-array-dates", "lists", pl.col("d").list.to_array(3)),
    ("to-array-no-rows", "no-rows", pl.col("l").list.to_array(3)),
    ("to-array-on-array-raises", "main", pl.col("v").list.to_array(3)),
    ("over-len", "keyed", v.len().over("g")),
    ("over-sum", "keyed", v.sum().over("g")),
    ("over-sort", "keyed", v.sort().over("g")),
    ("over-eval", "keyed", v.eval(element * 2).over("g")),
    *((f"{name}-{frame}-raises", frame, e) for frame in ["flat", "lists"]
      for name, e in FUNCTIONS.items()),
    ("min-strings-panics", "tags", t.min()),
    ("max-dates-panics", "dates", v.max()),
    ("sum-width0-panics", "width0", v.sum()),
    ("min-width0-panics", "width0", v.min()),
    ("max-width0-panics", "width0", v.max()),
    ("head-as-array-null-row-panics", "main", v.head(1, as_array=True)),
    ("head-as-array-all-null-panics", "all-null", v.head(1, as_array=True)),
    ("eval-identity-dates-panics", "dates", v.eval(element)),
    ("eval-cast-dates-panics", "full", v.eval(element.cast(pl.Date))),
    ("contains-list-null-row-panics", "deep", pl.col("l").arr.contains(
        pl.concat_list(pl.lit(1)).cast(pl.List(I64)))),
    ("get-int64-min-panics", "main", v.get(-2**63, null_on_oob=True)),
    ("reverse-width0-nested-stacked-panics", "width0-nested", v.reverse()),
    ("get-index-series-one-row", "one-row", v.get(
        pl.concat_list(pl.lit(0), pl.lit(1)).explode())),
]

TABLE = [
    *((name, lambda frame=frame, e=e: FRAMES[frame].select(e)) for name, frame, e in SELECTIONS),
    ("agg-len", lambda: keyed.group_by("g").agg(v.len()).sort("g")),
    ("agg-sum", lambda: keyed.group_by("g").agg(v.sum()).sort("g")),
    ("agg-sort", lambda: keyed.group_by("g").agg(v.sort()).sort("g")),
    ("agg-eval", lambda: keyed.group_by("g").agg(v.eval(element * 2)).sort("g")),
    ("agg-contains", lambda: keyed.group_by("g").agg(v.contains(4)).sort("g")),
    ("filter-sum", lambda: main.filter(v.sum() > 4)),
    ("filter-contains", lambda: main.filter(v.contains(1))),
    ("filter-first", lambda: main.filter(v.sort().arr.first() == 2)),
    ("key-sum", lambda: keyed.group_by(v.sum().alias("n")).agg(pl.col("g").count()).sort("n")),
    ("key-sort", lambda: keyed.group_by(v.sort().alias("n")).agg(
        pl.col("g").count()).sort("g", "n")),
]

write_frame_table("arr-namespace-expected", TABLE)
