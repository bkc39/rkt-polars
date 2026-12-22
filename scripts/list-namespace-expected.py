"""Writes polars/scribblings/data/list-namespace-expected.rktd: the columns Python polars gives
for each case of polars/tests/generic/list-namespace-table.rkt, or the class of the exception
it raises.

Run from the repo root with Python polars 1.42.1:
    python3 -I scripts/list-namespace-expected.py
"""

import datetime as dt
import pathlib
import sys

import polars as pl

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from rktd import write_frame_table

I64 = pl.Int64
NAN, INF = float("nan"), float("inf")


def lists(cells, inner):
    return pl.Series(cells, dtype=pl.List(inner))


FRAMES = {
    "main": pl.DataFrame({"v": [[3, 1, None, 3], [], None, [2]], "i": [0, 0, 0, -1],
                          "n": [2, 1, 1, None], "k": [3, 1, 2, 2]}),
    "bools": pl.DataFrame({"b": [[True, False], [False], [], None, [None]]}),
    "tags": pl.DataFrame({"t": [["b", "a", "b"], ["c", None], None, [], [None]],
                          "sep": ["-", None, "+", "/", "/"]}),
    "floats": pl.DataFrame({"v": [[NAN, 1.0, None], [INF, -INF], [-0.0, 0.5], [NAN], []]}),
    "small": pl.DataFrame({"a": lists([[127, 127], [-128, -1], None], pl.Int8),
                           "u": lists([[4294967295, 2], [1], None], pl.UInt32),
                           "f": lists([[0.1, 1.5], [], None], pl.Float32)}),
    "dates": pl.DataFrame({"v": [[dt.date(2024, 3, 1), dt.date(2023, 1, 2), None], [], None]}),
    "enums": pl.DataFrame({"v": lists([["a", "c"], ["b", None], None], pl.Enum(["c", "a", "b"]))}),
    "cats": pl.DataFrame({"v": lists([["tern", "heron"], ["auk", "tern"]], pl.Categorical)}),
    "deep": pl.DataFrame({"v": [[[1], [2, 3], None], None, [[]], []],
                          "s": [[{"a": 2}, {"a": 1}, {"a": 2}], None, [{"a": 3}], []]}),
    "filled": pl.DataFrame({"v": [[[1], [2]], [[2]]], "s": [[{"a": 1}, {"a": 2}], [{"a": 2}]]}),
    "nulls": pl.DataFrame({"v": lists([[None, None], [], None], pl.Null)}),
    "arrays": pl.DataFrame({"v": pl.Series([[1, 2], None], dtype=pl.Array(I64, 2))}),
    "flat": pl.DataFrame({"v": [1, 2]}),
    "no-rows": pl.DataFrame(schema={"v": pl.List(I64)}),
    "singles": pl.DataFrame({"v": [[1], [None], None]}),
    "empty-first": pl.DataFrame({"v": [[], [1]]}),
    "keyed": pl.DataFrame({"g": ["a", "b", "a"], "v": [[2, 1], [3], [None, 4]]}),
}
main, tags, keyed = FRAMES["main"], FRAMES["tags"], FRAMES["keyed"]

element = pl.element()
v = pl.col("v").list
t = pl.col("t").list
b = pl.col("b").list

REDUCTIONS = {"len": v.len(), "sum": v.sum(), "mean": v.mean(), "min": v.min(), "max": v.max(),
              "n-unique": v.n_unique(), "median": v.median(), "arg-min": v.arg_min(),
              "arg-max": v.arg_max(), "std": v.std(), "var": v.var()}
ALL_FRAMES = ["main", "floats", "dates", "nulls", "no-rows", "deep"]
DEFINED = {"sum": ["main", "floats", "nulls", "no-rows"],
           "min": ["main", "floats", "dates", "nulls", "no-rows"],
           "max": ["main", "floats", "dates", "nulls", "no-rows"],
           "std": ["main", "floats", "dates"],
           "var": ["main", "floats"]}

FUNCTIONS = {
    **REDUCTIONS,
    "get": v.get(0), "first": v.first(), "last": v.last(), "head": v.head(), "tail": v.tail(),
    "slice": v.slice(1), "contains": v.contains(1), "any": v.any(), "all": v.all(),
    "sort": v.sort(), "reverse": v.reverse(), "unique": v.unique(), "drop-nulls": v.drop_nulls(),
    "join": v.join("-"), "eval": v.eval(element), "shift": v.shift(), "diff": v.diff(),
    "item": v.item(), "agg": v.agg(element.min()), "filter": v.filter(element > 1),
}

PART_COUNTS = [("0", 0), ("2", 2), ("100", 100), ("column", "n"), ("expression", pl.col("i") + 1)]

SELECTIONS = [
    *((f"{name}-{frame}", frame, e)
      for name, e in REDUCTIONS.items() for frame in DEFINED.get(name, ALL_FRAMES)),
    ("sum-bool", "bools", b.sum()),
    ("sum-int8", "small", pl.col("a").list.sum()),
    ("sum-uint32-wraps", "small", pl.col("u").list.sum()),
    ("sum-strings-raises", "tags", t.sum()),
    ("sum-lists-raises", "deep", v.sum()),
    ("mean-float32", "small", pl.col("f").list.mean()),
    ("mean-strings", "tags", t.mean()),
    ("min-enum", "enums", v.min()),
    ("min-strings", "tags", t.min()),
    ("min-lists-raises", "deep", v.min()),
    ("max-lists-raises", "deep", v.max()),
    ("get-0-raises", "main", v.get(0)),
    ("get-0-oob", "main", v.get(0, null_on_oob=True)),
    ("get-minus-1-oob", "main", v.get(-1, null_on_oob=True)),
    ("get-far-oob", "main", v.get(9, null_on_oob=True)),
    ("get-column", "main", v.get("i", null_on_oob=True)),
    ("get-column-raises", "main", v.get("i")),
    ("get-null-index", "main", v.get(pl.col("n") - 2, null_on_oob=True)),
    ("get-deep", "deep", v.get(1, null_on_oob=True)),
    ("get-only-null-lists", "nulls", v.get(0, null_on_oob=True)),
    ("get-index-length-raises", "main", v.get(pl.col("i").head(2), null_on_oob=True)),
    ("first", "main", v.first()),
    ("last", "main", v.last()),
    ("first-empty", "no-rows", v.first()),
    ("head-default", "main", v.head()),
    ("tail-default", "main", v.tail()),
    *((f"{name}-{tag}", "main", part(n))
      for name, part in [("head", v.head), ("tail", v.tail)] for tag, n in PART_COUNTS),
    ("head-deep", "deep", v.head(1)),
    ("slice-1", "main", v.slice(1)),
    ("slice-minus-3", "main", v.slice(-3)),
    ("slice-minus-2-1", "main", v.slice(-2, 1)),
    ("slice-before-start", "main", v.slice(-9, 7)),
    ("slice-past-end", "main", v.slice(9, 1)),
    ("slice-int64-min", "main", v.slice(-2**63)),
    ("slice-columns", "main", v.slice("i", "n")),
    ("slice-column-literal", "main", v.slice("i", 1)),
    ("slice-literal-column", "main", v.slice(1, "n")),
    ("contains-3", "main", v.contains(3)),
    ("contains-3.0", "main", v.contains(3.0)),
    ("contains-3.5", "main", v.contains(3.5)),
    ("contains-2^40", "main", v.contains(2**40)),
    ("contains-null", "main", v.contains(None)),
    ("contains-null-unequal", "main", v.contains(None, nulls_equal=False)),
    ("contains-3-unequal", "main", v.contains(3, nulls_equal=False)),
    ("contains-column", "main", v.contains(pl.col("k"))),
    ("contains-string", "tags", t.contains("b")),
    ("contains-nan", "floats", v.contains(NAN)),
    ("contains-float32", "small", pl.col("f").list.contains(0.1)),
    ("contains-int8", "small", pl.col("a").list.contains(127)),
    ("contains-categorical", "cats", v.contains("tern")),
    ("contains-enum", "enums", v.contains("a")),
    ("contains-enum-outside-raises", "enums", v.contains("z")),
    ("contains-string-on-integers-raises", "main", v.contains("k")),
    ("contains-boolean-on-integers-raises", "main", v.contains(True)),
    ("contains-list", "filled", v.contains(pl.concat_list(pl.lit(1)).cast(pl.List(I64)))),
    ("contains-struct", "filled", pl.col("s").list.contains(
        pl.struct(pl.lit(1).alias("a")).cast(pl.Struct({"a": I64})))),
    ("any", "bools", b.any()),
    ("any-keep-nulls", "bools", b.any(ignore_nulls=False)),
    ("any-main", "main", v.any()),
    ("any-nulls", "nulls", v.any()),
    ("any-strings-raises", "tags", t.any()),
    ("all", "bools", b.all()),
    ("all-keep-nulls", "bools", b.all(ignore_nulls=False)),
    ("all-main", "main", v.all()),
    ("all-nulls", "nulls", v.all()),
    ("all-strings-raises", "tags", t.all()),
    ("sort-main", "main", v.sort()),
    ("sort-descending", "main", v.sort(descending=True)),
    ("sort-nulls-last", "main", v.sort(nulls_last=True)),
    ("sort-descending-nulls-last", "main", v.sort(descending=True, nulls_last=True)),
    ("sort-strings", "tags", t.sort()),
    ("sort-floats", "floats", v.sort()),
    ("sort-enums", "enums", v.sort()),
    ("sort-categoricals", "cats", v.sort()),
    ("sort-lists", "deep", v.sort()),
    ("sort-structs", "deep", pl.col("s").list.sort()),
    ("reverse-main", "main", v.reverse()),
    ("reverse-tags", "tags", t.reverse()),
    ("reverse-deep", "deep", v.reverse()),
    ("reverse-nulls", "nulls", v.reverse()),
    ("unique-stable-main", "main", v.unique(maintain_order=True)),
    ("unique-stable-tags", "tags", t.unique(maintain_order=True)),
    ("unique-stable-deep", "deep", v.unique(maintain_order=True)),
    ("unique-stable-nulls", "nulls", v.unique(maintain_order=True)),
    ("unique-sorted", "main", v.unique().list.sort()),
    ("drop-nulls-main", "main", v.drop_nulls()),
    ("drop-nulls-tags", "tags", t.drop_nulls()),
    ("drop-nulls-deep", "deep", v.drop_nulls()),
    ("drop-nulls-nulls", "nulls", v.drop_nulls()),
    ("join-default", "tags", t.join("-")),
    ("join-keep-nulls", "tags", t.join("-", ignore_nulls=False)),
    ("join-column", "tags", t.join(pl.col("sep"))),
    ("join-null", "tags", t.join(pl.lit(None, dtype=pl.String))),
    ("join-empty", "tags", t.join("")),
    ("join-integers-raises", "main", v.join("-")),
    ("join-enum-raises", "enums", v.join("-")),
    ("eval-double", "main", v.eval(element * 2)),
    ("eval-rank", "main", v.eval(element.rank())),
    ("eval-filter", "main", v.eval(element.filter(element > 1))),
    ("eval-cum-sum", "main", v.eval(element.cum_sum())),
    ("eval-sum", "main", v.eval(element.sum())),
    ("eval-cast", "main", v.eval(element.cast(pl.String))),
    ("eval-literal", "main", v.eval(pl.lit(5))),
    ("eval-implode", "main", v.eval(element.implode())),
    ("eval-alias", "main", v.eval(element.alias("x"))),
    ("eval-when", "main", v.eval(
        pl.when(element > 1).then(pl.lit("big")).otherwise(pl.lit("small")))),
    ("eval-as-struct", "main", v.eval(
        pl.struct(element.alias("a"), (element * 2).alias("b")))),
    ("eval-uppercase", "tags", t.eval(element.str.to_uppercase())),
    ("eval-year", "dates", v.eval(element.dt.year())),
    ("eval-sort-by", "main", v.eval(element.sort_by(element * -1))),
    ("eval-is-in", "main", v.eval(element.is_in([1, 2]))),
    ("eval-nested", "deep", v.eval(element.list.eval(element * 2))),
    ("eval-no-rows", "no-rows", v.eval(element * 2)),
    ("eval-column-raises", "main", v.eval(pl.col("k"))),
    ("eval-all-raises", "main", v.eval(pl.all())),
    ("eval-regexp-raises", "main", v.eval(pl.col("^k$"))),
    ("eval-nested-column-raises", "main", v.eval(element + pl.col("k").sum())),
    ("eval-nested-flat-raises", "main", v.eval(element.list.eval(element))),
    ("std-ddof-0", "main", v.std(ddof=0)),
    ("var-ddof-0", "main", v.var(ddof=0)),
    ("std-ddof-4", "main", v.std(ddof=4)),
    ("std-ddof-0-one-null", "singles", v.std(ddof=0)),
    ("agg-std-ddof-0-one-null", "singles", v.agg(element.std(ddof=0))),
    ("std-int8", "small", pl.col("a").list.std()),
    ("std-float32", "small", pl.col("f").list.std()),
    ("var-dates-raises", "dates", v.var()),
    ("arg-min-enum", "enums", v.arg_min()),
    ("arg-max-enum", "enums", v.arg_max()),
    ("arg-min-strings", "tags", t.arg_min()),
    ("arg-max-strings", "tags", t.arg_max()),
    ("arg-min-categorical", "cats", v.arg_min()),
    ("shift-default", "main", v.shift()),
    ("shift-minus-1", "main", v.shift(-1)),
    ("shift-0", "main", v.shift(0)),
    ("shift-100", "main", v.shift(100)),
    ("shift-column", "main", v.shift("n")),
    ("shift-negative-column", "main", v.shift("i")),
    ("shift-null", "main", v.shift(pl.lit(None, dtype=I64))),
    ("shift-length-raises", "main", v.shift(pl.col("i").head(2))),
    ("shift-strings", "tags", t.shift()),
    ("diff-default", "main", v.diff()),
    ("diff-drop", "main", v.diff(null_behavior="drop")),
    ("diff-2", "main", v.diff(2)),
    ("diff-minus-1", "main", v.diff(-1)),
    ("diff-0", "main", v.diff(0)),
    ("diff-dates", "dates", v.diff()),
    ("diff-uint32", "small", pl.col("u").list.diff()),
    ("diff-strings-raises", "tags", t.diff()),
    ("diff-enum-raises", "enums", v.diff()),
    ("item-raises", "main", v.item()),
    ("item-allow-empty-raises", "main", v.item(allow_empty=True)),
    ("item-singletons", "singles", v.item()),
    ("item-empty-raises", "empty-first", v.item()),
    ("item-empty-allowed", "empty-first", v.item(allow_empty=True)),
    ("filter-greater", "main", v.filter(element > 1)),
    ("filter-not-null", "main", v.filter(element.is_not_null())),
    ("filter-true", "main", v.filter(pl.lit(True))),
    ("filter-false", "main", v.filter(pl.lit(False))),
    ("filter-equals-max", "main", v.filter(element == element.max())),
    ("filter-integer-raises", "main", v.filter(element)),
    ("filter-column-raises", "main", v.filter(pl.col("k"))),
    ("agg-min-element", "main", v.agg(element.min())),
    ("agg-sum-element", "main", v.agg(element.sum())),
    ("agg-min-plus-max", "main", v.agg(element.min() + element.max())),
    ("agg-element", "main", v.agg(element)),
    ("agg-when", "main", v.agg(
        pl.when(element.sum() > 5).then(pl.lit("big")).otherwise(pl.lit("small")))),
    ("over-len", "keyed", v.len().over("g")),
    ("over-sum", "keyed", v.sum().over("g")),
    ("over-sort", "keyed", v.sort().over("g")),
    ("over-eval", "keyed", v.eval(element * 2).over("g")),
    ("over-median", "keyed", v.median().over("g")),
    ("over-shift", "keyed", v.shift().over("g")),
    ("over-agg", "keyed", v.agg(element.sum()).over("g")),
    *((f"{name}-{frame}-raises", frame, e) for frame in ["flat", "arrays"]
      for name, e in FUNCTIONS.items()),
]

TABLE = [
    *((name, lambda frame=frame, e=e: FRAMES[frame].select(e)) for name, frame, e in SELECTIONS),
    ("agg-len", lambda: keyed.group_by("g").agg(v.len()).sort("g")),
    ("agg-sum", lambda: keyed.group_by("g").agg(v.sum()).sort("g")),
    ("agg-sort", lambda: keyed.group_by("g").agg(v.sort()).sort("g")),
    ("agg-eval", lambda: keyed.group_by("g").agg(v.eval(element * 2)).sort("g")),
    ("agg-median", lambda: keyed.group_by("g").agg(v.median()).sort("g")),
    ("agg-shift", lambda: keyed.group_by("g").agg(v.shift()).sort("g")),
    ("agg-agg", lambda: keyed.group_by("g").agg(v.agg(element.sum())).sort("g")),
    ("agg-filter", lambda: keyed.group_by("g").agg(v.filter(element > 1)).sort("g")),
    ("agg-diff", lambda: keyed.group_by("g").agg(v.diff()).sort("g")),
    ("filter-len", lambda: main.filter(v.len() > 1)),
    ("filter-sum", lambda: main.filter(v.sum() > 1)),
    ("filter-sort", lambda: main.filter(v.sort().list.first() == 2)),
    ("filter-eval", lambda: main.filter(v.eval(element > 2).list.any())),
    ("key-len", lambda: keyed.group_by(v.len().alias("n")).agg(pl.col("g").count()).sort("n")),
    ("key-sum", lambda: keyed.group_by(v.sum().alias("n")).agg(pl.col("g").count()).sort("n")),
    ("key-sort", lambda: keyed.group_by(v.sort().alias("n")).agg(
        pl.col("g").count()).sort("g", "n")),
    ("key-eval", lambda: keyed.group_by(v.eval(element * 2).alias("n")).agg(
        pl.col("g").count()).sort("g", "n")),
]

write_frame_table("list-namespace-expected", TABLE)
