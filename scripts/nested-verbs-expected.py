"""Writes polars/scribblings/data/nested-verbs-expected.rktd: the columns Python polars gives
for each form of polars/tests/generic/nested.rkt's table, or the class of the exception it
raises. explode-pairs-wrong-rows and explode-keeps-wrong-row, and their -tf twins, record
#428's wrong rows.

Run from the repo root with Python polars 1.42.1:
    python3 -I scripts/nested-verbs-expected.py
"""

import pathlib
import sys
import warnings

import polars as pl

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from rktd import Sym, datum, dtype_datum

ROOT = pathlib.Path(__file__).resolve().parent.parent
DATA = ROOT / "polars" / "scribblings" / "data"

I64 = pl.Int64
KEYWORDS = [("tt", True, True), ("tf", True, False), ("ft", False, True), ("ff", False, False)]

rows = pl.DataFrame({"g": ["a", "b", "c", "d"], "v": [[1, 2], [], None, [3]]})
pair = pl.DataFrame({"a": [[1, 2], [], None, [3]], "k": [1, 2, 3, 4],
                     "b": [["x", "y"], [], None, ["z"]]})
arrays = pl.DataFrame({"k": [1, 2], "x": pl.Series([[1, 2], None], dtype=pl.Array(I64, 2))})
array_list = pl.DataFrame({"x": pl.Series([[1, 2], [3, 4]], dtype=pl.Array(I64, 2)),
                           "l": [[5, 6], [7, 8]]})
deep = pl.DataFrame({"ll": [[[1], [2, 3]], None, [[]]],
                     "ls": [[{"a": 1}, {"a": 2}], None, [{"a": 3}]]})
no_rows = pl.DataFrame(schema={"g": pl.String, "v": pl.List(I64), "i": I64})
uneven = pl.DataFrame({"a": [[1, 2]], "b": [[1]]})
groups = pl.DataFrame({"g": ["a", "b", "a"], "v": [[1, 2], [3], [4]]})
paired = pl.DataFrame({"a": [None, [1], []], "b": [[], [1], None]})
widthless = pl.DataFrame({"g": [1, 2, 3], "v": pl.Series([[], None, []], dtype=pl.Array(I64, 0))})
people = pl.DataFrame({"name": ["Ann", "Bob"], "home": [{"city": "Oslo", "zip": 1}, None],
                       "age": [30, 40]})
structs = pl.DataFrame({"s": [{"a": 1, "t": {"b": 2}}], "u": [{"c": 3}], "k": [4]})
selfish = pl.DataFrame({"s": [{"b": 2, "s": 1}]})
fieldless = pl.DataFrame({"k": [1, 2], "s": pl.Series([{}, {}], dtype=pl.Struct({}))})
clash = pl.DataFrame({"a": [1], "s": [{"a": 2}]})
keyed = pl.DataFrame({"k": ["a", "b", "a"], "v": [3, 1, 2]})
points = pl.DataFrame({"x": [1, 2], "y": [3, None], "z": ["p", "q"]})
missing = pl.DataFrame({"x": pl.Series([None, 1], dtype=I64), "y": pl.Series([None, 2], dtype=I64)})
lists = pl.DataFrame({"a": [[1, 2], [3]], "b": [[4], None]})
mixed = pl.DataFrame({"i": [1, 2], "f": [0.5, 1.5], "s": ["a", "b"], "t": [True, False]})
shapes = pl.DataFrame({"r": pl.Series([[1, 2], [3, 4]], dtype=pl.Array(I64, 2)),
                       "q": pl.Series([[5, 6], None], dtype=pl.Array(I64, 2)),
                       "ll": [[[1]], [[2]]], "l": [[1], [2]], "i": [1, 2]})


def keyword_cases():
    for tag, e, k in KEYWORDS:
        yield f"explode-frame-{tag}", lambda e=e, k=k: rows.explode(
            "v", empty_as_null=e, keep_nulls=k)
        yield f"explode-expr-{tag}", lambda e=e, k=k: rows.select(
            pl.col("v").explode(empty_as_null=e, keep_nulls=k))
        yield f"explode-series-{tag}", lambda e=e, k=k: rows["v"].explode(
            empty_as_null=e, keep_nulls=k)


TABLE = [
    *keyword_cases(),
    ("explode-default", lambda: rows.explode("v")),
    ("explode-several", lambda: pair.explode("a", "b")),
    ("explode-several-reversed", lambda: pair.explode("b", "a")),
    ("explode-duplicates", lambda: pair.explode("a", "b", "a")),
    ("explode-list", lambda: pair.explode(["a", "b"])),
    ("explode-regexp", lambda: pair.explode("^[ab]$")),
    ("explode-star", lambda: pair.select("a", "b").explode("*")),
    ("explode-all", lambda: pair.select("a", "b").explode(pl.all())),
    ("explode-exclude", lambda: pair.explode(pl.all().exclude("k"))),
    ("explode-dtype", lambda: pair.select("a", "k").explode(pl.col(pl.List(I64)))),
    ("explode-index", lambda: pair.explode(0, 2)),
    ("explode-array", lambda: arrays.explode("x")),
    ("explode-array-beside-list", lambda: array_list.explode("x", "l")),
    ("explode-list-list", lambda: deep.explode("ll").select("ll")),
    ("explode-list-struct", lambda: deep.explode("ls").select("ls")),
    ("explode-no-rows", lambda: no_rows.explode("v")),
    ("explode-flat", lambda: rows.explode("g")),
    ("explode-flat-no-rows", lambda: no_rows.explode("i")),
    ("explode-flat-expr", lambda: rows.select(pl.col("g").explode())),
    ("explode-flat-series", lambda: rows["g"].explode()),
    ("explode-in-agg",
     lambda: groups.group_by("g").agg(pl.col("v").explode()).sort("g")),
    ("explode-uneven", lambda: uneven.explode("a", "b")),
    ("explode-missing", lambda: rows.explode("zz")),
    ("explode-none", lambda: rows.explode([])),
    ("explode-no-match", lambda: rows.explode("^z.*$")),
    ("explode-not-selector", lambda: rows.explode(pl.col("v").alias("q"))),
    ("explode-pairs-wrong-rows", lambda: paired.explode("a", "b", empty_as_null=False)),
    ("explode-pairs-wrong-rows-tf", lambda: paired.explode("a", "b", keep_nulls=False)),
    ("explode-keeps-wrong-row", lambda: widthless.explode("v", empty_as_null=False)),
    ("explode-keeps-wrong-row-tf", lambda: widthless.explode("v", keep_nulls=False)),
    ("unnest-null-row", lambda: people.unnest("home")),
    ("unnest-every", lambda: structs.unnest()),
    ("unnest-every-of-none", lambda: keyed.unnest()),
    ("unnest-no-columns", lambda: structs.unnest([])),
    ("unnest-no-match", lambda: structs.unnest("^z.*$")),
    ("unnest-several", lambda: structs.unnest("u", "s")),
    ("unnest-dtype", lambda: structs.unnest(pl.col(pl.Struct({"c": I64})))),
    ("unnest-index", lambda: structs.unnest(1)),
    ("unnest-separator", lambda: people.unnest("home", separator="_")),
    ("unnest-empty-separator", lambda: people.unnest(separator="")),
    ("unnest-one-level", lambda: structs.unnest("s")),
    ("unnest-own-name", lambda: selfish.unnest("s")),
    ("unnest-fieldless", lambda: fieldless.unnest("s")),
    ("unnest-fieldless-alone", lambda: fieldless.select("s").unnest("s")),
    ("unnest-clash", lambda: clash.unnest("s")),
    ("unnest-clash-separator", lambda: clash.unnest("s", separator=".")),
    ("unnest-flat", lambda: structs.unnest("k")),
    ("unnest-missing", lambda: structs.unnest("zz")),
    ("implode-select", lambda: keyed.select(pl.col("v").implode())),
    ("implode-unordered", lambda: keyed.select(
        pl.col("v").implode(maintain_order=False).explode().sort())),
    ("implode-broadcasts", lambda: keyed.select("k", pl.col("v").implode())),
    ("implode-no-rows", lambda: keyed.clear().select(pl.col("v").implode())),
    ("implode-list", lambda: lists.select(pl.col("a").implode())),
    ("implode-agg", lambda: keyed.group_by("k").agg(pl.col("v").implode()).sort("k")),
    ("implode-agg-sorted",
     lambda: keyed.group_by("k").agg(pl.col("v").sort().implode()).sort("k")),
    ("implode-over", lambda: keyed.select("k", pl.col("v").implode().over("k"))),
    ("implode-series", lambda: keyed["v"].implode()),
    ("implode-series-no-rows", lambda: keyed.clear()["v"].implode()),
    ("struct-two", lambda: points.select(pl.struct("x", "y"))),
    ("struct-alias", lambda: points.select(pl.struct("x", "y").alias("pt"))),
    ("struct-named-fields", lambda: points.select(
        pl.struct(pl.col("x").alias("a"), (pl.col("y") + 1).alias("b")))),
    ("struct-all", lambda: points.select(pl.struct(pl.all()))),
    ("struct-regexp", lambda: points.select(pl.struct("^[xy]$"))),
    ("struct-dtype", lambda: points.select(pl.struct(pl.col(I64)))),
    ("struct-list", lambda: points.select(pl.struct(["x", "y"]))),
    ("struct-literal", lambda: points.select(pl.struct("x", 9))),
    ("struct-boolean", lambda: points.select(pl.struct("x", True))),
    ("struct-float", lambda: points.select(pl.struct("x", 1.5))),
    ("struct-null", lambda: points.select(pl.struct("x", None))),
    ("struct-literals-only", lambda: points.select(pl.struct(9))),
    ("struct-aggregate", lambda: points.select(pl.struct("x", pl.col("y").sum()))),
    ("struct-all-null", lambda: missing.select(pl.struct("x", "y"))),
    ("struct-cast", lambda: points.select(pl.struct("x", "y", schema={
        "x": pl.Float64, "y": I64}))),
    ("struct-agg",
     lambda: keyed.group_by("k").agg(pl.struct("v", "k").alias("s")).sort("k")),
    ("struct-group-key",
     lambda: points.group_by(pl.struct("x", "z").alias("s")).agg(
         pl.col("y").sum()).sort("y")),
    ("struct-nested", lambda: points.select(pl.struct("x", pl.struct("y").alias("t")))),
    ("struct-duplicate", lambda: points.select(pl.struct("x", pl.col("y").alias("x")))),
    ("struct-heights", lambda: keyed.select(pl.struct("v", pl.col("k").head(2)))),
    ("struct-later-list", lambda: points.select(pl.struct("x", ["y", "z"]))),
    ("concat-lists", lambda: lists.select(pl.concat_list("a", "b"))),
    ("concat-list-scalar", lambda: lists.select(pl.concat_list("a", 9))),
    ("concat-list-null-scalar", lambda: lists.select(pl.concat_list("a", None))),
    ("concat-scalars", lambda: points.select(pl.concat_list("x", "y", 0))),
    ("concat-scalars-alias", lambda: points.with_columns(
        pl.concat_list("x", "y", 0).alias("xs"))),
    ("concat-one-scalar", lambda: points.select(pl.concat_list("x"))),
    ("concat-list-argument", lambda: points.select(pl.concat_list(["x", "y"]))),
    ("concat-all", lambda: lists.select(pl.concat_list(pl.all()))),
    ("concat-int-float", lambda: mixed.select(pl.concat_list("i", "f"))),
    ("concat-int-string", lambda: mixed.select(pl.concat_list("i", "s"))),
    ("concat-int-boolean", lambda: mixed.select(pl.concat_list("i", "t"))),
    ("concat-one-list", lambda: lists.select(pl.concat_list("a"))),
    ("concat-one-array", lambda: shapes.select(pl.concat_list("r"))),
    ("concat-arrays", lambda: shapes.select(pl.concat_list("r", "q"))),
    ("concat-array-int", lambda: shapes.select(pl.concat_list("r", "i"))),
    ("concat-array-list", lambda: shapes.select(pl.concat_list("r", "l"))),
    ("concat-depths", lambda: shapes.select(pl.concat_list("ll", "l"))),
    ("concat-agg",
     lambda: groups.group_by("g").agg(pl.concat_list("v", 0).alias("l")).sort("g")),
    ("concat-agg-aggregates",
     lambda: keyed.group_by("k").agg(
         pl.concat_list(pl.col("v").min(), pl.col("v").max()).alias("l")).sort("k")),
]


def columns(result):
    frame = result.to_frame() if isinstance(result, pl.Series) else result
    return [[c.name, dtype_datum(c.dtype), c.to_list()] for c in frame.get_columns()]


def outcome(thunk):
    try:
        return columns(thunk())
    except Exception as e:
        return [Sym(type(e).__name__)]


warnings.simplefilter("ignore", DeprecationWarning)

out = [";; Generated by scripts/nested-verbs-expected.py from Python polars "
       f"{pl.__version__}; do not edit.",
       "("]
out.extend(f" {datum([Sym(name), *outcome(thunk)])}" for name, thunk in TABLE)
out[-1] += ")"
(DATA / "nested-verbs-expected.rktd").write_text("\n".join(out) + "\n")
