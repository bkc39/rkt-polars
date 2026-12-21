"""Writes polars/scribblings/data/struct-namespace-expected.rktd: the columns Python polars
gives for each case of polars/tests/generic/struct-namespace-table.rkt, or the class of the
exception it raises.

Run from the repo root with Python polars 1.42.1:
    python3 -I scripts/struct-namespace-expected.py
"""

import datetime as dt
import pathlib
import sys
import zoneinfo

import polars as pl

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from rktd import write_frame_table

I64 = pl.Int64
NAN = float("nan")
LONDON = zoneinfo.ZoneInfo("Europe/London")

PERSON = pl.Struct({"age": I64, "name": pl.String})
WIDE = pl.Struct({"l": pl.List(I64), "st": pl.Struct({"x": I64}), "f": pl.Float64,
                  "d": pl.Date, "c": pl.Categorical, "e": pl.Enum(["x", "y"]),
                  "a": pl.Array(I64, 2), "b": pl.Boolean,
                  "z": pl.Datetime("us", "Europe/London"), "du": pl.Duration("us"),
                  "u": pl.UInt64})


def structs(cells, dtype):
    return pl.Series(cells, dtype=dtype)


FRAMES = {
    "people": pl.DataFrame({"person": structs([{"age": 31, "name": "Ann"},
                                               {"age": None, "name": "Bob"}, None], PERSON)}),
    "wide": pl.DataFrame({"s": structs([
        {"l": [1, 2], "st": {"x": 1}, "f": NAN, "d": dt.date(2024, 1, 2), "c": "p", "e": "y",
         "a": [1, 2], "b": True, "z": dt.datetime(2020, 1, 1, tzinfo=LONDON),
         "du": dt.timedelta(microseconds=5000), "u": 18446744073709551615},
        {"l": None, "st": None, "f": -0.0, "d": None, "c": None, "e": None, "a": None, "b": None,
         "z": None, "du": None, "u": None},
        None], WIDE)}),
    "clash": pl.DataFrame({"a": [9, 8], "s": structs([{"a": 1}, {"a": 2}], pl.Struct({"a": I64}))}),
    "star": pl.DataFrame({"s": structs([{"*": 1}], pl.Struct({"*": I64}))}),
    "binary": pl.DataFrame({"b": ["x"]}).select(pl.struct(pl.col("b").cast(pl.Binary)).alias("s")),
    "array-after-null": pl.DataFrame({"s": structs([{"k": None}, {"k": [3, 4]}],
                                                   pl.Struct({"k": pl.Array(I64, 2)}))}),
    "list-of-structs": pl.DataFrame({"v": pl.Series([[{"a": 1}], None],
                                                    dtype=pl.List(pl.Struct({"a": I64})))}),
    "zero-fields": pl.DataFrame({"s": structs([{}, {}], pl.Struct({}))}),
    "unicode": pl.DataFrame({"s": structs([{"é": 1, "λ": "x"}],
                                          pl.Struct({"é": I64, "λ": pl.String}))}),
    "flat": pl.DataFrame({"v": [1, 2]}),
    "lists": pl.DataFrame({"v": [[{"a": 1}], [{"a": 2}, {"a": 3}]]}),
    "no-rows": pl.DataFrame(schema={"s": PERSON}),
    "keyed": pl.DataFrame({"g": ["a", "b", "a"],
                           "s": structs([{"g": 1, "x": 2}, {"g": 3, "x": 4}, {"g": 5, "x": None}],
                                        pl.Struct({"g": I64, "x": I64}))}),
    "masked": pl.DataFrame({"k": [1, 2]}).join(
        pl.DataFrame({"k": [1], "s": [{"a": 1, "b": "x"}]}), on="k", how="left"),
    "points": pl.DataFrame({"p": structs([{"x": 1, "y": "a"}, None, {"x": 3, "y": None}],
                                         pl.Struct({"x": I64, "y": pl.String})),
                            "w": [10, 20, 30]}),
    "deep": pl.DataFrame({"p": structs([{"q": {"r": 1}}, None, {"q": None}],
                                       pl.Struct({"q": pl.Struct({"r": I64})}))}),
    "colliding": pl.DataFrame({"p": structs([{"x": 1, "a_x": 2}],
                                            pl.Struct({"x": I64, "a_x": I64}))}),
    "all-null": pl.DataFrame({"p": structs([None, None], pl.Struct({"x": I64}))}),
}
FRAMES["stacked"] = pl.concat([FRAMES["people"], FRAMES["people"]], rechunk=False)
people, clash, keyed, wide = FRAMES["people"], FRAMES["clash"], FRAMES["keyed"], FRAMES["wide"]
points = FRAMES["points"]

p = pl.col("person").struct
s = pl.col("s").struct
P = pl.col("p")
pt = P.struct
F = pl.field

SELECTIONS = [
    ("field-name", "people", p.field("name")),
    ("field-two", "people", p.field("name", "age")),
    ("field-list", "people", p.field(["name", "age"])),
    ("field-star", "people", p.field("*")),
    ("field-regex", "people", p.field("^n.*$")),
    ("field-regexp", "people", p.field("^n.*$")),
    ("field-overlap", "people", p.field("^.*e$", "age")),
    ("field-none", "people", p.field("^zz$")),
    ("field-index-0", "people", p[0]),
    ("field-index-minus-1", "people", p[-1]),
    ("field-height-raises", "people", p.field("height")),
    ("field-name-and-missing-raises", "people", p.field("name", "zz")),
    ("field-index-5-raises", "people", p[5]),
    ("field-on-flat-raises", "flat", pl.col("v").struct.field("a")),
    ("star-on-flat-raises", "flat", pl.col("v").struct.field("*")),
    ("field-on-list-of-structs-raises", "list-of-structs", pl.col("v").struct.field("a")),
    ("field-in-list-eval", "list-of-structs", pl.col("v").list.eval(
        pl.element().struct.field("a"))),
    ("unnest-people", "people", p.unnest()),
    ("unnest-wide", "wide", s.unnest()),
    ("unnest-zero-fields", "zero-fields", s.unnest()),
    ("unnest-no-rows", "no-rows", s.unnest()),
    ("unnest-stacked", "stacked", p.unnest()),
    ("unnest-on-flat-raises", "flat", pl.col("v").struct.unnest()),
    ("rename-two", "people", p.rename_fields(["years", "who"])),
    ("rename-wide", "wide", s.rename_fields(list("ABCDEFGHIJK"))),
    ("rename-on-flat-raises", "flat", pl.col("v").struct.rename_fields(["a"])),
    ("json-people", "people", p.json_encode()),
    ("json-wide", "wide", s.json_encode()),
    ("json-zero-fields", "zero-fields", s.json_encode()),
    ("json-on-flat", "flat", pl.col("v").struct.json_encode()),
    ("json-on-list", "lists", pl.col("v").struct.json_encode()),
    ("json-no-rows", "no-rows", s.json_encode()),
    ("json-unicode-keys", "unicode", s.json_encode()),
    ("json-binary-panics", "binary", s.json_encode()),
    ("star-field-named-star-panics", "star", s.field("*")),
    ("unnest-field-named-star-panics", "star", s.unnest()),
    ("with-fields-add-replace", "points",
     pt.with_fields((F("x") * 2).alias("z"), F("y").alias("label"), x=F("x") + 10)),
    ("with-fields-unaliased-replace", "points", pt.with_fields(F("x") * 2)),
    ("with-fields-none", "points", pt.with_fields()),
    ("with-fields-spliced", "points", pt.with_fields([F("x").alias("a"), F("y").alias("b")])),
    ("with-fields-frame-column", "points", pt.with_fields("w")),
    ("with-fields-frame-regex", "points", pt.with_fields("^w$")),
    ("with-fields-column-and-field", "points",
     pt.with_fields((pl.col("w") + F("x")).alias("s"))),
    ("with-fields-literal", "points", pt.with_fields(pl.lit(5).alias("k"))),
    ("with-fields-aggregate-broadcasts", "points", pt.with_fields(F("x").sum().alias("s"))),
    ("with-fields-names-cast", "points", pt.with_fields(F(["x", "y"]).cast(pl.String))),
    ("with-fields-names-list-cast", "points", pt.with_fields(F(["x", "y"]).cast(pl.String))),
    ("with-fields-named-as-column", "points", pt.with_fields(F("x").alias("p"))),
    ("with-fields-nested-add", "deep", pt.with_fields(F("q").struct.with_fields(s=F("r") + 1))),
    ("with-fields-nested-lift", "deep", pt.with_fields(F("q").struct.field("r").alias("rr"))),
    ("with-fields-all-null", "all-null", pt.with_fields((F("x") * 2).alias("z"))),
    ("with-fields-zero-fields", "zero-fields", s.with_fields(pl.lit("v").alias("k"))),
    ("with-fields-no-rows", "no-rows", s.with_fields((F("age") * 2).alias("z"))),
    ("with-fields-stacked", "stacked", p.with_fields(F("age").alias("a"))),
    ("with-fields-masked", "masked", s.with_fields(F("a").sum().alias("t"))),
    ("with-fields-wide", "wide", s.with_fields(F("z").alias("z2"), F("e").alias("e2"))),
    ("with-fields-on-as-struct", "points",
     pl.struct("w").struct.with_fields((F("w") + 1).alias("v"))),
    ("with-fields-missing-field-raises", "points", pt.with_fields(F("nope"))),
    ("with-fields-star-is-a-name-raises", "points", pt.with_fields(F("*"))),
    ("with-fields-regex-is-a-name-raises", "points", pt.with_fields(F("^x$"))),
    ("with-fields-string-is-a-column-raises", "points", pt.with_fields("y")),
    ("with-fields-duplicate-raises", "points",
     pt.with_fields(pl.lit(1).alias("z"), pl.lit(2).alias("z"))),
    ("with-fields-nested-scope-raises", "deep",
     pt.with_fields(F("q").struct.with_fields(F("q").alias("s")))),
    ("with-fields-nested-prefix-raises", "deep",
     pt.with_fields(F("q").struct.with_fields(F("r").alias("rr")).name.prefix_fields("a_"))),
    ("with-fields-on-flat-raises", "flat", pl.col("v").struct.with_fields(pl.lit(1).alias("k"))),
    ("with-fields-missing-column-raises", "points", pl.col("zz").struct.with_fields(F("x"))),
    ("field-outside-select-raises", "points", F("x")),
    ("field-outside-list-eval-raises", "lists", pl.col("v").list.eval(F("a"))),
    ("field-beside-struct-field-raises", "points", pt.field("x") + F("x")),
    ("prefix-fields", "points", P.name.prefix_fields("a_")),
    ("suffix-fields", "points", P.name.suffix_fields("_b")),
    ("prefix-empty", "points", P.name.prefix_fields("")),
    ("prefix-nested", "deep", P.name.prefix_fields("a_")),
    ("suffix-nested", "deep", P.name.suffix_fields("_b")),
    ("prefix-twice", "points", P.name.prefix_fields("a_").name.prefix_fields("b_")),
    ("prefix-then-suffix", "points", P.name.prefix_fields("a_").name.suffix_fields("_b")),
    ("prefix-unicode", "points", P.name.prefix_fields("é")),
    ("prefix-collides", "colliding", P.name.prefix_fields("a_")),
    ("prefix-after-alias", "points", P.alias("pp").name.prefix_fields("a_")),
    ("prefix-then-unnest", "points", P.name.prefix_fields("a_").struct.unnest()),
    ("prefix-then-with-fields", "points",
     P.name.prefix_fields("a_").struct.with_fields(F("a_x").alias("k"))),
    ("prefix-zero-fields", "zero-fields", pl.col("s").name.prefix_fields("a_")),
    ("prefix-no-rows", "no-rows", pl.col("s").name.prefix_fields("a_")),
    ("prefix-stacked", "stacked", pl.col("person").name.prefix_fields("a_")),
    ("prefix-on-flat-raises", "flat", pl.col("v").name.prefix_fields("a_")),
    ("suffix-on-flat-raises", "flat", pl.col("v").name.suffix_fields("_b")),
    ("prefix-on-list-raises", "lists", pl.col("v").name.prefix_fields("a_")),
]

TABLE = [
    *((name, lambda frame=frame, e=e: FRAMES[frame].select(e)) for name, frame, e in SELECTIONS),
    ("clash-in-select-raises", lambda: clash.select("a", s.field("a"))),
    ("unnest-clash-in-select-raises", lambda: clash.select("a", s.unnest())),
    ("clash-in-with-columns", lambda: clash.with_columns(s.field("a"))),
    ("unnest-in-with-columns", lambda: people.with_columns(p.unnest())),
    ("field-in-filter", lambda: people.filter(p.field("age") > 30)),
    ("field-in-agg", lambda: keyed.group_by("g").agg(s.field("x")).sort("g")),
    ("star-in-agg-raises", lambda: keyed.group_by("g").agg(s.unnest())),
    ("series-unnest-people", lambda: people["person"].struct.unnest()),
    ("series-unnest-zero-fields", lambda: FRAMES["zero-fields"]["s"].struct.unnest()),
    ("series-unnest-no-rows", lambda: FRAMES["no-rows"]["s"].struct.unnest()),
    ("with-fields-in-with-columns",
     lambda: points.with_columns(pt.with_fields(F("x").alias("z")))),
    ("with-fields-in-filter",
     lambda: points.filter(pt.with_fields(F("x").alias("z")).struct.field("z") > 1)),
    ("with-fields-in-agg",
     lambda: points.group_by("w").agg(pt.with_fields(F("x").alias("z"))).sort("w")),
    ("prefix-in-with-columns", lambda: points.with_columns(P.name.prefix_fields("a_"))),
    ("prefix-in-agg", lambda: points.group_by("w").agg(P.name.prefix_fields("a_")).sort("w")),
    ("field-outside-with-columns-raises", lambda: points.with_columns(F("x"))),
    ("field-outside-filter-raises", lambda: points.filter(F("x") > 1)),
    ("field-outside-agg-raises", lambda: points.group_by("w").agg(F("x"))),
]

write_frame_table("struct-namespace-expected", TABLE)
