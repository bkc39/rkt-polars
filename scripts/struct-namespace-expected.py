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
}
FRAMES["stacked"] = pl.concat([FRAMES["people"], FRAMES["people"]], rechunk=False)
people, clash, keyed, wide = FRAMES["people"], FRAMES["clash"], FRAMES["keyed"], FRAMES["wide"]

p = pl.col("person").struct
s = pl.col("s").struct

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
    ("json-array-after-null", "array-after-null", s.json_encode()),
    ("json-binary-panics", "binary", s.json_encode()),
    ("star-field-named-star-panics", "star", s.field("*")),
    ("unnest-field-named-star-panics", "star", s.unnest()),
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
]

write_frame_table("struct-namespace-expected", TABLE)
