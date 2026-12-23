"""Writes polars/scribblings/data/series-receivers-expected.rktd: the series Python polars
gives for each case of polars/tests/generic/series-receivers.rkt, or the class of the
exception it raises.

Run from the repo root with Python polars 1.42.1:
    python3 -I scripts/series-receivers-expected.py
"""

import datetime as dt
import pathlib
import sys

import polars as pl

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from rktd import write_frame_table


def named(cells, dtype=None):
    return pl.Series("v", cells, dtype=dtype)


def decoded(texts, **options):
    return named(texts, pl.String).str.json_decode(**options)


lists = named([[3, 1, None, 3], [], None, [2]])
spaced = named(["a b", None])
moments = named([dt.datetime(2024, 3, 1, 12, 30), None])
arrays = named([[1, 2], None], pl.Array(pl.Int64, 2))
structs = named([{"a": 1, "b": "x", "ab": 3}, None])
wider = ['{"a":1}', '{"a":2,"b":3}']

TABLE = [
    ("list-len", lambda: lists.list.len()),
    ("list-median", lambda: lists.list.median()),
    ("list-shift", lambda: lists.list.shift()),
    ("list-agg", lambda: lists.list.agg(pl.element().sum())),
    ("list-filter", lambda: lists.list.filter(pl.element() > 1)),
    ("str-split", lambda: spaced.str.split(" ")),
    ("dt-year", lambda: moments.dt.year()),
    ("arr-sum", lambda: arrays.arr.sum()),
    ("field", lambda: structs.struct.field("a")),
    ("field-last", lambda: structs.struct[-1]),
    ("field-pattern", lambda: structs.struct.field("^a.*$")),
    ("field-star", lambda: structs.struct.field("*")),
    ("field-missing", lambda: structs.struct.field("zz")),
    ("json-struct", lambda: decoded(['{"a":1}', None, '{"a":null}'])),
    ("json-float", lambda: decoded(["1", "2.5"])),
    ("json-one-row", lambda: decoded(["1", "2.5"], infer_schema_length=1)),
    ("json-row-101", lambda: decoded(["1"] * 100 + ["2.5"]).tail(1)),
    ("json-row-100", lambda: decoded(["1"] * 99 + ["2.5"]).tail(1)),
    ("json-extra-field", lambda: decoded(wider, infer_schema_length=1)),
    ("json-every-row", lambda: decoded(wider, infer_schema_length=None)),
    ("json-lists", lambda: decoded(["[1]", "[]", "null"])),
    ("json-text", lambda: decoded(["1", '"a"'])),
    ("json-nulls", lambda: decoded([None, None])),
    ("json-no-rows", lambda: decoded([])),
    ("json-dtype", lambda: decoded(["[1]", None], dtype=pl.List(pl.Float64))),
    ("json-integers", lambda: pl.Series("v", [1]).str.json_decode()),
    ("json-malformed", lambda: decoded(["{"])),
]

write_frame_table("series-receivers-expected", TABLE)
