"""Writes polars/scribblings/data/str-nested-expected.rktd: the columns Python polars gives
for each case of polars/tests/generic/str-nested-table.rkt, or the class of the exception
it raises.

Run from the repo root with Python polars 1.42.1:
    python3 -I scripts/str-nested-expected.py
"""

import pathlib
import sys

import polars as pl

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from rktd import write_frame_table

I64 = pl.Int64


def frame(name, values, dtype=None):
    return pl.DataFrame({name: pl.Series(name, values, dtype=dtype)})


def texts(*values):
    return frame("j", list(values), pl.String)


FRAMES = {
    "words": frame("s", ["a b c", "", None, "abc", "a  b", " a ", "é ü"]),
    "seps": pl.DataFrame({"s": ["a,b", "a;b", "a b", None, "ab"],
                          "by": [",", ";", None, ",", ""]}),
    "multi": frame("s", ["a--b---c", "a,b,", "a\x00b"]),
    "no-words": frame("s", [], pl.String),
    "null-words": frame("s", [None, None], pl.String),
    "nums": frame("s", [1], I64),
    "cat-words": frame("s", ["a b"], pl.Categorical),
    "keyed": pl.DataFrame({"g": [1, 1, 2], "s": ["a b", "c", "d e"]}),
    "sliced": frame("s", ["x y", "a b", "c"]).slice(1, 2),
    "objs": texts('{"a":1,"b":true}', None, '{"a":2,"b":false}'),
    "scalars": texts("1", "2", "null", None),
    "mixed": texts("1", "2.5"),
    "quoted": texts('"x"', "1", "true"),
    "arrays": texts("[1,2]", "[]", "null", None),
    "deep": texts('{"a":[{"x":1}]}', '{"a":null}'),
    "extra": texts('{"a":1,"z":3}'),
    "missing": texts('{"b":1}'),
    "reordered": texts('{"b":1,"a":2}'),
    "repeated": texts('{"a":1,"a":2}'),
    "spaced": texts('  {"a" : 1}  ', '{"a":\n2}'),
    "empties": texts("{}", '{"a":1}'),
    "dates": texts('"2024-01-02"'),
    "stamps": texts('"2024-01-02T03:04:05"'),
    "times": texts('"01:02:03"'),
    "decimals": texts("1.25"),
    "labels": texts('"a"', '"b"'),
    "labelled": texts('{"a":"x"}'),
    "big": texts("300", "-1", "18446744073709551615"),
    "nul-json": texts('"a\\u0000b"'),
    "bad": texts('{"a":'),
    "prose": texts("not json"),
    "pair": texts("1 2"),
    "quoted-number": texts('"12"'),
    "object": texts('{"a":1}'),
    "null-then-one": texts("null", "1"),
    "json-ints": frame("j", [1], I64),
    "no-json": frame("j", [], pl.String),
    "json-keyed": pl.DataFrame({"g": [1, 1, 2], "j": ["1", "2", "3"]}),
    "json-sliced": texts("1", "2", "3").slice(1, 2),
    "blank": texts(""),
    "comma-row": texts("1,2", "3"),
    "torn": texts('"a', 'b"'),
    "nul-number": texts("1\x002", "3"),
    "nul-bool": texts("true\x00false", "true"),
    "nul-list": texts("[1\x002,3]"),
    "zulu-stamps": texts('"2024-01-02T03:04:05Z"'),
    "durations": texts("1000", "-5"),
    "sizes": texts("[1,2]", None, "null", "[3,null]"),
    "short": texts("[1,2]", "[1]"),
    "long": texts("[1,2]", "[1,2,3]"),
    "balanced": texts("[1]", "[1,2,3]"),
    "widthless": texts("[]", None),
    "one": texts("1"),
    "grids": texts("[[1,2],[3,4]]", None, "[null,[5,6]]"),
    "grid-lists": texts("[[1,2],[3,4]]", "[]", None, "[null]"),
    "ragged": texts("[[1,2],[3]]", "[null,[]]", None),
    "sized": texts('{"a":[1,2],"b":1}', None, '{"a":null}', '{"b":2}'),
    "all-null": texts(None, None),
    "halves": texts("1.255", "1.245", "1.235", "-1.255"),
    "number-forms": texts("1", "-2", "1e2", "1.5e-1", None, "null"),
    "quoted-decimals": texts('"1.25"', '"1.255"'),
    "wide-integers": texts("9007199254740993", str(2**63), str(2**64)),
    "word": texts('"x"'),
    "truth": texts("true"),
    "five-digits": texts("12345"),
    "price-pair": texts("[1.25,2]"),
    "wide-floats": texts("1234.5", "12345.0"),
}
FRAMES["stacked"] = pl.concat([frame("s", ["a b"]), frame("s", ["c", None])], rechunk=False)
FRAMES["json-stacked"] = pl.concat([texts("1"), texts("2", None)], rechunk=False)

S = pl.col("s").str
J = pl.col("j").str
BY = pl.col("by")
A = pl.Struct({"a": I64})
AB = pl.Struct({"a": I64, "b": I64})
PAIR = pl.Array(I64, 2)
MONEY = pl.Decimal(10, 2)


def via_lists(lists, arrays):
    return J.json_decode(lists).cast(arrays)


LISTS = pl.List(pl.List(I64))

SELECTIONS = [
    ("split-space", "words", S.split(" ")),
    ("split-empty-sep", "words", S.split("")),
    ("split-not-found", "words", S.split("x")),
    ("split-inclusive", "words", S.split(" ", inclusive=True)),
    ("split-inclusive-empty-sep", "words", S.split("", inclusive=True)),
    ("split-null-sep", "words", S.split(pl.lit(None, pl.String))),
    ("split-regex", "words", S.split(r"\s+", literal=False)),
    ("split-regex-empty", "words", S.split("", literal=False)),
    ("split-regex-inclusive", "words", S.split(r"\s+", literal=False, inclusive=True)),
    ("split-regex-invalid-raises", "words", S.split("(", literal=False)),
    ("split-regex-invalid-lenient", "words", S.split("(", literal=False, strict=False)),
    ("split-literal-metachar", "multi", S.split("-+")),
    ("split-by-column", "seps", S.split(BY)),
    ("split-by-column-inclusive", "seps", S.split(BY, inclusive=True)),
    ("split-by-column-regex", "seps", S.split(BY, literal=False)),
    ("split-multi-char", "multi", S.split("--")),
    ("split-multi-char-inclusive", "multi", S.split("--", inclusive=True)),
    ("split-comma", "multi", S.split(",")),
    ("split-nul", "multi", S.split("\x00")),
    ("split-empty-frame", "no-words", S.split(" ")),
    ("split-all-null", "null-words", S.split(" ")),
    ("split-stacked", "stacked", S.split(" ")),
    ("split-sliced", "sliced", S.split(" ")),
    ("split-literal-receiver", "nums", pl.lit("a b").str.split(" ")),
    ("split-on-int-raises", "nums", S.split(" ")),
    ("split-on-categorical-raises", "cat-words", S.split(" ")),
    ("exact-0", "words", S.split_exact(" ", 0)),
    ("exact-1", "words", S.split_exact(" ", 1)),
    ("exact-2", "words", S.split_exact(" ", 2)),
    ("exact-empty-sep", "words", S.split_exact("", 1)),
    ("exact-inclusive", "words", S.split_exact(" ", 1, inclusive=True)),
    ("exact-by-column", "seps", S.split_exact(BY, 1)),
    ("exact-never-null", "words", S.split_exact(" ", 1).is_null()),
    ("exact-empty-frame", "no-words", S.split_exact(" ", 1)),
    ("exact-on-int-raises", "nums", S.split_exact(" ", 1)),
    ("splitn-0", "words", S.splitn(" ", 0)),
    ("splitn-1", "words", S.splitn(" ", 1)),
    ("splitn-2", "words", S.splitn(" ", 2)),
    ("splitn-empty-sep", "words", S.splitn("", 2)),
    ("splitn-by-column", "seps", S.splitn(BY, 2)),
    ("splitn-never-null", "words", S.splitn(" ", 2).is_null()),
    ("jd-struct", "objs", J.json_decode(pl.Struct({"a": I64, "b": pl.Boolean}))),
    ("jd-struct-null-row", "objs",
     J.json_decode(pl.Struct({"a": I64, "b": pl.Boolean})).is_null()),
    ("jd-int", "scalars", J.json_decode(I64)),
    ("jd-float", "mixed", J.json_decode(pl.Float64)),
    ("jd-int-truncates", "mixed", J.json_decode(I64)),
    ("jd-string-of-scalars", "quoted", J.json_decode(pl.String)),
    ("jd-list", "arrays", J.json_decode(pl.List(I64))),
    ("jd-nested", "deep", J.json_decode(pl.Struct({"a": pl.List(pl.Struct({"x": I64}))}))),
    ("jd-extra-field", "extra", J.json_decode(A)),
    ("jd-missing-field", "missing", J.json_decode(AB)),
    ("jd-field-order", "reordered", J.json_decode(AB)),
    ("jd-duplicate-key", "repeated", J.json_decode(A)),
    ("jd-whitespace", "spaced", J.json_decode(A)),
    ("jd-zero-fields", "empties", J.json_decode(pl.Struct({}))),
    ("jd-date", "dates", J.json_decode(pl.Date)),
    ("jd-datetime", "stamps", J.json_decode(pl.Datetime("us"))),
    ("jd-time", "times", J.json_decode(pl.Time)),
    ("jd-decimal", "decimals", J.json_decode(MONEY)),
    ("jd-categorical", "labels", J.json_decode(pl.Categorical)),
    ("jd-categorical-field", "labelled", J.json_decode(pl.Struct({"a": pl.Categorical}))),
    ("jd-enum-miss-raises", "labels", J.json_decode(pl.Enum(["a"]))),
    ("jd-i8-overflow", "big", J.json_decode(pl.Int8)),
    ("jd-u64", "big", J.json_decode(pl.UInt64)),
    ("jd-nul", "nul-json", J.json_decode(pl.String)),
    ("jd-invalid-raises", "bad", J.json_decode(A)),
    ("jd-not-json-raises", "prose", J.json_decode(I64)),
    ("jd-two-values-raises", "pair", J.json_decode(I64)),
    ("jd-quoted-number-raises", "quoted-number", J.json_decode(I64)),
    ("jd-object-as-string-raises", "object", J.json_decode(pl.String)),
    ("jd-null-dtype-raises", "null-then-one", J.json_decode(pl.Null)),
    ("jd-on-int-raises", "json-ints", J.json_decode(I64)),
    ("jd-literal", "nums", pl.lit('{"a":1}').str.json_decode(A)),
    ("jd-sliced", "json-sliced", J.json_decode(I64)),
    ("jd-stacked", "json-stacked", J.json_decode(I64)),
    ("jd-empty-frame", "no-json", J.json_decode(A)),
    ("jd-named-zone-raises", "no-json", J.json_decode(pl.Datetime("us", "Europe/London"))),
    ("jd-nested-named-zone-raises", "no-json",
     J.json_decode(pl.List(pl.Datetime("ms", "Etc/UTC")))),
    ("jd-utc-zone", "zulu-stamps", J.json_decode(pl.Datetime("us", "UTC"))),
    ("jd-utc-lowercase", "zulu-stamps", J.json_decode(pl.Datetime("ms", "utc"))),
    ("jd-utc-offset", "zulu-stamps", J.json_decode(pl.Datetime("ns", "+00:00"))),
    ("jd-utc-bare-offset", "zulu-stamps", J.json_decode(pl.Datetime("ms", "00:00"))),
    ("jd-duration", "durations", J.json_decode(pl.Duration)),
    ("jd-list-of-duration", "durations", J.json_decode(pl.List(pl.Duration))),
    ("jd-blank-row", "blank", J.json_decode(I64)),
    ("jd-comma-row", "comma-row", J.json_decode(I64)),
    ("jd-torn-rows", "torn", J.json_decode(pl.String)),
    ("jd-nul-in-number-raises", "nul-number", J.json_decode(I64)),
    ("jd-nul-in-bool-raises", "nul-bool", J.json_decode(pl.Boolean)),
    ("jd-nul-in-list-raises", "nul-list", J.json_decode(pl.List(I64))),
    ("jd-array", "sizes", via_lists(pl.List(I64), PAIR)),
    ("jd-array-short-raises", "short", via_lists(pl.List(I64), PAIR)),
    ("jd-array-long-raises", "long", via_lists(pl.List(I64), PAIR)),
    ("jd-array-balanced-raises", "balanced", via_lists(pl.List(I64), PAIR)),
    ("jd-array-width-0", "widthless", via_lists(pl.List(I64), pl.Array(I64, 0))),
    ("jd-array-scalar", "one", via_lists(pl.List(I64), pl.Array(I64, 1))),
    ("jd-array-of-array", "grids", via_lists(LISTS, pl.Array(PAIR, 2))),
    ("jd-list-of-array", "grid-lists", via_lists(LISTS, pl.List(PAIR))),
    ("jd-array-of-list", "ragged", via_lists(LISTS, pl.Array(pl.List(I64), 2))),
    ("jd-struct-of-array", "sized",
     via_lists(pl.Struct({"a": pl.List(I64), "b": I64}), pl.Struct({"a": PAIR, "b": I64}))),
    ("jd-array-no-rows", "no-json", via_lists(pl.List(I64), PAIR)),
    ("jd-array-all-null", "all-null", via_lists(pl.List(I64), PAIR)),
    ("jd-decimal-rounds", "halves", J.json_decode(MONEY)),
    ("jd-decimal-forms", "number-forms", J.json_decode(MONEY)),
    ("jd-decimal-text", "quoted-decimals", J.json_decode(MONEY)),
    ("jd-decimal-integers", "wide-integers", J.json_decode(pl.Decimal(38, 0))),
    ("jd-decimal-word-raises", "word", J.json_decode(MONEY)),
    ("jd-decimal-bool-raises", "truth", J.json_decode(MONEY)),
    ("jd-decimal-overflow-raises", "five-digits", J.json_decode(pl.Decimal(5, 2))),
    ("jd-array-of-decimal", "price-pair", via_lists(pl.List(MONEY), pl.Array(MONEY, 2))),
    ("jd-decimal-float-overflow", "wide-floats", J.json_decode(pl.Decimal(5, 2))),
]


def selection(frame_name, e):
    return lambda: FRAMES[frame_name].select(e)


TABLE = [
    *((name, selection(frame_name, e)) for name, frame_name, e in SELECTIONS),
    ("split-in-agg", lambda: FRAMES["keyed"].group_by("g").agg(S.split(" ")).sort("g")),
    ("exact-unnest", lambda: FRAMES["words"].select(S.split_exact(" ", 1)).unnest("s")),
    ("jd-in-agg",
     lambda: FRAMES["json-keyed"].group_by("g").agg(J.json_decode(I64)).sort("g")),
]

write_frame_table("str-nested-expected", TABLE)
