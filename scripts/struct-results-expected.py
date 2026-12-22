"""Writes polars/scribblings/data/struct-results-expected.rktd: the columns Python polars
gives for each case of polars/tests/generic/struct-results-table.rkt, or the class of the
exception it raises.

Run from the repo root with Python polars 1.42.1:
    python3 -I scripts/struct-results-expected.py
"""

import pathlib
import sys

import polars as pl

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from rktd import write_frame_table

I64 = pl.Int64
NAN = float("nan")
URLS = ["http://vote.com/ballon_dor?candidate=messi&ref=python",
        "http://vote.com/ballon_dor?candidate=weghorst&ref=polars",
        "http://vote.com/ballon_dor?error=404&ref=rust", None]


def frame(name, values, dtype=None):
    return pl.DataFrame({name: pl.Series(name, values, dtype=dtype)})


FRAMES = {
    "colors": frame("color", ["red", "blue", "red", "green", "blue", "blue"]),
    "ints": frame("x", [1, 1, 2, 1, None, 1, 3, 3], I64),
    "lead-nulls": frame("x", [None, None, 1, None], I64),
    "nulls": frame("x", [None, None], I64),
    "nothing": frame("x", [], I64),
    "letters": frame("x", ["a", "a", "b"]),
    "floats": frame("x", [NAN, NAN, 0.0, -0.0]),
    "neg-zero": frame("x", [-0.0, 0.0]),
    "bools": frame("x", [True, False, True]),
    "cats": frame("x", ["a", "b", "a"], pl.Categorical),
    "enums": frame("x", ["a", "b", "a"], pl.Enum(["b", "a", "z"])),
    "lists": frame("x", [[1, 2], [1, 2], [1, 2], [], [], None], pl.List(I64)),
    "structs": frame("x", [{"a": 1}, {"a": 1}, {"a": 1}, {"a": None}, {"a": None}, None],
                     pl.Struct({"a": I64})),
    "arrays": frame("x", [[1, 2], [1, 2], None], pl.Array(I64, 2)),
    "zero-fields": frame("x", [{}, None, {}], pl.Struct({})),
    "keyed": pl.DataFrame({"g": [1, 1, 1, 2], "x": [1, 1, 2, 3]}),
    "groups": pl.DataFrame({"g": [1, 2, 1, 2], "x": [5, 5, 5, 6]}),
    "count-named": frame("count", [1, 1, 2], I64),
    "value-named": frame("value", [1, 1, 2], I64),
    "sliced": frame("x", [1, 1, 2, 2, 2], I64).slice(1, 3),
    "votes": frame("url", URLS),
    "words": frame("s", ["ab", "a", "", None]),
    "pairs": frame("s", ["a1 b2", "x", None]),
    "nul-words": frame("s", ["a\x00b"]),
    "unicode-words": frame("s", ["é1"]),
    "upper-words": frame("s", ["AB"]),
    "no-words": frame("s", [], pl.String),
    "null-words": frame("s", [None, None], pl.String),
    "nums": frame("s", [1], I64),
    "cat-words": frame("s", ["a1"], pl.Categorical),
    "keyed-words": pl.DataFrame({"g": [1, 1, 2], "s": ["a1", "b2", None]}),
    "ns": frame("n", [[0, 1], [0, 1, 2], [5], None, []], pl.List(I64)),
    "nested-ns": frame("n", [[[1], [2]], [[3]]], pl.List(pl.List(I64))),
    "struct-ns": frame("n", [[{"x": 1}], None], pl.List(pl.Struct({"x": I64}))),
    "gappy-ns": frame("n", [[None, 1], [None]], pl.List(I64)),
    "no-ns": frame("n", [], pl.List(I64)),
    "null-ns": frame("n", [None, None], pl.List(I64)),
    "cat-ns": frame("n", [["a", "b"]], pl.List(pl.Categorical)),
    "null-dtype-ns": frame("n", [[None], [None, None]], pl.List(pl.Null)),
    "array-ns": frame("n", [[[1, 2]], None], pl.List(pl.Array(I64, 2))),
    "keyed-ns": pl.DataFrame({"g": [1, 1], "n": [[1], [2, 3]]}),
    "sliced-ns": frame("n", [[9, 9, 9], [1, 2], [3]], pl.List(I64)).slice(1, 2),
    "fixed": frame("n", [[1, 2]], pl.Array(I64, 2)),
}
FRAMES["stacked"] = pl.concat([frame("x", [1, 1], I64), frame("x", [1, 2], I64)], rechunk=False)
FRAMES["stacked-words"] = pl.concat([frame("s", ["a1"]), frame("s", ["b2", None])], rechunk=False)
FRAMES["stacked-ns"] = pl.concat([frame("n", [[1, 2]], pl.List(I64)),
                                  frame("n", [[3], None], pl.List(I64))], rechunk=False)

X = pl.col("x")
C = pl.col("color")
S = pl.col("s").str
U = pl.col("url").str
L = pl.col("n").list


def vc(e, **kw):
    return e.value_counts(**kw)


SELECTIONS = [
    ("vc-sorted", "colors", vc(C, sort=True)),
    ("vc-normalize", "colors", vc(C, sort=True, normalize=True)),
    ("vc-name", "colors", vc(C, sort=True, name="n")),
    ("vc-name-empty", "colors", vc(C, sort=True, name="")),
    ("vc-normalize-name", "colors", vc(C, sort=True, normalize=True, name="share")),
    ("vc-parallel", "colors", vc(C, sort=True, parallel=True)),
    ("vc-all-null", "nulls", vc(X)),
    ("vc-empty", "nothing", vc(X)),
    ("vc-empty-normalize", "nothing", vc(X, normalize=True)),
    ("vc-neg-zero", "neg-zero", vc(X)),
    ("vc-bools", "bools", vc(X, sort=True)),
    ("vc-categorical", "cats", vc(X, sort=True)),
    ("vc-enum", "enums", vc(X, sort=True)),
    ("vc-lists", "lists", vc(X, sort=True)),
    ("vc-structs", "structs", vc(X, sort=True)),
    ("vc-arrays", "arrays", vc(X, sort=True)),
    ("vc-zero-fields", "zero-fields", vc(X, sort=True)),
    ("vc-stacked", "stacked", vc(X, sort=True)),
    ("vc-expression", "colors", vc(C.str.to_uppercase(), sort=True)),
    ("vc-alias-before", "colors", vc(C.alias("c"), sort=True)),
    ("vc-alias-after", "colors", vc(C, sort=True).alias("v")),
    ("vc-literal", "colors", vc(pl.lit(1))),
    ("vc-name-clash-raises", "colors", vc(C, name="color")),
    ("vc-count-column-raises", "count-named", vc(pl.col("count"))),
    ("vc-over-raises", "groups", vc(X).over("g")),
    ("rle-ints", "ints", X.rle()),
    ("rle-lead-nulls", "lead-nulls", X.rle()),
    ("rle-all-null", "nulls", X.rle()),
    ("rle-empty", "nothing", X.rle()),
    ("rle-strings", "letters", X.rle()),
    ("rle-floats", "floats", X.rle()),
    ("rle-neg-zero", "neg-zero", X.rle()),
    ("rle-categorical", "cats", X.rle()),
    ("rle-lists", "lists", X.rle()),
    ("rle-structs", "structs", X.rle()),
    ("rle-arrays", "arrays", X.rle()),
    ("rle-zero-fields", "zero-fields", X.rle()),
    ("rle-stacked", "stacked", X.rle()),
    ("rle-sliced", "sliced", X.rle()),
    ("rle-literal", "colors", pl.lit(5).rle()),
    ("rle-column-named-value", "value-named", pl.col("value").rle()),
    ("rle-over-raises", "groups", X.rle().over("g")),
    ("rle-id-ints", "ints", X.rle_id()),
    ("rle-id-lead-nulls", "lead-nulls", X.rle_id()),
    ("rle-id-empty", "nothing", X.rle_id()),
    ("rle-id-floats", "floats", X.rle_id()),
    ("rle-id-lists", "lists", X.rle_id()),
    ("rle-id-structs", "structs", X.rle_id()),
    ("rle-id-zero-fields", "zero-fields", X.rle_id()),
    ("rle-id-stacked", "stacked", X.rle_id()),
    ("rle-id-over", "groups", X.rle_id().over("g")),
    ("eg-named", "votes", U.extract_groups(r"candidate=(?<candidate>\w+)&ref=(?<ref>\w+)")),
    ("eg-unnamed", "votes", U.extract_groups(r"candidate=(\w+)&ref=(\w+)")),
    ("eg-mixed", "votes", U.extract_groups(r"candidate=(\w+)&ref=(?<ref>\w+)")),
    ("eg-p-named", "votes", U.extract_groups(r"candidate=(?P<c>\w+)")),
    ("eg-no-groups", "votes", U.extract_groups(r"candidate=\w+")),
    ("eg-non-capturing", "votes", U.extract_groups(r"(?:candidate)=(\w+)")),
    ("eg-optional-group", "words", S.extract_groups(r"(a)(b)?")),
    ("eg-empty-match", "words", S.extract_groups(r"(x*)")),
    ("eg-first-match-only", "pairs", S.extract_groups(r"(\w)(\d)")),
    ("eg-empty-frame", "no-words", S.extract_groups(r"(?<a>\d)(\w)")),
    ("eg-all-null", "null-words", S.extract_groups(r"(\d)")),
    ("eg-unicode-name", "unicode-words", S.extract_groups(r"(?<é>\w)(\d)")),
    ("eg-case-insensitive", "upper-words", S.extract_groups(r"(?i)(a)(b)")),
    ("eg-nul-pattern", "nul-words", S.extract_groups("(a\x00b)")),
    ("eg-stacked", "stacked-words", S.extract_groups(r"(\w)(\d)")),
    ("eg-literal", "nums", pl.lit("x1").str.extract_groups(r"(\d)")),
    ("eg-unnest", "votes", U.extract_groups(r"ref=(?<ref>\w+)").struct.unnest()),
    ("eg-invalid-raises", "votes", None),
    ("eg-duplicate-name-raises", "votes", None),
    ("eg-lookahead-raises", "votes", None),
    ("eg-too-big-raises", "votes", None),
    ("eg-on-int-raises", "nums", S.extract_groups(r"(\d)")),
    ("eg-on-categorical-raises", "cat-words", S.extract_groups(r"(\d)")),
    ("ls-fields", "ns", L.to_struct(fields=["a", "b"])),
    ("ls-fields-three", "ns", L.to_struct(fields=["a", "b", "c"])),
    ("ls-fields-one", "ns", L.to_struct(fields=["a"])),
    ("ls-fields-none", "ns", L.to_struct(fields=[])),
    ("ls-fields-empty-name", "ns", L.to_struct(fields=[""])),
    ("ls-upper-bound", "ns", L.to_struct(upper_bound=3)),
    ("ls-upper-bound-zero", "ns", L.to_struct(upper_bound=0)),
    ("ls-procedure", "ns", L.to_struct(fields=lambda i: f"n{i}", upper_bound=2)),
    ("ls-nested-inner", "nested-ns", L.to_struct(fields=["a", "b"])),
    ("ls-struct-inner", "struct-ns", L.to_struct(fields=["a"])),
    ("ls-null-elements", "gappy-ns", L.to_struct(fields=["a", "b"])),
    ("ls-empty-frame", "no-ns", L.to_struct(fields=["a"])),
    ("ls-all-null-rows", "null-ns", L.to_struct(fields=["a"])),
    ("ls-categorical-inner", "cat-ns", L.to_struct(fields=["a", "b"])),
    ("ls-null-dtype-inner", "null-dtype-ns", L.to_struct(fields=["a", "b"])),
    ("ls-array-inner", "array-ns", L.to_struct(fields=["a", "b"])),
    ("ls-stacked", "stacked-ns", L.to_struct(fields=["a", "b"])),
    ("ls-sliced", "sliced-ns", L.to_struct(fields=["a", "b"])),
    ("ls-unnest", "ns", L.to_struct(fields=["a", "b"]).struct.unnest()),
    ("ls-procedure-duplicate-raises", "ns", L.to_struct(fields=lambda i: "x", upper_bound=2)),
    ("ls-on-flat-raises", "ints", pl.col("x").list.to_struct(fields=["a"])),
    ("ls-on-array-raises", "fixed", L.to_struct(fields=["a", "b"])),
]

INVALID = {
    "eg-invalid-raises": "(",
    "eg-duplicate-name-raises": r"(?<a>\w)(?<a>\w)",
    "eg-lookahead-raises": r"(?=a)(\w)",
    "eg-too-big-raises": r"(a{100000}){100000}",
}


def selection(name, frame_name, e):
    if e is None:
        return lambda: FRAMES[frame_name].select(U.extract_groups(INVALID[name]))
    return lambda: FRAMES[frame_name].select(e)


def sorted_counts(frame_name, column):
    return lambda: (FRAMES[frame_name].select(vc(pl.col(column))).unnest(column)
                    .sort(column))


colors, ints, keyed = FRAMES["colors"], FRAMES["ints"], FRAMES["keyed"]

TABLE = [
    *((name, selection(name, frame_name, e)) for name, frame_name, e in SELECTIONS),
    ("vc-unsorted", sorted_counts("colors", "color")),
    ("vc-nulls", sorted_counts("ints", "x")),
    ("vc-floats", sorted_counts("floats", "x")),
    ("vc-in-agg", lambda: keyed.group_by("g").agg(vc(X, sort=True)).sort("g")),
    ("vc-in-agg-normalize",
     lambda: keyed.group_by("g").agg(vc(X, sort=True, normalize=True)).sort("g")),
    ("vc-with-columns-raises", lambda: colors.with_columns(vc(C))),
    ("vc-series", lambda: colors["color"].value_counts(sort=True)),
    ("vc-series-name", lambda: colors["color"].value_counts(sort=True, name="n")),
    ("vc-series-normalize", lambda: colors["color"].value_counts(sort=True, normalize=True)),
    ("vc-series-unnamed", lambda: pl.Series([1, 1, 2]).value_counts(sort=True)),
    ("vc-series-pattern-name", lambda: pl.Series("^a.*$", [1, 1, 2]).value_counts(sort=True)),
    ("vc-series-empty", lambda: FRAMES["nothing"]["x"].value_counts()),
    ("vc-series-name-clash-raises", lambda: colors["color"].value_counts(name="color")),
    ("rle-unnest", lambda: ints.select(X.rle()).unnest("x")),
    ("rle-in-agg", lambda: keyed.group_by("g").agg(X.rle()).sort("g")),
    ("rle-with-columns-raises", lambda: ints.with_columns(X.rle())),
    ("rle-series", lambda: ints["x"].rle()),
    ("rle-series-unnamed", lambda: pl.Series([1, 1, 2]).rle()),
    ("rle-id-with-columns", lambda: ints.with_columns(X.rle_id().alias("run"))),
    ("rle-id-in-agg", lambda: keyed.group_by("g").agg(X.rle_id()).sort("g")),
    ("rle-id-series", lambda: ints["x"].rle_id()),
    ("eg-in-agg", lambda: FRAMES["keyed-words"].group_by("g").agg(
        S.extract_groups(r"(\w)(\d)")).sort("g")),
    ("eg-with-columns",
     lambda: FRAMES["stacked-words"].with_columns(S.extract_groups(r"(\w)(\d)").alias("t"))),
    ("ls-in-agg", lambda: FRAMES["keyed-ns"].group_by("g").agg(L.to_struct(fields=["a", "b"]))),
    ("ls-with-columns",
     lambda: FRAMES["ns"].with_columns(L.to_struct(fields=["a", "b"]).alias("t"))),
]

write_frame_table("struct-results-expected", TABLE)
