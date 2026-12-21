"""Writes polars/scribblings/data/nested-operators-expected.rktd: the columns Python polars
gives for each case of polars/tests/generic/nested-operators-table.rkt, or the class of the
exception it raises.

Run from the repo root with Python polars 1.42.1:
    python3 -I scripts/nested-operators-expected.py
"""

import pathlib
import sys

import polars as pl

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from rktd import write_frame_table

I64 = pl.Int64
L64 = pl.List(I64)
A64 = pl.Array(I64, 2)


def series(name, values, dtype=None):
    return pl.Series(name, values, dtype=dtype)


L1 = series("l1", [[1, 2], [3], None, [None, 4]], L64)
L2 = series("l2", [[10, 20], [30], [1], [5, 6]], L64)
INTS = series("i", [10, 20, 30, 40], I64)
A1 = series("a1", [[1, 2], [3, 4], None], A64)
A2 = series("a2", [[10, 20], [30, 40], [1, 2]], A64)
PAIRS = series("l", [[1, 2], [3, 4], [5, 6]], L64)
ONE_PAIR = series("p", [[1, 2]], L64)
SHORT = series("p", [[1, 2], [3]], L64)
ARRAY = series("a", [[1, 2]], A64)
WIDE = series("w", [[1, 2, 3]], pl.Array(I64, 3))
LOL = series("n", [[[1], [2, 3]]], pl.List(L64))
U8 = series("u", [[250]], pl.List(pl.UInt8))
U8_TEN = series("v", [[10]], pl.List(pl.UInt8))
I8 = series("u", [[100]], pl.List(pl.Int8))
I8_TWO = series("v", [[2]], pl.List(pl.Int8))
BOOLS = series("b", [[True, False]], pl.List(pl.Boolean))
BOOLS_TOO = series("c", [[True, True]], pl.List(pl.Boolean))
I32 = series("j", [[1, 2]], pl.List(pl.Int32))
I64_PAIR = series("k", [[10, 20]], L64)
NULLS = series("z", [[None], [None, None]], pl.List(pl.Null))
F32 = series("f", [[1.0, 3.0]], pl.List(pl.Float32))
STRUCTS = series("s", [{"a": 1}, {"a": 2}], pl.Struct({"a": I64}))
I8_WIDE = series("u", [[100, -1]], pl.List(pl.Int8))
U8_WIDE = series("u", [[250, 1]], pl.List(pl.UInt8))
U32_WIDE = series("u", [[5]], pl.List(pl.UInt32))
ARRAY_I8_WIDE = series("a", [[100, -1]], pl.Array(pl.Int8, 2))
DIVIDENDS = series("s", [{"a": -7, "b": 1.5}, {"a": -7, "b": 1.5}])
DIVISORS = series("t", [{"a": 2, "b": 0.5}, {"a": 0, "b": 0.0}])
QUOTIENT_FRAME = pl.DataFrame([DIVIDENDS, DIVISORS])

LISTS = pl.DataFrame([L1, L2, INTS])
ARRAYS = pl.DataFrame([A1, A2])
PAIR_FRAME = pl.DataFrame([PAIRS])


def select(frame, *exprs):
    return lambda: frame.select(*exprs)


TABLE = [
    ("list-add-list", lambda: L1 + L2),
    ("array-add-array", lambda: A1 + A2),
    ("list-sub-list", lambda: L1 - L2),
    ("list-mul-list", lambda: L1 * L2),
    ("list-mod-list", lambda: L1 % L2),
    ("list-truediv-list", lambda: L1 / L2),
    ("list-eq-list", lambda: L1 == L2),
    ("list-ne-list", lambda: L1 != L2),
    ("list-add-int-series", lambda: L1 + INTS),
    ("int-series-add-list", lambda: INTS + L1),
    ("list-add-int", select(LISTS, pl.col("l1") + 2)),
    ("list-mul-int-expr", select(LISTS, pl.col("l1") * 2)),
    ("int-div-list-expr", select(LISTS, 2 / pl.col("l1"))),
    ("list-div-real", select(LISTS, pl.col("l1") / 2.5)),
    ("list-add-null", select(LISTS, pl.col("l1") + None)),
    ("list-div-zero", select(LISTS, pl.col("l1") / 0)),
    ("list-mod-zero", select(LISTS, pl.col("l1") % 0)),
    ("array-add-int", select(ARRAYS, pl.col("a1") + 1)),
    ("array-div-2", select(ARRAYS, pl.col("a1") / 2)),
    ("u8-wrap", lambda: U8 + U8_TEN),
    ("i8-mul-wrap", lambda: I8 * I8_TWO),
    ("bool-add-bool", lambda: BOOLS + BOOLS_TOO),
    ("i32-add-i64", lambda: I32 + I64_PAIR),
    ("lol-div-2", select(pl.DataFrame([LOL]), pl.col("n") / 2)),
    ("lol-add-real", lambda: LOL + 2.5),
    ("null-list-div-2", select(pl.DataFrame([NULLS]), pl.col("z") / 2)),
    ("u8-div-2", select(pl.DataFrame([U8]), pl.col("u") / 2)),
    ("u8-add-1", select(pl.DataFrame([U8]), pl.col("u") + 1)),
    ("f32-div-real", select(pl.DataFrame([F32]), pl.col("f") / 2.5)),
    ("one-row-broadcast", lambda: ONE_PAIR + PAIRS),
    ("list-eq-list-expr", select(LISTS, pl.col("l1") == pl.col("l2"))),
    ("struct-add-struct", lambda: STRUCTS + STRUCTS),
    ("struct-div-struct", lambda: DIVIDENDS / DIVISORS),
    ("struct-add-real-expr", select(QUOTIENT_FRAME, pl.col("s") + 1.5)),
    ("lit-list", select(LISTS, pl.col("i"), pl.lit([1, 2]))),
    ("lit-list-alone", select(LISTS, pl.lit([1, 2]))),
    ("lit-empty", select(LISTS, pl.col("i"), pl.lit([]))),
    ("lit-null-element", select(LISTS, pl.col("i"), pl.lit([None]))),
    ("lit-nested", select(LISTS, pl.lit([[1], [2, 3]]))),
    ("lit-dict", select(LISTS, pl.lit({"a": 1, "b": "x"}))),
    ("lit-empty-dict", select(LISTS, pl.lit({}))),
    ("col-add-list", select(PAIR_FRAME, pl.col("l") + [10, 20])),
    ("col-mul-lit-list", select(PAIR_FRAME, pl.col("l") * pl.lit([10, 20]))),
    ("list-add-array-raises", lambda: ONE_PAIR + ARRAY),
    ("array-width-raises", lambda: ARRAY + WIDE),
    ("outer-length-raises", lambda: L1 + SHORT),
    ("inner-length-raises", lambda: ONE_PAIR + series("q", [[1]], L64)),
    ("lol-add-lol-raises", lambda: LOL + LOL),
    ("list-lt-list-raises", lambda: L1 < L2),
    ("list-eq-int-raises", lambda: L1 == 2),
    ("neg-list-raises", lambda: -L1),
    ("struct-add-int-raises", lambda: STRUCTS + 1),
    ("struct-add-null-raises", lambda: STRUCTS + None),
    ("i8-mul-wide-raises", lambda: I8_WIDE * 1000),
    ("u8-sub-wide-raises", lambda: U8_WIDE - 300),
    ("u32-sub-wide-raises", lambda: U32_WIDE - 2**33),
    ("array-i8-mul-wide-raises", lambda: ARRAY_I8_WIDE * 1000),
    ("list-add-string-raises", select(LISTS, pl.col("l1") + "x")),
    ("lit-short-raises", select(PAIR_FRAME, pl.col("l") + pl.lit([10]))),
]

write_frame_table("nested-operators-expected", TABLE)
