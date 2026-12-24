"""Writes polars/tests/generic/operand-audit-nested.rktd, the operand audit's rows with a
List, Array or Struct operand, from Python polars.

Run from the repo root with Python polars 1.42.1:
    python3 -I scripts/operand-audit-nested-expected.py
then scripts/operand-audit-deviations.rkt, as for operand-audit-expected.py.
"""

import datetime as dt
import pathlib
import sys
import warnings

import polars as pl

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from operand_ops import OPS, row, write_record
from rktd import Sym, outcome

ROOT = pathlib.Path(__file__).resolve().parent.parent
OUT = ROOT / "polars" / "tests" / "generic" / "operand-audit-nested.rktd"
warnings.simplefilter("ignore")
ROWS = 3


def hours(n):
    return dt.timedelta(hours=n)


def struct(**fields):
    return pl.Struct(fields)


LIST = [
    ("list-int64", [[-7, 2], [3], None], pl.List(pl.Int64)),
    ("list-uint8", [[0, 250], [None], [5]], pl.List(pl.UInt8)),
    ("list-float32", [[1.5, -0.0], [2.0], [2.5]], pl.List(pl.Float32)),
    ("list-boolean", [[True, False], [None], [True]], pl.List(pl.Boolean)),
    ("list-string", [["a", "4"], [None], ["c"]], pl.List(pl.String)),
    ("list-duration", [[hours(1), hours(2)], [None], [hours(3)]], pl.List(pl.Duration("us"))),
    ("list-null", [[None, None], [None], None], pl.List(pl.Null)),
    ("list-list", [[[1], [2, 3]], [[4]], None], pl.List(pl.List(pl.Int64))),
    ("list-struct", [[{"x": 1}, {"x": 2}], [{"x": 3}], None], pl.List(struct(x=pl.Int64))),
    ("list-pairs", [[1, 2], [3, 4], [5, None]], pl.List(pl.Int32)),
    ("list-row", [[10, 20]], pl.List(pl.Int64)),
]
ARRAY = [
    ("array-int64", [[-7, 2], [3, None], None], pl.Array(pl.Int64, 2)),
    ("array-uint8", [[0, 250], [5, 6], [7, 8]], pl.Array(pl.UInt8, 2)),
    ("array-wide", [[1, 2, 3], [4, 5, 6], None], pl.Array(pl.Int64, 3)),
    ("array-row", [[10, 20]], pl.Array(pl.Int64, 2)),
]
STRUCT = [
    ("struct-int64", [{"x": -7, "y": 9}, {"x": 3, "y": 0}, None],
     struct(x=pl.Int64, y=pl.Int64)),
    ("struct-uint8", [{"x": 0, "y": 250}, {"x": 5, "y": None}, {"x": 7, "y": 8}],
     struct(x=pl.UInt8, y=pl.UInt8)),
    ("struct-mixed", [{"x": 4, "y": "a"}, {"x": 0, "y": "2"}, {"x": None, "y": None}],
     struct(x=pl.Int64, y=pl.String)),
    ("struct-nested", [{"x": {"p": -7}, "y": 3}, {"x": {"p": 2}, "y": 0}, None],
     struct(x=struct(p=pl.Int64), y=pl.Int64)),
    ("struct-one", [{"x": 2}, {"x": 0}, {"x": 5}], struct(x=pl.Int64)),
    ("struct-row", [{"x": 2, "y": 4}], struct(x=pl.Int64, y=pl.Int64)),
    ("struct-one-row", [{"x": 2}], struct(x=pl.Int64)),
]
FLAT = [
    ("int64", [2, 0, 5], pl.Int64),
    ("float64", [0.5, -2.0, None], pl.Float64),
    ("boolean", [True, False, None], pl.Boolean),
    ("string", ["a", "4", None], pl.String),
    ("null", [None, None, None], pl.Null),
    ("int64-row", [2], pl.Int64),
]
FIXTURES = [(label, pl.Series("n", values, dtype=dtype))
            for label, values, dtype in LIST + ARRAY + STRUCT + FLAT]
BY_LABEL = dict(FIXTURES)


def labels(family):
    return [label for label, _, _ in family]


NESTED = labels(LIST + ARRAY + STRUCT)
NUMERIC_LISTS = ["list-int64", "list-uint8", "list-float32", "list-boolean"]
KINDS = ["list-int64", "array-int64", "struct-int64"]


def both_ways(lefts, rights):
    return [pair for a in lefts for b in rights for pair in ((a, b), (b, a))]


def product(family):
    return [(a, b) for a in family for b in family]


PAIRS = list(dict.fromkeys(
    [(label, label) for label in NESTED]
    + both_ways(["list-int64"], labels(LIST))
    + product(NUMERIC_LISTS)
    + both_ways(["list-pairs"], ["list-row"])
    + product(labels(ARRAY))
    + product(labels(STRUCT))
    + product(KINDS)
    + both_ways(NESTED, ["int64"])
    + both_ways([*KINDS, "list-string", "struct-one"], ["float64", "string", "null", "int64-row"])))
MASK_PAIRS = list(dict.fromkeys(
    product([*KINDS, "list-boolean"]) + both_ways(KINDS, ["int64", "boolean", "null"])))

PLAIN = [2, 0, -1, 300, 2**63, 2.5, "x", True, None, hours(1), [1, 2], {"x": 2, "y": 4}]
PLAIN_LABELS = ["list-int64", "list-uint8", "list-float32", "list-boolean", "list-string",
                "list-duration", "list-list", "array-uint8", "struct-int64"]
MASK_PLAIN = [2, True, None, [1, 2], {"x": 2, "y": 4}]
EXPRESSION_LABELS = ["list-uint8", "struct-int64", "struct-mixed", "struct-one"]
NESTED_PLAIN = [[1, 2], {"x": 2, "y": 4}]
SIDES = ["right", "left"]
ARITHMETIC = [op for op, _ in OPS[:5]]
PAIRED = [op for op, _ in OPS[:7]]
EXPRESSED = ["+", "-", "/", "mod", "="]


def operand(v):
    return [Sym("struct"), *([name, x] for name, x in v.items())] if isinstance(v, dict) else v


def only(frame):
    return frame.to_series(0)


def column(label, name):
    """A frame's column of a fixture, a one-row fixture repeated, and the expression reading it."""
    s = BY_LABEL[label].alias(name)
    if s.len() == ROWS:
        return s, pl.col(name)
    return pl.concat([s] * ROWS), pl.col(name).first()


def paired(f, label, other):
    a, ea = column(label, "n")
    b, eb = column(other, "m")
    return only(pl.DataFrame([a, b]).select(f(ea, eb)))


def swapped(f, side):
    return f if side == "right" else lambda a, b: f(b, a)


def leaves(g, s, v, name):
    """The operator over a List or Array's elements as a flat column, by list.eval or arr.eval."""
    column = pl.col("n")
    space = column.list if isinstance(s.dtype, pl.List) else column.arr
    return only(pl.DataFrame([s]).select(space.eval(g(pl.element(), pl.lit(v))).alias(name)))


def plain_forms(f, label, v, side):
    """The outcome of the form that side names first, then each other form that gives another."""
    s, g = BY_LABEL[label], swapped(f, side.removeprefix("column-"))
    lazy = pl.DataFrame([s]).lazy().select(g(pl.col("n"), pl.lit(v)))
    if side.startswith("column-"):
        name = "literal" if side == "column-left" else "n"
        found = [("expression", outcome(lambda: only(lazy.collect())))]
        others = []
    else:
        name = "n"
        found = [("eager", outcome(lambda: g(s, v)))]
        others = [("expression", lambda: only(lazy.collect()).alias("n"))]
    if isinstance(v, (int, float)) and label in NUMERIC_LISTS + ["array-uint8"]:
        others.append(("leaves", lambda: leaves(g, s, v, name)))
    for form, thunk in others:
        got = outcome(thunk)
        if all(got != seen for _, seen in found):
            found.append((form, got))
    return [[Sym(form), got] for form, got in found]


rows = []
for op, f in OPS:
    for label, other in PAIRS if op in PAIRED else MASK_PAIRS:
        rows.append(row(op, label, "series", Sym(other),
                        [[Sym("eager"),
                          outcome(lambda: f(BY_LABEL[label], BY_LABEL[other]))]]))
        if op in EXPRESSED or op not in PAIRED:
            rows.append(row(op, label, "columns", Sym(other),
                            [[Sym("expression"), outcome(lambda: paired(f, label, other))]]))
    for side in SIDES:
        for label in PLAIN_LABELS if op in ARITHMETIC else KINDS:
            for v in PLAIN if op in ARITHMETIC else MASK_PLAIN:
                rows.append(row(op, label, side, operand(v), plain_forms(f, label, v, side)))
        for label in ["int64", "string"] if op in PAIRED else []:
            for v in NESTED_PLAIN:
                rows.append(row(op, label, side, operand(v), plain_forms(f, label, v, side)))
        for label in EXPRESSION_LABELS if op in EXPRESSED else []:
            for v in PLAIN:
                rows.append(row(op, label, f"column-{side}", operand(v),
                                plain_forms(f, label, v, f"column-{side}")))
for label in NESTED:
    rows.append(row("not", label, "unary", Sym("_"),
                    [[Sym("eager"), outcome(lambda: ~BY_LABEL[label])]]))

write_record(OUT, FIXTURES, rows)
