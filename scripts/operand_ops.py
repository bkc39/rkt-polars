"""The operators and the record format of the operand audit's two oracle scripts."""

import polars as pl
from rktd import Sym, datum, outcome


def truediv(a, b):
    return a / b


def floordiv(a, b):
    return a // b


OPS = [
    ("+", lambda a, b: a + b),
    ("-", lambda a, b: a - b),
    ("*", lambda a, b: a * b),
    ("/", truediv),
    ("mod", lambda a, b: a % b),
    ("=", lambda a, b: a == b),
    ("!=", lambda a, b: a != b),
    ("<", lambda a, b: a < b),
    (">", lambda a, b: a > b),
    ("<=", lambda a, b: a <= b),
    (">=", lambda a, b: a >= b),
    ("and", lambda a, b: a & b),
    ("or", lambda a, b: a | b),
    ("xor", lambda a, b: a ^ b),
]


def row(op, label, side, operand, outcomes):
    return datum([Sym(op), Sym(label), Sym(side), operand, *outcomes])


def write_record(path, fixtures, rows):
    out = [f"((python-polars {datum(pl.__version__)})", " (series"]
    out.extend(f"  {datum([Sym(label), outcome(lambda: s)])}" for label, s in fixtures)
    out[-1] += ")"
    out.append(" (rows")
    out.extend(f"  {r}" for r in rows)
    out[-1] += "))"
    path.write_text("\n".join(out) + "\n")
