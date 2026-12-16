"""Writes polars/scribblings/data/nested-values.parquet and nested-values-expected.rktd
from Python polars.

Run from the repo root with Python polars 1.42.1:
    python3 -I scripts/nested-values-expected.py
"""

import datetime as dt
import decimal
import pathlib
import random
import sys

import polars as pl

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from rktd import datum, dtype_datum

ROOT = pathlib.Path(__file__).resolve().parent.parent
DATA = ROOT / "polars" / "scribblings" / "data"

LEAVES = [
    pl.Int8, pl.Int64, pl.UInt32, pl.Float64, pl.Boolean, pl.String, pl.Date, pl.Time,
    pl.Datetime("ms"), pl.Datetime("us"), pl.Datetime("ns"), pl.Duration("us"),
    pl.Decimal(10, 2), pl.Null,
]
FIELD_NAMES = ["a", "b", "first name", "λ", ""]
STRINGS = ["", "a", "λ", 'q"uote', "a\nb"]
EPOCH = dt.datetime(1970, 1, 1)
COLUMNS = 60
ROWS = 8

rng = random.Random(409)


def tree(depth, root=False):
    if depth == 0 or (not root and rng.random() < 0.4):
        return rng.choice(LEAVES)
    kind = rng.randrange(3)
    if kind == 0:
        return pl.List(tree(depth - 1))
    if kind == 1:
        return pl.Array(tree(depth - 1), rng.randrange(4))
    names = rng.sample(FIELD_NAMES, rng.randint(1, 3))
    return pl.Struct({name: tree(depth - 1) for name in names})


def leaf(d):
    if d == pl.Int8:
        return rng.randint(-128, 127)
    if d == pl.Int64:
        return rng.randint(-2**62, 2**62)
    if d == pl.UInt32:
        return rng.randint(0, 2**32 - 1)
    if d == pl.Float64:
        return rng.randint(-40, 40) / 4
    if d == pl.Boolean:
        return rng.random() < 0.5
    if d == pl.String:
        return rng.choice(STRINGS)
    if d == pl.Date:
        return dt.date(1970, 1, 1) + dt.timedelta(days=rng.randint(-20000, 30000))
    if d == pl.Time:
        return (EPOCH + dt.timedelta(microseconds=rng.randrange(86400 * 10**6))).time()
    if isinstance(d, pl.Datetime):
        step = 1000 if d.time_unit == "ms" else 1
        return EPOCH + dt.timedelta(microseconds=step * rng.randint(-2**40, 2**40))
    if isinstance(d, pl.Duration):
        return dt.timedelta(microseconds=rng.randint(-10**12, 10**12))
    if isinstance(d, pl.Decimal):
        return decimal.Decimal(rng.randint(-10**8, 10**8)).scaleb(-2)
    return None


def value(d):
    if rng.random() < 0.2:
        return None
    if isinstance(d, pl.List):
        return [value(d.inner) for _ in range(rng.randrange(5))]
    if isinstance(d, pl.Array):
        return [value(d.inner) for _ in range(d.size)]
    if isinstance(d, pl.Struct):
        return {f.name: value(f.dtype) for f in d.fields}
    return leaf(d)


def generated():
    columns = []
    for i in range(COLUMNS):
        d = tree(3, root=True)
        columns.append(pl.Series(f"c{i:02d}", [value(d) for _ in range(ROWS)], dtype=d))
    return pl.DataFrame(columns)


AGG = [
    ("boolean", None, [True, None, False]),
    ("string", None, ['q"uote', "a\nb", None]),
    ("float64", None, [float("nan"), 1e20, None]),
    ("date", pl.Date, [19724, None, 0]),
    ("zoned", pl.Datetime("us", "Europe/London"), [1704164400000000, 1719889200000000, None]),
    ("duration", pl.Duration("us"), [90000005, None, 0]),
    ("categorical", pl.Categorical, ["b", None, "a"]),
    ("binary", pl.Binary, ["ab\x00", None, "x"]),
]


def grouped(frame):
    return frame.group_by("g").agg(pl.col("v")).sort("g")


def agg_frames():
    frames = {
        "long": grouped(pl.DataFrame({"g": [1] * 12, "v": list(range(12))})),
        "rows": grouped(pl.DataFrame({"g": list(range(12)), "v": list(range(12))})),
    }
    for name, target, values in AGG:
        v = pl.Series("v", values)
        frames[name] = grouped(pl.DataFrame({"g": [1, 1, 2], "v": v if target is None
                                             else v.cast(target)}))
    return frames


def holds_binary(d):
    if isinstance(d, (pl.List, pl.Array)):
        return holds_binary(d.inner)
    if isinstance(d, pl.Struct):
        return any(holds_binary(f.dtype) for f in d.fields)
    return d == pl.Binary


def column_rows(source, frame, casts=None):
    casts = casts or {}
    for name in frame.columns:
        target = casts.get(name)
        s = frame[name] if target is None else frame[name].cast(target)
        if not holds_binary(s.dtype):
            yield [source, name, dtype_datum(target) if target is not None else False,
                   dtype_datum(s.dtype), s.to_list()]


def print_rows(case, source, frame, casts=None):
    casts = casts or {}
    for name in frame.columns:
        target = casts.get(name)
        s = frame[name] if target is None else frame[name].cast(target)
        yield [f"{case}:{name}", source, name,
               dtype_datum(target) if target is not None else False, repr(s)]


generated().write_parquet(DATA / "nested-values.parquet", row_group_size=4, statistics=False)

pair = {"pair": pl.Array(pl.Float64, 2)}
sources = [
    ("nested.ndjson", pl.read_ndjson(DATA / "nested.ndjson"), None),
    ("nested.json", pl.read_json(DATA / "nested.json"), None),
    ("nested-nulls.ndjson", pl.read_ndjson(DATA / "nested-nulls.ndjson"), pair),
    ("nested-nulls.json", pl.read_json(DATA / "nested-nulls.json"), pair),
    ("nested-values.parquet", pl.read_parquet(DATA / "nested-values.parquet"), None),
]
aggs = [(f"agg:{name}", frame.select("v"), None) for name, frame in agg_frames().items()]

columns = [row for source, frame, casts in sources + aggs
           for row in column_rows(source, frame, casts)]
prints = [row for source, frame, casts in sources + aggs
          for row in print_rows(source, source, frame, casts)]

out = [";; Generated by scripts/nested-values-expected.py from Python polars "
       f"{pl.__version__}; do not edit.",
       "#hasheq((columns . ("]
out.extend(f"   {datum(row)}" for row in columns)
out[-1] += "))"
out.append("        (prints . (")
out.extend(f"   {datum(row)}" for row in prints)
out[-1] += ")))"
(DATA / "nested-values-expected.rktd").write_text("\n".join(out) + "\n")
