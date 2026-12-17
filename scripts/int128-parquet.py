"""Writes polars/scribblings/data/int128.parquet: one Int128 column, a dtype rkt-polars
reads (as 'unknown) but cannot build.

Run from the repo root with Python polars 1.42.1:
    python3 -I scripts/int128-parquet.py
"""

import pathlib

import polars as pl

ROOT = pathlib.Path(__file__).resolve().parent.parent

pl.DataFrame({"x": pl.Series([1, 2], dtype=pl.Int128)}).write_parquet(
    ROOT / "polars" / "scribblings" / "data" / "int128.parquet"
)
