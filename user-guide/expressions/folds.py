"""rkt-polars user guide — Expressions: Folds (Python reference).

Mirrors https://docs.pola.rs/user-guide/expressions/folds/ and folds.rkt.

Inside `nix develop`:
    python user-guide/expressions/folds.py
"""

import operator

import polars as pl

# --- across the columns of each row ---------------------------------------
labelled = pl.DataFrame({"label": ["foo", "bar", "spam"], "a": [1, 2, 3], "b": [10, 20, 30]})
print(
    labelled.select(
        pl.sum_horizontal("a", "b").alias("sum"),
        pl.max_horizontal("a", "b", 15).alias("at-least-15"),
    )
)

# --- a fold ---------------------------------------------------------------
print(
    labelled.select(
        pl.fold(acc=pl.lit(1), function=operator.mul, exprs=pl.col("a", "b")).alias("product")
    )
)

# --- one condition of several ---------------------------------------------
pairs = pl.DataFrame({"a": [1, 2, 3], "b": [0, 1, 2]})
print(pairs.filter(pl.all_horizontal(pl.all() > 1)))

# --- text -----------------------------------------------------------------
mixed = pl.DataFrame({"a": ["a", "b", "c"], "b": [1, 2, 3]})
print(mixed.select(pl.concat_str("a", "b")))
print(mixed.select(pl.concat_str("a", "b", separator="-")))
