"""rkt-polars user guide — Expressions: User-defined functions (Python reference).

Mirrors https://docs.pola.rs/user-guide/expressions/user-defined-python-functions/
and user-defined-functions.rkt.

Inside `nix develop`:
    python user-guide/expressions/user_defined_functions.py
"""

import polars as pl

# --- a function of a whole column, as an expression -----------------------
keyed = pl.DataFrame({"keys": ["a", "a", "b", "b"], "values": [10, 7, 1, 23]})
print(
    keyed.with_columns(
        (pl.col("values") - pl.col("values").mean()).alias("diff"),
        (pl.col("values") - pl.col("values").mean().over("keys")).alias("group-diff"),
    )
)


# --- a function of each value ---------------------------------------------
def collatz_steps(n: int) -> int:
    steps = 0
    while n != 1:
        n = n // 2 if n % 2 == 0 else 3 * n + 1
        steps += 1
    return steps


starts = pl.DataFrame({"n": [6, None, 27, 97]})
print(
    starts.with_columns(
        pl.col("n").map_elements(collatz_steps, return_dtype=pl.UInt32).alias("steps")
    )
)
