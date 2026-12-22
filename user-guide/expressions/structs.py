"""rkt-polars user guide — Expressions: Structs (Python reference).

Mirrors https://docs.pola.rs/user-guide/expressions/structs/
and structs.rkt.

Inside `nix develop`:
    python user-guide/expressions/structs.py
"""

import polars as pl

# --- structs -------------------------------------------------------------
ratings = pl.DataFrame(
    {
        "Movie": ["Cars", "IT", "ET", "Cars", "Up", "IT", "Cars", "ET", "Up", "Cars"],
        "Theatre": ["NE", "ME", "IL", "ND", "NE", "SD", "NE", "IL", "IL", "NE"],
        "Avg_Rating": [4.5, 4.4, 4.6, 4.3, 4.8, 4.7, 4.5, 4.9, 4.7, 4.6],
        "Count": [30, 27, 26, 29, 31, 28, 28, 26, 33, 28],
    }
)
print(ratings)

# --- encountering the data type Struct -----------------------------------
result = ratings.select(pl.col("Theatre").value_counts(sort=True))
print(result)

result = ratings.select(pl.col("Theatre").value_counts(sort=True)).unnest("Theatre")
print(result)

# --- inferring the data type Struct from dictionaries --------------------
rating_series = pl.Series(
    "ratings",
    [
        {"Movie": "Cars", "Theatre": "NE", "Avg_Rating": 4.5},
        {"Movie": "Toy Story", "Theatre": "ME", "Avg_Rating": 4.9},
    ],
)
print(rating_series)

null_rating_series = pl.Series(
    "ratings",
    [
        {"Movie": "Cars", "Theatre": "NE", "Avg_Rating": 4.5},
        {"Mov": "Toy Story", "Theatre": "ME", "Avg_Rating": 4.9},
        {"Movie": "Snow White", "Theatre": "IL", "Avg_Rating": "4.7"},
    ],
    strict=False,  # To show the final structs with `null` values.
)
print(null_rating_series)

# --- extracting individual values of a Struct ----------------------------
result = rating_series.struct.field("Movie")
print(result)

# --- renaming the fields of a Struct -------------------------------------
result = rating_series.struct.rename_fields(["Film", "State", "Value"])
print(result)

print(
    result.to_frame().unnest("ratings"),
)

# --- identifying duplicate rows ------------------------------------------
result = ratings.filter(pl.struct("Movie", "Theatre").is_duplicated())
print(result)

# --- multi-column ranking ------------------------------------------------
result = ratings.with_columns(
    pl.struct("Count", "Avg_Rating")
    .rank("dense", descending=True)
    .over("Movie", "Theatre")
    .alias("Rank")
).filter(pl.struct("Movie", "Theatre").is_duplicated())

print(result)


# --- using multiple columns in a single expression -----------------------
def ack(m, n):
    if not m:
        return n + 1
    if not n:
        return ack(m - 1, 1)
    return ack(m - 1, ack(m, n - 1))


values = pl.DataFrame(
    {
        "m": [0, 0, 0, 1, 1, 1, 2],
        "n": [2, 3, 4, 1, 2, 3, 1],
    }
)
result = values.with_columns(
    pl.struct(["m", "n"])
    .map_elements(lambda s: ack(s["m"], s["n"]), return_dtype=pl.Int64)
    .alias("ack")
)

print(result)
