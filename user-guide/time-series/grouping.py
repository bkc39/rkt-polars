"""rkt-polars user guide — Time series: Grouping (Python reference).

Mirrors https://docs.pola.rs/user-guide/transformations/time-series/rolling/
and grouping.rkt.

Inside `nix develop`:
    python user-guide/time-series/grouping.py
"""

from datetime import date, datetime
from pathlib import Path

import polars as pl

data_dir = Path(__file__).resolve().parent.parent.parent / "polars" / "scribblings" / "data"

stock = pl.read_csv(data_dir / "apple_stock.csv", try_parse_dates=True).sort("Date")

# --- grouping by fixed windows -------------------------------------------
print(
    stock.group_by_dynamic("Date", every="1y")
    .agg(pl.col("Close").mean())
    .with_columns(pl.col("Date").dt.year().alias("year"))
)
print(
    stock.group_by_dynamic("Date", every="1y", label="datapoint")
    .agg(pl.col("Close").mean())
    .head(3)
)

# --- expressions in dynamic groups ---------------------------------------
days_2021 = pl.DataFrame(
    {"time": pl.date_range(date(2021, 1, 1), date(2021, 12, 31), "1d", eager=True)}
)
print(
    days_2021.group_by_dynamic("time", every="1mo", period="1mo", closed="left").agg(
        pl.col("time").cum_count().reverse().head(3).alias("day/eom"),
        pl.col("time").last().dt.day().alias("days_in_month"),
    )
)

# --- grouping by rolling windows -----------------------------------------
sold = pl.DataFrame({"day": [date(2021, 1, 6), date(2021, 1, 10)], "sold": [3, 4]})
print(sold.rolling("day", period="5d").agg(pl.col("sold").sum()))

# --- combining groups ----------------------------------------------------
half_hours = pl.DataFrame(
    {
        "time": pl.datetime_range(
            datetime(2021, 12, 16), datetime(2021, 12, 16, 3), "30m", eager=True
        ),
        "groups": ["a", "a", "a", "b", "b", "a", "a"],
    }
)
print(half_hours)
print(
    half_hours.group_by_dynamic(
        "time", every="1h", closed="both", group_by="groups", include_boundaries=True
    ).agg(pl.len())
)
