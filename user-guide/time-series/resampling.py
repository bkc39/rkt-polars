"""rkt-polars user guide — Time series: Resampling (Python reference).

Mirrors https://docs.pola.rs/user-guide/transformations/time-series/resampling/
and resampling.rkt.

Inside `nix develop`:
    python user-guide/time-series/resampling.py
"""

from datetime import datetime

import polars as pl

readings = pl.DataFrame(
    {
        "time": pl.datetime_range(
            datetime(2021, 12, 16), datetime(2021, 12, 16, 3), "30m", eager=True
        ),
        "groups": ["a", "a", "a", "b", "b", "a", "a"],
        "values": [1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0],
    }
)
print(readings)

# --- upsampling, then filling forward ------------------------------------
print(readings.upsample("time", every="15m").fill_null(strategy="forward"))

# --- upsampling, then interpolating --------------------------------------
print(readings.upsample("time", every="15m").interpolate().fill_null(strategy="forward"))
