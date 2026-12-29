use super::range::{closed_window, interval_arg};
use crate::prelude::*;
use crate::{boxed_result, deref_arg, quantile_method, slice_or_empty, StrArg};
use polars::polars_compute::rolling::RollingQuantileParams;
use polars_plan::prelude::FunctionOptions;

const MICROSECONDS_IN_DAY: f64 = 86_400_000_000.0;

#[derive(Clone, Copy)]
enum Reduction {
    Mean,
    Sum,
    Min,
    Max,
    Quantile(RollingQuantileParams),
    Std(RollingVarParams),
    Var(RollingVarParams),
    Rank(RollingRankMethod, Option<u64>),
    Skew { bias: bool },
    Kurtosis { fisher: bool, bias: bool },
}

impl Reduction {
    fn params(self) -> Option<RollingFnParams> {
        Some(match self {
            Self::Mean | Self::Sum | Self::Min | Self::Max => return None,
            Self::Quantile(params) => RollingFnParams::Quantile(params),
            Self::Std(params) | Self::Var(params) => {
                RollingFnParams::Var(params)
            }
            Self::Rank(method, seed) => RollingFnParams::Rank { method, seed },
            Self::Skew { bias } => RollingFnParams::Skew { bias },
            Self::Kurtosis { fisher, bias } => {
                RollingFnParams::Kurtosis { fisher, bias }
            }
        })
    }

    fn name(self) -> &'static str {
        match self {
            Self::Mean => "rolling_mean",
            Self::Sum => "rolling_sum",
            Self::Min => "rolling_min",
            Self::Max => "rolling_max",
            Self::Quantile(_) => "rolling_quantile",
            Self::Std(_) => "rolling_std",
            Self::Var(_) => "rolling_var",
            Self::Rank(..) => "rolling_rank",
            Self::Skew { .. } => "rolling_skew",
            Self::Kurtosis { .. } => "rolling_kurtosis",
        }
    }

    /// Whether a reduction of dates or times is itself one.
    fn keeps_time(self) -> bool {
        matches!(self, Self::Mean | Self::Quantile(_))
    }

    /// The dtype of the reduction of a column of dtype `of`.
    fn dtype(self, of: &DataType) -> DataType {
        match (self, of) {
            (Self::Rank(RollingRankMethod::Average, _), _) => DataType::Float64,
            (Self::Rank(..), _) => IDX_DTYPE,
            (_, DataType::Date) if self.keeps_time() => {
                DataType::Datetime(TimeUnit::Microseconds, None)
            }
            (_, of) if self.keeps_time() && of.is_temporal() => of.clone(),
            (_, DataType::Float32) => DataType::Float32,
            _ => DataType::Float64,
        }
    }
}

fn rank_method(code: u8) -> PolarsResult<RollingRankMethod> {
    Ok(match code {
        0 => RollingRankMethod::Average,
        1 => RollingRankMethod::Min,
        2 => RollingRankMethod::Max,
        3 => RollingRankMethod::Dense,
        4 => RollingRankMethod::Random,
        n => polars_bail!(ComputeError: "unknown rank method code {}", n),
    })
}

/// `option` is the method of a quantile or a rank, the `ddof` of a std or a
/// var, and otherwise bit 0 for `bias` and bit 1 for `fisher`.
///
/// # Safety
/// A non-NULL `seed` points to a `u64`.
unsafe fn reduction(
    code: u8,
    option: u8,
    quantile: f64,
    seed: *const u64,
) -> PolarsResult<Reduction> {
    let bias = option & 1 != 0;
    Ok(match code {
        0 => Reduction::Mean,
        1 => Reduction::Sum,
        2 => Reduction::Min,
        3 => Reduction::Max,
        4 => Reduction::Quantile(RollingQuantileParams {
            prob: quantile,
            method: quantile_method(option)?,
        }),
        5 => Reduction::Std(RollingVarParams { ddof: option }),
        6 => Reduction::Var(RollingVarParams { ddof: option }),
        7 => Reduction::Rank(
            rank_method(option)?,
            unsafe { seed.as_ref() }.copied(),
        ),
        8 => Reduction::Skew { bias },
        9 => Reduction::Kurtosis {
            fisher: option & 2 != 0,
            bias,
        },
        n => polars_bail!(ComputeError: "unknown rolling code {}", n),
    })
}

/// Polars' weighted quantile reads a whole window at every row, past the end
/// of the column too, so only full windows are asked of it.
fn weighted_quantile(
    s: &Series,
    options: RollingOptionsFixedWindow,
) -> PolarsResult<Series> {
    let window = options.window_size;
    if s.len() < window {
        return Ok(Series::full_null(s.name().clone(), s.len(), s.dtype()));
    }
    let ahead = if options.center {
        window.div_ceil(2) as i64 - 1
    } else {
        0
    };
    let trailing = s.rolling_quantile(RollingOptionsFixedWindow {
        center: false,
        min_periods: window,
        ..options
    })?;
    Ok(trailing.shift(-ahead))
}

/// `reduced`, the floats a mean or a quantile makes of the physical values of
/// a column of dtype `of`, as a date or time where `of` is one.
fn with_time(reduced: Series, of: &DataType) -> PolarsResult<Series> {
    Ok(match of {
        DataType::Date => (reduced * MICROSECONDS_IN_DAY)
            .cast(&DataType::Int64)?
            .into_datetime(TimeUnit::Microseconds, None),
        DataType::Datetime(unit, zone) => reduced
            .cast(&DataType::Int64)?
            .into_datetime(*unit, zone.clone()),
        DataType::Duration(unit) => {
            reduced.cast(&DataType::Int64)?.into_duration(*unit)
        }
        DataType::Time => reduced.cast(&DataType::Int64)?.into_time(),
        _ => reduced,
    })
}

fn reduced(
    s: &Series,
    reduction: Reduction,
    mut options: RollingOptionsFixedWindow,
) -> PolarsResult<Series> {
    let of = s.dtype();
    let ranks_nothing =
        options.window_size == 0 && matches!(reduction, Reduction::Rank(..));
    if s.is_empty() || ranks_nothing {
        let dtype = reduction.dtype(of);
        return Ok(Series::full_null(s.name().clone(), s.len(), &dtype));
    }
    if reduction.keeps_time() && of.is_temporal() {
        let floats = reduced(&s.to_physical_repr(), reduction, options)?;
        return with_time(floats, of);
    }
    let weighted = options.weights.is_some();
    let s = if weighted {
        polars_ensure!(
            of.is_numeric() || of.is_bool(),
            InvalidOperation: "weights take numbers, and dates and times only \
                in a mean, median or quantile; got dtype `{}`", of
        );
        polars_ensure!(
            !s.has_nulls(),
            InvalidOperation: "weights take a column without nulls"
        );
        s.to_float()?
    } else {
        // A window past both ends is no different, and polars allocates it.
        options.window_size = options.window_size.min(2 * s.len() + 1);
        options.min_periods = options.min_periods.min(options.window_size);
        s.clone()
    };
    match reduction {
        Reduction::Mean => s.rolling_mean(options),
        Reduction::Sum => s.rolling_sum(options),
        Reduction::Min => s.rolling_min(options),
        Reduction::Max => s.rolling_max(options),
        Reduction::Quantile(_) if weighted => weighted_quantile(&s, options),
        Reduction::Quantile(_) => s.rolling_quantile(options),
        Reduction::Std(_) => s.rolling_std(options),
        Reduction::Var(_) => s.rolling_var(options),
        Reduction::Rank(..) => s.rolling_rank(options),
        Reduction::Skew { .. } => rolling_skew(&s, options),
        Reduction::Kurtosis { .. } => rolling_kurtosis(&s, options),
    }
}

/// The function `e` as one that keeps its input's length, so that polars
/// spreads its value of a scalar over the rows as it does its own functions'.
fn length_preserving(e: Expr, name: &'static str) -> Expr {
    let Expr::AnonymousFunction {
        input, function, ..
    } = e
    else {
        unreachable!("apply builds an anonymous function");
    };
    Expr::AnonymousFunction {
        input,
        function,
        options: FunctionOptions::length_preserving(),
        fmt_str: Box::new(PlSmallStr::from_static(name)),
    }
}

/// `reduced` as an expression: polars' own panics on weights beside a null,
/// on the skew of an empty column, on weighted integers within `over`, and on
/// the rank of a null in no rows, and allocates the window of a quantile.
fn rolled(
    e: Expr,
    reduction: Reduction,
    options: RollingOptionsFixedWindow,
) -> Expr {
    let rolled = e.apply(
        move |c| {
            reduced(c.as_materialized_series(), reduction, options.clone())
                .map(Column::from)
        },
        move |_, field| {
            let dtype = reduction.dtype(field.dtype());
            Ok(Field::new(field.name().clone(), dtype))
        },
    );
    length_preserving(rolled, reduction.name())
}

/// `Expr::rolling_rank_by`, but of the rank's dtype where no row has a rank:
/// polars gives an empty column, or an all-null `by`, the dtype of `e`.
fn ranked_by(
    e: Expr,
    by: Expr,
    reduction: Reduction,
    options: RollingOptionsDynamicWindow,
) -> Expr {
    let ranked = e.apply_many(
        move |columns| {
            let s = columns[0].as_materialized_series();
            let by = columns[1].as_materialized_series();
            s.rolling_rank_by(by, options.clone())?
                .cast(&reduction.dtype(s.dtype()))
                .map(Column::from)
        },
        &[by],
        move |_, fields| {
            let dtype = reduction.dtype(fields[0].dtype());
            Ok(Field::new(fields[0].name().clone(), dtype))
        },
    );
    length_preserving(ranked, "rolling_rank_by")
}

/// Each row's reduction (0 mean, 1 sum, 2 min, 3 max, 4 quantile, 5 std,
/// 6 var, 7 rank, 8 skew, 9 kurtosis) of the `window` rows that end at it, or
/// have it at their center. A non-NULL `weights` holds `window` numbers.
#[no_mangle]
#[allow(clippy::too_many_arguments)]
pub extern "C" fn expr_rolling(
    e: *const Expr,
    code: u8,
    option: u8,
    quantile: f64,
    seed: *const u64,
    window: usize,
    min_samples: usize,
    center: u8,
    weights: *const f64,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        let reduction = unsafe { reduction(code, option, quantile, seed) }?;
        let weights = if weights.is_null() {
            None
        } else {
            unsafe { slice_or_empty(weights, window) }.map(<[f64]>::to_vec)
        };
        let native = weights.is_none();
        let options = RollingOptionsFixedWindow {
            window_size: window,
            min_periods: min_samples,
            weights,
            center: center != 0,
            fn_params: reduction.params(),
        };
        Ok(match reduction {
            Reduction::Mean if native => e.rolling_mean(options),
            Reduction::Sum if native => e.rolling_sum(options),
            Reduction::Min if native => e.rolling_min(options),
            Reduction::Max if native => e.rolling_max(options),
            Reduction::Std(_) if native => e.rolling_std(options),
            Reduction::Var(_) if native => e.rolling_var(options),
            _ => rolled(e, reduction, options),
        })
    })
}

/// As `expr_rolling`, over the rows whose `by` is within `window`, a
/// duration, of the row's own. There is no such skew or kurtosis.
#[no_mangle]
#[allow(clippy::too_many_arguments)]
pub extern "C" fn expr_rolling_by(
    e: *const Expr,
    by: *const Expr,
    code: u8,
    option: u8,
    quantile: f64,
    seed: *const u64,
    window: StrArg,
    min_samples: usize,
    closed: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        let by = unsafe { deref_arg(by, "by") }?.clone();
        let reduction = unsafe { reduction(code, option, quantile, seed) }?;
        let options = RollingOptionsDynamicWindow {
            window_size: unsafe { interval_arg(window) }?,
            min_periods: min_samples,
            closed_window: closed_window(closed)?,
            fn_params: reduction.params(),
        };
        Ok(match reduction {
            Reduction::Mean => e.rolling_mean_by(by, options),
            Reduction::Sum => e.rolling_sum_by(by, options),
            Reduction::Min => e.rolling_min_by(by, options),
            Reduction::Max => e.rolling_max_by(by, options),
            Reduction::Quantile(q) => {
                e.rolling_quantile_by(by, q.method, q.prob, options)
            }
            Reduction::Std(_) => e.rolling_std_by(by, options),
            Reduction::Var(_) => e.rolling_var_by(by, options),
            Reduction::Rank(..) => ranked_by(e, by, reduction, options),
            Reduction::Skew { .. } | Reduction::Kurtosis { .. } => {
                polars_bail!(ComputeError: "no rolling code {} by a column", code)
            }
        })
    })
}

/// The exponentially weighted mean (code 0), std (1) or var (2), where a row
/// counts for `1 - alpha` of the next one.
#[no_mangle]
pub extern "C" fn expr_ewm(
    e: *const Expr,
    code: u8,
    alpha: f64,
    adjust: u8,
    bias: u8,
    min_samples: usize,
    ignore_nulls: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        let options = EWMOptions {
            alpha,
            adjust: adjust != 0,
            bias: bias != 0,
            min_periods: min_samples,
            ignore_nulls: ignore_nulls != 0,
        };
        Ok(match code {
            0 => e.ewm_mean(options),
            1 => e.ewm_std(options),
            2 => e.ewm_var(options),
            n => polars_bail!(ComputeError: "unknown ewm code {}", n),
        })
    })
}

#[no_mangle]
pub extern "C" fn expr_ewm_mean_by(
    e: *const Expr,
    by: *const Expr,
    half_life: StrArg,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        let by = unsafe { deref_arg(by, "by") }?.clone();
        Ok(e.ewm_mean_by(by, unsafe { interval_arg(half_life) }?))
    })
}

/// `e` of the rows in each row's window on the column `index`: the `period`
/// that starts `offset` from the row, or that ends at it if `offset` is NULL.
#[no_mangle]
pub extern "C" fn expr_rolling_index(
    e: *const Expr,
    index: *const Expr,
    period: StrArg,
    offset: StrArg,
    closed: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        let index = unsafe { deref_arg(index, "index") }?.clone();
        let (period, offset) = unsafe { rolling_span(period, offset) }?;
        Ok(e.rolling(index, period, offset, closed_window(closed)?))
    })
}

/// The period and the offset of a rolling window, which ends at its row if
/// `offset` is NULL.
///
/// # Safety
/// As for `interval_arg`, but that `offset` may be NULL.
pub(crate) unsafe fn rolling_span(
    period: StrArg,
    offset: StrArg,
) -> PolarsResult<(Duration, Duration)> {
    let period = unsafe { interval_arg(period) }?;
    let offset = if offset.is_null() {
        -period
    } else {
        unsafe { interval_arg(offset) }?
    };
    Ok((period, offset))
}
