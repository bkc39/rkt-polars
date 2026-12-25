use crate::prelude::*;
use crate::{boxed_result, deref_arg};

// Aggregations: collapse a column to a single value when used inside
// .agg(...), or to a length-1 result when used at the top level.
expr_unop!(expr_sum, |e| e.sum());
expr_unop!(expr_mean, |e| e.mean());
expr_unop!(expr_min, |e| e.min());
expr_unop!(expr_max, |e| e.max());
expr_unop!(expr_count, |e| e.count());
expr_unop!(expr_n_unique, |e| e.n_unique());
expr_unop!(expr_first, |e| e.first());
expr_unop!(expr_last, |e| e.last());
expr_unop!(expr_median, |e| e.median());

// std / var carry a ddof parameter (degrees-of-freedom adjustment);
// matches polars and pandas defaults of 1 on the Racket side.
expr_unop_u8!(expr_std, |e, ddof| e.std(ddof));
expr_unop_u8!(expr_var, |e, ddof| e.var(ddof));

/// Python's `pl.len()`: the number of rows in the frame or the group.
#[no_mangle]
pub extern "C" fn expr_row_count() -> *mut Expr {
    boxed_result(|| Ok(len()))
}

/// Python's `Expr.len`: the number of values, nulls included.
#[no_mangle]
pub extern "C" fn expr_len(e: *const Expr) -> *mut Expr {
    boxed_result(|| Ok(unsafe { deref_arg(e, "expr") }?.clone().len()))
}

pub(crate) fn quantile_method(code: u8) -> PolarsResult<QuantileMethod> {
    Ok(match code {
        0 => QuantileMethod::Nearest,
        1 => QuantileMethod::Linear,
        2 => QuantileMethod::Lower,
        3 => QuantileMethod::Higher,
        4 => QuantileMethod::Midpoint,
        5 => QuantileMethod::Equiprobable,
        n => {
            polars_bail!(ComputeError: "unknown quantile method code {}", n)
        }
    })
}

/// The `quantile` of `e`: a number, or a list of them for a list each, with
/// the interpolation codes of `series_quantile_v2`.
#[no_mangle]
pub extern "C" fn expr_quantile(
    e: *const Expr,
    quantile: *const Expr,
    method: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        let quantile = unsafe { deref_arg(quantile, "quantile") }?.clone();
        Ok(e.quantile(quantile, quantile_method(method)?))
    })
}

#[no_mangle]
pub extern "C" fn expr_mode(e: *const Expr, maintain_order: u8) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        Ok(e.mode(maintain_order != 0))
    })
}

/// The correlation of two columns: method 0 is Pearson's, 1 Spearman's.
#[no_mangle]
pub extern "C" fn expr_corr(
    a: *const Expr,
    b: *const Expr,
    method: u8,
) -> *mut Expr {
    boxed_result(|| {
        let a = unsafe { deref_arg(a, "a") }?.clone();
        let b = unsafe { deref_arg(b, "b") }?.clone();
        match method {
            0 => Ok(pearson_corr(a, b)),
            1 => Ok(spearman_rank_corr(a, b, false)),
            n => {
                polars_bail!(
                    ComputeError: "unknown correlation method code {}", n
                )
            }
        }
    })
}

#[no_mangle]
pub extern "C" fn expr_cov(
    a: *const Expr,
    b: *const Expr,
    ddof: u8,
) -> *mut Expr {
    boxed_result(|| {
        let a = unsafe { deref_arg(a, "a") }?.clone();
        let b = unsafe { deref_arg(b, "b") }?.clone();
        Ok(cov(a, b, ddof))
    })
}
