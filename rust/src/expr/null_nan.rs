use crate::prelude::*;
use crate::{boxed_result, deref_arg, exprs_arg};

expr_unop!(expr_not, |e| e.not());
expr_unop!(expr_neg, |e| -e);
expr_unop!(expr_is_null, |e| e.is_null());
expr_unop!(expr_is_not_null, |e| e.is_not_null());

// Null / NaN handling.
expr_unop!(expr_drop_nulls, |e| e.drop_nulls());
expr_unop!(expr_drop_nans, |e| e.drop_nans());
expr_unop!(expr_is_nan, |e| e.is_nan());
expr_unop!(expr_is_not_nan, |e| e.is_not_nan());
expr_unop!(expr_is_finite, |e| e.is_finite());
expr_unop!(expr_is_infinite, |e| e.is_infinite());
expr_binop!(expr_fill_null, |a, b| a.fill_null(b));
expr_binop!(expr_fill_nan, |a, b| a.fill_nan(b));

/// The first value that is not null in each row, left to right.
#[no_mangle]
pub extern "C" fn expr_coalesce(
    exprs: *const *const Expr,
    n: usize,
) -> *mut Expr {
    boxed_result(|| {
        let exprs = unsafe { exprs_arg(exprs, n) }?;
        polars_ensure!(
            !exprs.is_empty(),
            ComputeError: "coalesce needs at least one expression"
        );
        Ok(coalesce(&exprs))
    })
}

/// Fills the nulls between two values: method 0 is linear, 1 nearest.
#[no_mangle]
pub extern "C" fn expr_interpolate(e: *const Expr, method: u8) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        let method = match method {
            0 => InterpolationMethod::Linear,
            1 => InterpolationMethod::Nearest,
            n => polars_bail!(
                ComputeError: "unknown interpolation method code {}", n
            ),
        };
        Ok(e.interpolate(method))
    })
}
