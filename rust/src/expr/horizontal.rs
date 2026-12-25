use crate::prelude::*;
use crate::{boxed_result, exprs_arg, name_arg, StrArg};
use polars::lazy::dsl::{
    all_horizontal, any_horizontal, concat_str, max_horizontal,
    mean_horizontal, min_horizontal, sum_horizontal,
};

/// `build` of the expressions at `exprs`, one row of values at a time.
fn row_wise(
    exprs: *const *const Expr,
    n: usize,
    build: impl FnOnce(Vec<Expr>) -> PolarsResult<Expr>,
) -> *mut Expr {
    boxed_result(|| {
        let exprs = unsafe { exprs_arg(exprs, n) }?;
        polars_ensure!(
            !exprs.is_empty(),
            ComputeError: "a row-wise expression needs at least one input"
        );
        build(exprs)
    })
}

#[no_mangle]
pub extern "C" fn expr_sum_horizontal(
    exprs: *const *const Expr,
    n: usize,
    ignore_nulls: u8,
) -> *mut Expr {
    row_wise(exprs, n, |exprs| sum_horizontal(exprs, ignore_nulls != 0))
}

#[no_mangle]
pub extern "C" fn expr_mean_horizontal(
    exprs: *const *const Expr,
    n: usize,
    ignore_nulls: u8,
) -> *mut Expr {
    row_wise(exprs, n, |exprs| mean_horizontal(exprs, ignore_nulls != 0))
}

#[no_mangle]
pub extern "C" fn expr_min_horizontal(
    exprs: *const *const Expr,
    n: usize,
) -> *mut Expr {
    row_wise(exprs, n, min_horizontal)
}

#[no_mangle]
pub extern "C" fn expr_max_horizontal(
    exprs: *const *const Expr,
    n: usize,
) -> *mut Expr {
    row_wise(exprs, n, max_horizontal)
}

#[no_mangle]
pub extern "C" fn expr_any_horizontal(
    exprs: *const *const Expr,
    n: usize,
) -> *mut Expr {
    row_wise(exprs, n, any_horizontal)
}

#[no_mangle]
pub extern "C" fn expr_all_horizontal(
    exprs: *const *const Expr,
    n: usize,
) -> *mut Expr {
    row_wise(exprs, n, all_horizontal)
}

/// The inputs as text, joined by `separator`: a null makes the row null
/// unless `ignore_nulls` skips it.
#[no_mangle]
pub extern "C" fn expr_concat_str(
    exprs: *const *const Expr,
    n: usize,
    separator: StrArg,
    ignore_nulls: u8,
) -> *mut Expr {
    row_wise(exprs, n, |exprs| {
        let separator = unsafe { name_arg(separator, "the separator") }?;
        Ok(concat_str(exprs, separator, ignore_nulls != 0))
    })
}
