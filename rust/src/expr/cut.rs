use crate::prelude::*;
use crate::{
    boxed_result, deref_arg, slice_or_empty, str_list_arg, StrListArg,
};

/// # Safety
/// As for `slice_or_empty`.
unsafe fn numbers_arg(
    data: *const f64,
    n: usize,
    what: &str,
) -> PolarsResult<Vec<f64>> {
    unsafe { slice_or_empty(data, n) }
        .map(<[f64]>::to_vec)
        .ok_or_else(|| polars_err!(ComputeError: "{} are null", what))
}

/// The bins' labels, or `None` for no strings: there is always one bin.
///
/// # Safety
/// As for `str_list_arg`.
unsafe fn labels_arg<'a>(
    labels: StrListArg,
) -> PolarsResult<Option<Vec<&'a str>>> {
    let labels = unsafe { str_list_arg(labels) }?;
    Ok((!labels.is_empty()).then_some(labels))
}

/// The bin each value is in, between `breaks`, as an Enum of `labels`.
#[no_mangle]
pub extern "C" fn expr_cut(
    e: *const Expr,
    breaks: *const f64,
    n: usize,
    labels: StrListArg,
    left_closed: u8,
    include_breaks: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let breaks = unsafe { numbers_arg(breaks, n, "the breaks") }?;
        let labels = unsafe { labels_arg(labels) }?;
        Ok(e.clone()
            .cut(breaks, labels, left_closed != 0, include_breaks != 0))
    })
}

/// As `expr_cut`, as a Categorical, between the values at `quantiles`.
#[no_mangle]
pub extern "C" fn expr_qcut(
    e: *const Expr,
    quantiles: *const f64,
    n: usize,
    labels: StrListArg,
    left_closed: u8,
    allow_duplicates: u8,
    include_breaks: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let quantiles = unsafe { numbers_arg(quantiles, n, "the quantiles") }?;
        let labels = unsafe { labels_arg(labels) }?;
        Ok(e.clone().qcut(
            quantiles,
            labels,
            left_closed != 0,
            allow_duplicates != 0,
            include_breaks != 0,
        ))
    })
}

/// As `expr_qcut`, into `n_bins` bins of equal probability.
#[no_mangle]
pub extern "C" fn expr_qcut_uniform(
    e: *const Expr,
    n_bins: usize,
    labels: StrListArg,
    left_closed: u8,
    allow_duplicates: u8,
    include_breaks: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let labels = unsafe { labels_arg(labels) }?;
        Ok(e.clone().qcut_uniform(
            n_bins,
            labels,
            left_closed != 0,
            allow_duplicates != 0,
            include_breaks != 0,
        ))
    })
}
