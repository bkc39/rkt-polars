use crate::prelude::*;
use crate::*;

#[no_mangle]
pub extern "C" fn lazyframe_sort_with_options_v2(
    lf: *const LazyFrame,
    by: StrListArg,
    descending: *const u8,
    nulls_last: *const u8,
    n: usize,
    maintain_order: u8,
) -> *mut LazyFrame {
    boxed_unguarded(|| {
        let lf = unsafe { deref_arg(lf, "lazyframe") }?;
        let (names, opts) = unsafe {
            named_sort(by, descending, nulls_last, n, maintain_order)
        }?;
        let by_exprs: Vec<Expr> = names.into_iter().map(col).collect();
        Ok(lf.clone().sort_by_exprs(by_exprs, opts))
    })
}

/// As `lazyframe_sort_with_options_v2`, by expressions.
#[no_mangle]
pub extern "C" fn lazyframe_sort_by_exprs(
    lf: *const LazyFrame,
    by: *const *const Expr,
    descending: *const u8,
    nulls_last: *const u8,
    n: usize,
    maintain_order: u8,
) -> *mut LazyFrame {
    boxed_result(|| {
        let lf = unsafe { deref_arg(lf, "lazyframe") }?;
        let by = unsafe { exprs_arg(by, n) }?;
        let opts = unsafe {
            sort_multiple_options(descending, nulls_last, n, maintain_order)
        }
        .map_err(|cause| polars_err!(ComputeError: "{}", cause))?;
        Ok(lf.clone().sort_by_exprs(by, opts))
    })
}
