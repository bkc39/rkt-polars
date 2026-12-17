use crate::prelude::*;
use crate::{
    boxed_result, deref_arg, explode_options, optional_name, selector_arg,
    StrArg,
};

#[no_mangle]
pub extern "C" fn lazyframe_unique(lf: *mut LazyFrame) -> *mut LazyFrame {
    if lf.is_null() {
        return ptr::null_mut();
    }
    let lf_ref = unsafe { (*lf).clone() };
    Box::into_raw(Box::new(
        lf_ref.unique(None, polars::prelude::UniqueKeepStrategy::Any),
    ))
}

#[no_mangle]
pub extern "C" fn lazyframe_drop_nulls(lf: *mut LazyFrame) -> *mut LazyFrame {
    if lf.is_null() {
        return ptr::null_mut();
    }
    let lf_ref = unsafe { (*lf).clone() };
    let subset: Option<Selector> = None;
    Box::into_raw(Box::new(lf_ref.drop_nulls(subset)))
}

/// The list and array columns that the `n` selectors pick, exploded together.
///
/// # Safety
/// `lf` is NULL or a live plan, and `columns` is as for `selector_arg`.
#[no_mangle]
pub unsafe extern "C" fn lazyframe_explode(
    lf: *const LazyFrame,
    columns: *const *const Expr,
    n: usize,
    empty_as_null: u8,
    keep_nulls: u8,
) -> *mut LazyFrame {
    boxed_result(|| {
        let lf = unsafe { deref_arg(lf, "lazyframe") }?;
        let columns = unsafe { selector_arg(columns, n) }?;
        let options = explode_options(empty_as_null, keep_nulls);
        Ok(lf.clone().explode(columns, options))
    })
}

/// The struct columns that the `n` selectors pick, or every one, with
/// `columns` unread, when `all_structs` is not 0, each replaced by its
/// fields. A non-NULL `separator` names a field
/// `<column><separator><field>`.
///
/// # Safety
/// `lf` is NULL or a live plan, `columns` is as for `selector_arg`, and
/// `separator` is as for `str_arg`.
#[no_mangle]
pub unsafe extern "C" fn lazyframe_unnest(
    lf: *const LazyFrame,
    columns: *const *const Expr,
    n: usize,
    all_structs: u8,
    separator: StrArg,
) -> *mut LazyFrame {
    boxed_result(|| {
        let lf = unsafe { deref_arg(lf, "lazyframe") }?;
        let columns = if all_structs != 0 {
            Selector::ByDType(DataTypeSelector::Struct)
        } else {
            unsafe { selector_arg(columns, n) }?
        };
        Ok(lf.clone().unnest(columns, optional_name(separator)?))
    })
}

// ===== Phase A7: lazy head / tail / slice =====

fn saturating_rows(n: usize) -> IdxSize {
    IdxSize::try_from(n).unwrap_or(IdxSize::MAX)
}

#[no_mangle]
pub extern "C" fn lazyframe_head(
    lf: *mut LazyFrame,
    n: usize,
) -> *mut LazyFrame {
    if lf.is_null() {
        return ptr::null_mut();
    }
    let lf_ref = unsafe { (*lf).clone() };
    Box::into_raw(Box::new(lf_ref.limit(saturating_rows(n))))
}

#[no_mangle]
pub extern "C" fn lazyframe_tail(
    lf: *mut LazyFrame,
    n: usize,
) -> *mut LazyFrame {
    if lf.is_null() {
        return ptr::null_mut();
    }
    let lf_ref = unsafe { (*lf).clone() };
    Box::into_raw(Box::new(lf_ref.tail(saturating_rows(n))))
}

#[no_mangle]
pub extern "C" fn lazyframe_slice(
    lf: *mut LazyFrame,
    offset: i64,
    length: usize,
) -> *mut LazyFrame {
    if lf.is_null() {
        return ptr::null_mut();
    }
    let lf_ref = unsafe { (*lf).clone() };
    let start = offset.max(-i64::from(IdxSize::MAX));
    let skipped = usize::try_from(start.abs_diff(offset)).unwrap_or(usize::MAX);
    let rows = saturating_rows(length.saturating_sub(skipped));
    Box::into_raw(Box::new(lf_ref.slice(start, rows)))
}

// ===== Phase A8: lazy join =====
//
// Mirrors the eager `dataframe_join` ABI exactly: same `CompatJoinKind`
// tags, same packed left/right key-name arrays.  Cross uses
// `LazyFrame::cross_join`; inner/left/outer go through `.join` with
// per-side `Vec<Expr>` built from `col(name)`.
