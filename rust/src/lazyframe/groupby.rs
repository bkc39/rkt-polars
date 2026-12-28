use crate::prelude::*;
use crate::*;

#[no_mangle]
pub extern "C" fn lazyframe_group_by_agg(
    lf: *mut LazyFrame,
    key_ptrs: *const *const Expr,
    n_keys: usize,
    agg_ptrs: *const *const Expr,
    n_aggs: usize,
) -> *mut LazyFrame {
    if lf.is_null() {
        return ptr::null_mut();
    }
    let keys = match unsafe { collect_exprs(key_ptrs, n_keys) } {
        Some(v) => v,
        None => return ptr::null_mut(),
    };
    let aggs = match unsafe { collect_exprs(agg_ptrs, n_aggs) } {
        Some(v) => v,
        None => return ptr::null_mut(),
    };
    let lf_ref = unsafe { (*lf).clone() };
    Box::into_raw(Box::new(lf_ref.group_by(keys).agg(aggs)))
}

/// `lf` with the column that `index` computes, and that column's expression:
/// polars panics on an index that does not resolve.
fn indexed(mut lf: LazyFrame, index: &Expr) -> PolarsResult<(LazyFrame, Expr)> {
    if matches!(index, Expr::Column(_)) {
        return Ok((lf, index.clone()));
    }
    let schema = lf.collect_schema()?;
    let name = index.to_field(&schema)?.name;
    Ok((lf.with_column(index.clone()), Expr::Column(name)))
}

fn label(code: u8) -> PolarsResult<Label> {
    Ok(match code {
        0 => Label::Left,
        1 => Label::Right,
        2 => Label::DataPoint,
        n => polars_bail!(ComputeError: "unknown label code {}", n),
    })
}

fn start_by(code: u8) -> PolarsResult<StartBy> {
    Ok(match code {
        0 => StartBy::WindowBound,
        1 => StartBy::DataPoint,
        2 => StartBy::Monday,
        3 => StartBy::Tuesday,
        4 => StartBy::Wednesday,
        5 => StartBy::Thursday,
        6 => StartBy::Friday,
        7 => StartBy::Saturday,
        8 => StartBy::Sunday,
        n => polars_bail!(ComputeError: "unknown start code {}", n),
    })
}

/// The aggregates of the windows on the column `index` that start `every`
/// apart and are `period` long, within each group of the keys, if any.
#[no_mangle]
#[allow(clippy::too_many_arguments)]
pub extern "C" fn lazyframe_group_by_dynamic(
    lf: *const LazyFrame,
    index: *const Expr,
    key_ptrs: *const *const Expr,
    n_keys: usize,
    agg_ptrs: *const *const Expr,
    n_aggs: usize,
    every: StrArg,
    period: StrArg,
    offset: StrArg,
    closed: u8,
    label_code: u8,
    start_code: u8,
    include_boundaries: u8,
) -> *mut LazyFrame {
    boxed_result(|| {
        let lf = unsafe { deref_arg(lf, "lazyframe") }?.clone();
        let index = unsafe { deref_arg(index, "index") }?;
        let keys = unsafe { exprs_arg(key_ptrs, n_keys) }?;
        let aggs = unsafe { exprs_arg(agg_ptrs, n_aggs) }?;
        let options = DynamicGroupOptions {
            every: unsafe { interval_arg(every) }?,
            period: unsafe { interval_arg(period) }?,
            offset: unsafe { interval_arg(offset) }?,
            label: label(label_code)?,
            include_boundaries: include_boundaries != 0,
            closed_window: closed_window(closed)?,
            start_by: start_by(start_code)?,
            ..Default::default()
        };
        let (lf, index) = indexed(lf, index)?;
        Ok(lf.group_by_dynamic(index, keys, options).agg(aggs))
    })
}

/// The aggregates of each row's window on the column `index`, as
/// `expr_rolling_index` places it, within each group of the keys, if any.
#[no_mangle]
#[allow(clippy::too_many_arguments)]
pub extern "C" fn lazyframe_rolling(
    lf: *const LazyFrame,
    index: *const Expr,
    key_ptrs: *const *const Expr,
    n_keys: usize,
    agg_ptrs: *const *const Expr,
    n_aggs: usize,
    period: StrArg,
    offset: StrArg,
    closed: u8,
) -> *mut LazyFrame {
    boxed_result(|| {
        let lf = unsafe { deref_arg(lf, "lazyframe") }?.clone();
        let index = unsafe { deref_arg(index, "index") }?;
        let keys = unsafe { exprs_arg(key_ptrs, n_keys) }?;
        let aggs = unsafe { exprs_arg(agg_ptrs, n_aggs) }?;
        let (period, offset) = unsafe { rolling_span(period, offset) }?;
        let options = RollingGroupOptions {
            period,
            offset,
            closed_window: closed_window(closed)?,
            ..Default::default()
        };
        let (lf, index) = indexed(lf, index)?;
        Ok(lf.rolling(index, keys, options).agg(aggs))
    })
}

// ===== Phase A6: more LazyFrame ops (sort / unique / drop_nulls) =====
