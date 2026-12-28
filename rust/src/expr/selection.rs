use crate::prelude::*;
use crate::*;

// ----- sorting / selection helpers -----

expr_unop!(expr_reverse, |e| e.reverse());
expr_binop!(expr_filter, |a, b| a.filter(b));
expr_binop!(expr_gather, |a, b| a.gather(b, false));

#[no_mangle]
pub extern "C" fn expr_sort_by_with_options(
    e: *const Expr,
    by: *const *const Expr,
    descending: *const u8,
    nulls_last: *const u8,
    n: usize,
    maintain_order: u8,
) -> *mut Expr {
    if e.is_null() {
        return ptr::null_mut();
    }
    let opts = match unsafe {
        sort_multiple_options(descending, nulls_last, n, maintain_order)
    } {
        Ok(o) => o,
        Err(_) => return ptr::null_mut(),
    };
    let by_vec = match unsafe { collect_exprs(by, n) } {
        Some(v) => v,
        None => return ptr::null_mut(),
    };
    let ee = unsafe { (*e).clone() };
    Box::into_raw(Box::new(ee.sort_by(by_vec, opts)))
}

#[no_mangle]
pub extern "C" fn expr_unique(e: *const Expr, maintain_order: u8) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        Ok(if maintain_order != 0 {
            e.unique_stable()
        } else {
            e.unique()
        })
    })
}

/// rank with `method` (0 average, 1 min, 2 max, 3 dense, 4 ordinal),
/// `descending`, and an optional `seed`.
#[no_mangle]
pub extern "C" fn expr_rank(
    e: *const Expr,
    method: u8,
    descending: u8,
    has_seed: u8,
    seed: u64,
) -> *mut Expr {
    if e.is_null() {
        return ptr::null_mut();
    }
    let m = match method {
        1 => RankMethod::Min,
        2 => RankMethod::Max,
        3 => RankMethod::Dense,
        4 => RankMethod::Ordinal,
        _ => RankMethod::Average,
    };
    let ee = unsafe { (*e).clone() };
    let opts = RankOptions {
        method: m,
        descending: descending != 0,
    };
    let s = if has_seed != 0 { Some(seed) } else { None };
    Box::into_raw(Box::new(ee.rank(opts, s)))
}

fn row_count(has_len: u8, len: usize) -> Option<usize> {
    let max = usize::try_from(i64::MAX).unwrap_or(usize::MAX);
    (has_len != 0).then(|| len.min(max))
}

#[no_mangle]
pub extern "C" fn expr_head(
    e: *const Expr,
    has_len: u8,
    len: usize,
) -> *mut Expr {
    if e.is_null() {
        return ptr::null_mut();
    }
    let ee = unsafe { (*e).clone() };
    Box::into_raw(Box::new(ee.head(row_count(has_len, len))))
}

#[no_mangle]
pub extern "C" fn expr_tail(
    e: *const Expr,
    has_len: u8,
    len: usize,
) -> *mut Expr {
    if e.is_null() {
        return ptr::null_mut();
    }
    let ee = unsafe { (*e).clone() };
    Box::into_raw(Box::new(ee.tail(row_count(has_len, len))))
}

#[no_mangle]
pub extern "C" fn expr_slice_v2(
    e: *const Expr,
    offset: i64,
    length: usize,
) -> *mut Expr {
    if e.is_null() {
        return ptr::null_mut();
    }
    let ee = unsafe { (*e).clone() };
    let start = offset.max(-i64::MAX);
    let skipped = usize::try_from(start.abs_diff(offset)).unwrap_or(usize::MAX);
    let rows =
        u64::try_from(length.saturating_sub(skipped)).unwrap_or(u64::MAX);
    Box::into_raw(Box::new(ee.slice(lit(start), lit(rows))))
}

#[no_mangle]
pub extern "C" fn expr_forward_fill(
    e: *const Expr,
    has_limit: u8,
    limit: u32,
) -> *mut Expr {
    if e.is_null() {
        return ptr::null_mut();
    }
    let ee = unsafe { (*e).clone() };
    let lim = if has_limit != 0 { Some(limit) } else { None };
    Box::into_raw(Box::new(
        ee.fill_null_with_strategy(FillNullStrategy::Forward(lim)),
    ))
}

#[no_mangle]
pub extern "C" fn expr_backward_fill(
    e: *const Expr,
    has_limit: u8,
    limit: u32,
) -> *mut Expr {
    if e.is_null() {
        return ptr::null_mut();
    }
    let ee = unsafe { (*e).clone() };
    let lim = if has_limit != 0 { Some(limit) } else { None };
    Box::into_raw(Box::new(
        ee.fill_null_with_strategy(FillNullStrategy::Backward(lim)),
    ))
}

#[no_mangle]
pub extern "C" fn expr_over(
    e: *const Expr,
    partition_ptrs: *const *const Expr,
    n: usize,
) -> *mut Expr {
    if e.is_null() {
        return ptr::null_mut();
    }
    let parts = match unsafe { collect_exprs(partition_ptrs, n) } {
        Some(v) => v,
        None => return ptr::null_mut(),
    };
    let inner = unsafe { (*e).clone() };
    match inner.over(parts) {
        Ok(out) => Box::into_raw(Box::new(out)),
        Err(_) => ptr::null_mut(),
    }
}

/// `e` over the groups of `partitions`, or the whole frame if there are
/// none, each group in `order_by`'s order if there is any. `mapping` is
/// `group-to-rows`, `explode` or `join`.
#[allow(clippy::too_many_arguments)]
#[no_mangle]
pub extern "C" fn expr_over_with_options(
    e: *const Expr,
    partitions: *const *const Expr,
    n_partitions: usize,
    order_by: *const *const Expr,
    n_order_by: usize,
    descending: u8,
    nulls_last: u8,
    mapping: StrArg,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let partitions = unsafe { exprs_arg(partitions, n_partitions) }?;
        let order_by = unsafe { exprs_arg(order_by, n_order_by) }?;
        let options = SortOptions::default()
            .with_order_descending(descending != 0)
            .with_nulls_last(nulls_last != 0);
        let mapping = match unsafe { name_arg(mapping, "the mapping") }? {
            "group-to-rows" => WindowMapping::GroupsToRows,
            "explode" => WindowMapping::Explode,
            "join" => WindowMapping::Join,
            other => polars_bail!(ComputeError: "no window mapping {}", other),
        };
        e.clone().over_with_options(
            (!partitions.is_empty()).then_some(partitions),
            (!order_by.is_empty()).then_some((order_by, options)),
            mapping,
        )
    })
}

#[no_mangle]
pub extern "C" fn expr_sort_with_options(
    e: *const Expr,
    descending: u8,
    nulls_last: u8,
) -> *mut Expr {
    if e.is_null() {
        return ptr::null_mut();
    }
    let inner = unsafe { (*e).clone() };
    let opts = SortOptions::default()
        .with_order_descending(descending != 0)
        .with_nulls_last(nulls_last != 0);
    Box::into_raw(Box::new(inner.sort(opts)))
}

/// The `k` largest values.
#[no_mangle]
pub extern "C" fn expr_top_k(e: *const Expr, k: *const Expr) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        Ok(e.top_k(unsafe { deref_arg(k, "k") }?.clone()))
    })
}

/// The `k` smallest values.
#[no_mangle]
pub extern "C" fn expr_bottom_k(e: *const Expr, k: *const Expr) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        Ok(e.bottom_k(unsafe { deref_arg(k, "k") }?.clone()))
    })
}

/// The row indices that would sort the values.
#[no_mangle]
pub extern "C" fn expr_arg_sort(
    e: *const Expr,
    descending: u8,
    nulls_last: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        Ok(e.arg_sort(descending != 0, nulls_last != 0))
    })
}

#[no_mangle]
pub extern "C" fn expr_explode(
    e: *const Expr,
    empty_as_null: u8,
    keep_nulls: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone()
            .explode(explode_options(empty_as_null, keep_nulls)))
    })
}

#[no_mangle]
pub extern "C" fn expr_implode(
    e: *const Expr,
    maintain_order: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().implode(maintain_order != 0))
    })
}

#[no_mangle]
pub extern "C" fn expr_value_counts(
    e: *const Expr,
    sort: u8,
    parallel: u8,
    name: StrArg,
    normalize: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let name = unsafe { name_arg(name, "the name") }?;
        Ok(e.clone().value_counts(
            sort != 0,
            parallel != 0,
            name,
            normalize != 0,
        ))
    })
}

#[no_mangle]
pub extern "C" fn expr_rle(e: *const Expr) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().rle())
    })
}

#[no_mangle]
pub extern "C" fn expr_rle_id(e: *const Expr) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().rle_id())
    })
}

#[no_mangle]
pub extern "C" fn expr_as_struct(
    exprs: *const *const Expr,
    n: usize,
) -> *mut Expr {
    boxed_result(|| {
        let exprs = unsafe { exprs_arg(exprs, n) }?;
        polars_ensure!(
            !exprs.is_empty(),
            ComputeError: "as_struct needs at least one expression"
        );
        Ok(as_struct(exprs))
    })
}

#[no_mangle]
pub extern "C" fn expr_concat_list(
    exprs: *const *const Expr,
    n: usize,
) -> *mut Expr {
    boxed_result(|| concat_list(unsafe { exprs_arg(exprs, n) }?))
}

// LazyGroupBy::agg consumes self and LazyGroupBy is not Clone, which
// breaks the Racket allocator/deallocator round-tripping pattern.  Fold
// group_by + agg into a single FFI call so the intermediate state never
// crosses the boundary.
