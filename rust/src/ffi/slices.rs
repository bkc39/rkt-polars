use crate::prelude::*;

use super::strings::{str_list_arg, StrListArg};

/// The `len` elements at `data`; `data` may be NULL only when `len` is 0.
///
/// # Safety
/// A non-NULL `data` points to `len` initialised elements that outlive `'a`.
pub(crate) unsafe fn slice_or_empty<'a, T>(
    data: *const T,
    len: usize,
) -> Option<&'a [T]> {
    match (len, data.is_null()) {
        (0, _) => Some(&[]),
        (_, true) => None,
        (_, false) => Some(std::slice::from_raw_parts(data, len)),
    }
}

pub(crate) unsafe fn collect_exprs(
    ptrs: *const *const Expr,
    n: usize,
) -> Option<Vec<Expr>> {
    let slice = slice_or_empty(ptrs, n)?;
    let mut out = Vec::with_capacity(n);
    for &p in slice {
        if p.is_null() {
            return None;
        }
        out.push((*p).clone());
    }
    Some(out)
}

/// The expressions at `ptrs`, cloned; a NULL one is an error.
///
/// # Safety
/// A non-NULL `ptrs` points to `n` pointers, each NULL or to a live `Expr`.
pub(crate) unsafe fn exprs_arg(
    ptrs: *const *const Expr,
    n: usize,
) -> PolarsResult<Vec<Expr>> {
    unsafe { collect_exprs(ptrs, n) }
        .ok_or_else(|| polars_err!(ComputeError: "an expression is null"))
}

/// The union of `selectors`, as deep as the logarithm of their number:
/// Polars resolves a union by recursion.
fn union_of(selectors: &[Selector]) -> Selector {
    match selectors {
        [] => Selector::Empty,
        [selector] => selector.clone(),
        _ => {
            let (left, right) = selectors.split_at(selectors.len() / 2);
            union_of(left) | union_of(right)
        }
    }
}

/// `e` as a selector, where a plain column selects itself; an expression
/// that computes anything is an error.
pub(crate) fn to_selector(e: &Expr) -> PolarsResult<Selector> {
    e.clone().into_selector().ok_or_else(
        || polars_err!(InvalidOperation: "expr `{}` is not a selector", e),
    )
}

/// The union of the selectors at `columns`, where a plain column selects
/// itself; an expression that computes anything is an error.
///
/// # Safety
/// As for `exprs_arg`.
pub(crate) unsafe fn selector_arg(
    columns: *const *const Expr,
    n: usize,
) -> PolarsResult<Selector> {
    let selectors = unsafe { exprs_arg(columns, n) }?
        .iter()
        .map(to_selector)
        .collect::<PolarsResult<Vec<Selector>>>()?;
    Ok(union_of(&selectors))
}

pub(crate) fn explode_options(
    empty_as_null: u8,
    keep_nulls: u8,
) -> ExplodeOptions {
    ExplodeOptions {
        empty_as_null: empty_as_null != 0,
        keep_nulls: keep_nulls != 0,
    }
}

unsafe fn collect_flags(
    ptr: *const u8,
    n: usize,
    what: &'static str,
) -> Result<Vec<bool>, &'static str> {
    if ptr.is_null() {
        return Err(what);
    }
    Ok(std::slice::from_raw_parts(ptr, n)
        .iter()
        .map(|&b| b != 0)
        .collect())
}

/// Zero keys is an error: polars reads the first key's flags unchecked.
pub(crate) unsafe fn sort_multiple_options(
    descending: *const u8,
    nulls_last: *const u8,
    n: usize,
    maintain_order: u8,
) -> Result<SortMultipleOptions, &'static str> {
    if n == 0 {
        return Err("sort needs at least one key");
    }
    let descending = collect_flags(descending, n, "descending flags are null")?;
    let nulls_last = collect_flags(nulls_last, n, "nulls-last flags are null")?;
    Ok(SortMultipleOptions::new()
        .with_order_descending_multi(descending)
        .with_nulls_last_multi(nulls_last)
        .with_maintain_order(maintain_order != 0))
}

/// The keys of a sort by name, checked against the flags' count, and its
/// options.
///
/// # Safety
/// As for `str_list_arg`; `descending` and `nulls_last` point to `n` flags.
pub(crate) unsafe fn named_sort<'a>(
    by: StrListArg,
    descending: *const u8,
    nulls_last: *const u8,
    n: usize,
    maintain_order: u8,
) -> PolarsResult<(Vec<&'a str>, SortMultipleOptions)> {
    let opts = sort_multiple_options(descending, nulls_last, n, maintain_order)
        .map_err(|cause| polars_err!(ComputeError: "{}", cause))?;
    let names = str_list_arg(by)?;
    polars_ensure!(
        names.len() == n,
        ComputeError: "{} sort keys but {} flags", names.len(), n
    );
    Ok((names, opts))
}
