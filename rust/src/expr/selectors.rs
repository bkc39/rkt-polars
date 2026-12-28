use crate::prelude::*;
use crate::*;
use std::sync::Arc;

/// `expr_exclude` subtracts the names from each selector in the expression;
/// an expression with no multi-column selector would drop them silently, so
/// it is refused.
fn is_multi_column(e: &Expr) -> bool {
    e.into_iter().any(|x| match x {
        Expr::Selector(Selector::ByIndex { indices, .. }) => indices.len() > 1,
        Expr::Selector(_) => true,
        _ => false,
    })
}

#[no_mangle]
pub extern "C" fn expr_all() -> *mut Expr {
    Box::into_raw(Box::new(all().as_expr()))
}

#[no_mangle]
pub extern "C" fn expr_multi_column(e: *const Expr) -> u8 {
    if e.is_null() {
        return 0;
    }
    is_multi_column(unsafe { &*e }) as u8
}

#[no_mangle]
pub extern "C" fn expr_exclude_v2(
    e: *const Expr,
    names: StrListArg,
) -> *mut Expr {
    boxed_unguarded(|| {
        let e = unsafe { deref_arg(e, "expression") }?;
        let names: Vec<PlSmallStr> = unsafe { str_list_arg(names) }?
            .into_iter()
            .map(PlSmallStr::from)
            .collect();
        polars_ensure!(!names.is_empty(), ComputeError: "exclude needs a name");
        polars_ensure!(
            is_multi_column(e),
            ComputeError: "exclude needs a multi-column expression"
        );
        Ok(e.clone().map_expr(|x| match x {
            Expr::Selector(s) => {
                Expr::Selector(s - by_name(names.clone(), false, true))
            }
            other => other,
        }))
    })
}

#[no_mangle]
pub extern "C" fn expr_dtype_col(target: CompatDType) -> *mut Expr {
    match polars_dtype_from_compat(&target) {
        Some(dt) => {
            Box::into_raw(Box::new(dtype_col(&dt).as_selector().as_expr()))
        }
        None => ptr::null_mut(),
    }
}

#[no_mangle]
pub extern "C" fn expr_dtype_col_enum_v2(categories: StrListArg) -> *mut Expr {
    clear_last_error();
    enum_dtype(categories).map_or(ptr::null_mut(), |dt| {
        Box::into_raw(Box::new(dtype_col(&dt).as_selector().as_expr()))
    })
}

#[no_mangle]
pub extern "C" fn expr_dtype_col_datetime_tz(
    unit: i32,
    tz: *const c_char,
) -> *mut Expr {
    clear_last_error();
    datetime_tz_dtype(unit, tz).map_or(ptr::null_mut(), |dt| {
        Box::into_raw(Box::new(dtype_col(&dt).as_selector().as_expr()))
    })
}

#[no_mangle]
pub extern "C" fn expr_dtype_col_text(target: StrArg) -> *mut Expr {
    boxed_unguarded(|| {
        let dtype = dtype_text_arg(target)?;
        Ok(dtype_col(&dtype).as_selector().as_expr())
    })
}

fn boxed_selector(f: impl FnOnce() -> PolarsResult<Selector>) -> *mut Expr {
    boxed_result(|| f().map(Selector::as_expr))
}

/// The columns named, in the order given; a name may be `*` or a pattern
/// written `^...$`, and a name the frame lacks is an error.
#[no_mangle]
pub extern "C" fn expr_cols(names: StrListArg) -> *mut Expr {
    boxed_selector(|| Ok(cols(unsafe { str_list_arg(names) }?)))
}

/// The columns of any of the dtypes, in the frame's order.
#[no_mangle]
pub extern "C" fn expr_dtype_cols(dtypes: StrListArg) -> *mut Expr {
    boxed_selector(|| {
        let dtypes = unsafe { str_list_arg(dtypes) }?
            .into_iter()
            .map(dtype_from_text)
            .collect::<PolarsResult<Vec<DataType>>>()?;
        Ok(dtype_cols(dtypes).as_selector())
    })
}

/// `e` with the columns `selector` picks taken out of each of its selectors.
#[no_mangle]
pub extern "C" fn expr_exclude_selector(
    e: *const Expr,
    selector: *const Expr,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expression") }?;
        let excluded =
            to_selector(unsafe { deref_arg(selector, "selector") }?)?;
        polars_ensure!(
            is_multi_column(e),
            ComputeError: "exclude needs a multi-column expression"
        );
        Ok(e.clone().map_expr(|x| match x {
            Expr::Selector(s) => Expr::Selector(s - excluded.clone()),
            other => other,
        }))
    })
}

/// The columns named, none of them read as a pattern.
#[no_mangle]
pub extern "C" fn selector_by_name(names: StrListArg, strict: u8) -> *mut Expr {
    boxed_selector(|| {
        Ok(by_name(unsafe { str_list_arg(names) }?, strict != 0, false))
    })
}

/// The columns at the positions, a negative one counted from the last.
#[no_mangle]
pub extern "C" fn selector_by_index(
    indices: *const i64,
    n: usize,
    strict: u8,
) -> *mut Expr {
    boxed_selector(|| {
        let indices = unsafe { slice_or_empty(indices, n) }
            .ok_or_else(|| polars_err!(ComputeError: "indices are null"))?;
        Ok(Selector::ByIndex {
            indices: indices.into(),
            strict: strict != 0,
        })
    })
}

#[no_mangle]
pub extern "C" fn selector_matches(pattern: StrArg) -> *mut Expr {
    boxed_selector(|| {
        let pattern = unsafe { name_arg(pattern, "the pattern") }?;
        Ok(Selector::Matches(pattern.into()))
    })
}

/// The columns of a named family of dtypes.
#[no_mangle]
pub extern "C" fn selector_dtype_family(family: StrArg) -> *mut Expr {
    boxed_selector(|| {
        use DataTypeSelector as D;
        Ok(match unsafe { name_arg(family, "the dtype family") }? {
            "integer" => D::Integer,
            "unsigned-integer" => D::UnsignedInteger,
            "signed-integer" => D::SignedInteger,
            "float" => D::Float,
            "numeric" => D::Numeric,
            "decimal" => D::Decimal,
            "temporal" => D::Temporal,
            "enum" => D::Enum,
            "categorical" => D::Categorical,
            "nested" => D::Nested,
            "struct" => D::Struct,
            "list" => D::List(None),
            "array" => D::Array(None, None),
            other => {
                polars_bail!(ComputeError: "no dtype family {}", other)
            }
        }
        .as_selector())
    })
}

/// The dtypes `selector` picks; `None` if it picks by name or position.
/// `Selector::to_dtype_selector` reads an intersection as an exclusive or.
fn dtype_selector(selector: &Selector) -> Option<DataTypeSelector> {
    use DataTypeSelector as D;
    let pair = |a: &Selector, b: &Selector| {
        Some((Arc::new(dtype_selector(a)?), Arc::new(dtype_selector(b)?)))
    };
    match selector {
        Selector::Union(a, b) => pair(a, b).map(|(a, b)| D::Union(a, b)),
        Selector::Difference(a, b) => {
            pair(a, b).map(|(a, b)| D::Difference(a, b))
        }
        Selector::ExclusiveOr(a, b) => {
            pair(a, b).map(|(a, b)| D::ExclusiveOr(a, b))
        }
        Selector::Intersect(a, b) => {
            pair(a, b).map(|(a, b)| D::Intersect(a, b))
        }
        Selector::ByDType(dtypes) => Some(dtypes.clone()),
        Selector::Wildcard => Some(D::Wildcard),
        Selector::Empty => Some(D::Empty),
        Selector::ByName { .. }
        | Selector::ByIndex { .. }
        | Selector::Matches(_) => None,
    }
}

/// The dtypes the selector at `selector` picks, `None` for NULL; one that
/// picks by name or position is an error.
fn inner_dtypes(
    selector: *const Expr,
) -> PolarsResult<Option<Arc<DataTypeSelector>>> {
    let Some(e) = (unsafe { selector.as_ref() }) else {
        return Ok(None);
    };
    let dtypes = dtype_selector(&to_selector(e)?).ok_or_else(
        || polars_err!(InvalidOperation: "`{}` does not select by dtype", e),
    )?;
    Ok(Some(Arc::new(dtypes)))
}

/// The list columns, only those whose elements `inner` picks unless NULL.
#[no_mangle]
pub extern "C" fn selector_list(inner: *const Expr) -> *mut Expr {
    boxed_selector(|| {
        Ok(DataTypeSelector::List(inner_dtypes(inner)?).as_selector())
    })
}

/// As `selector_list` for the array columns, only those `width` wide unless
/// it is negative.
#[no_mangle]
pub extern "C" fn selector_array(inner: *const Expr, width: i64) -> *mut Expr {
    boxed_selector(|| {
        let width = usize::try_from(width).ok();
        Ok(DataTypeSelector::Array(inner_dtypes(inner)?, width).as_selector())
    })
}

/// Bit 0 is nanoseconds, bit 1 microseconds, bit 2 milliseconds.
fn time_units(bits: u8) -> PolarsResult<TimeUnitSet> {
    TimeUnitSet::from_bits(bits)
        .ok_or_else(|| polars_err!(ComputeError: "no time units {}", bits))
}

/// The datetime columns in one of `units` that have no zone, if `unset`, or
/// have one: any zone if `any_zone`, else one of `zones`.
#[no_mangle]
pub extern "C" fn selector_datetime(
    units: u8,
    zones: StrListArg,
    any_zone: u8,
    unset: u8,
) -> *mut Expr {
    boxed_selector(|| {
        let zones: Arc<[TimeZone]> = unsafe { str_list_arg(zones) }?
            .into_iter()
            .map(time_zone_from_name)
            .collect::<PolarsResult<Vec<TimeZone>>>()?
            .into();
        let zones = match (unset != 0, any_zone != 0) {
            (true, true) => TimeZoneSet::Any,
            (false, true) => TimeZoneSet::AnySet,
            (true, false) if zones.is_empty() => TimeZoneSet::Unset,
            (true, false) => TimeZoneSet::UnsetOrAnyOf(zones),
            (false, false) => TimeZoneSet::AnyOf(zones),
        };
        Ok(DataTypeSelector::Datetime(time_units(units)?, zones).as_selector())
    })
}

#[no_mangle]
pub extern "C" fn selector_duration(units: u8) -> *mut Expr {
    boxed_selector(|| {
        Ok(DataTypeSelector::Duration(time_units(units)?).as_selector())
    })
}

/// `a` with `b` by the set operation `op`, where a plain column selects
/// itself.
#[no_mangle]
pub extern "C" fn selector_combine(
    op: StrArg,
    a: *const Expr,
    b: *const Expr,
) -> *mut Expr {
    boxed_selector(|| {
        let a = to_selector(unsafe { deref_arg(a, "selector") }?)?;
        let b = to_selector(unsafe { deref_arg(b, "selector") }?)?;
        Ok(match unsafe { name_arg(op, "the set operation") }? {
            "union" => a | b,
            "intersection" => a & b,
            "difference" => a - b,
            "symmetric-difference" => a ^ b,
            other => polars_bail!(ComputeError: "no set operation {}", other),
        })
    })
}
