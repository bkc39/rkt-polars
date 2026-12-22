use crate::prelude::*;
use crate::{
    boxed_result, boxed_unguarded, clear_last_error, datetime_tz_dtype,
    deref_arg, guard_panic, name_arg, polars_dtype_from_compat, str_out,
    CompatDType, StrArg, StrOut,
};
use std::sync::atomic::{AtomicUsize, Ordering};

static DROPPED: AtomicUsize = AtomicUsize::new(0);

#[no_mangle]
pub extern "C" fn expr_drop_count() -> usize {
    DROPPED.load(Ordering::Relaxed)
}

#[no_mangle]
pub extern "C" fn expr_drop(e: *mut Expr) {
    if !e.is_null() {
        unsafe { drop(Box::from_raw(e)) };
        DROPPED.fetch_add(1, Ordering::Relaxed);
    }
}

#[no_mangle]
pub extern "C" fn expr_to_string_v2(e: *const Expr) -> StrOut {
    clear_last_error();
    if e.is_null() {
        return ptr::null_mut();
    }
    let e = unsafe { &*e };
    guard_panic(|| Some(format!("{}", e)))
        .map_or(ptr::null_mut(), |text| str_out(&text))
}

#[no_mangle]
pub extern "C" fn expr_col_v2(name: StrArg) -> *mut Expr {
    boxed_unguarded(|| Ok(col(unsafe { name_arg(name, "the column name") }?)))
}

#[no_mangle]
pub extern "C" fn expr_lit_i32(v: i32) -> *mut Expr {
    Box::into_raw(Box::new(lit(v)))
}

#[no_mangle]
pub extern "C" fn expr_lit_i64(v: i64) -> *mut Expr {
    Box::into_raw(Box::new(lit(v)))
}

#[no_mangle]
pub extern "C" fn expr_lit_u64(v: u64) -> *mut Expr {
    Box::into_raw(Box::new(lit(v)))
}

#[no_mangle]
pub extern "C" fn expr_lit_f64(v: f64) -> *mut Expr {
    Box::into_raw(Box::new(lit(v)))
}

#[no_mangle]
pub extern "C" fn expr_lit_bool(v: u8) -> *mut Expr {
    Box::into_raw(Box::new(lit(v != 0)))
}

#[no_mangle]
pub extern "C" fn expr_lit_str_v2(value: StrArg) -> *mut Expr {
    boxed_unguarded(|| Ok(lit(unsafe { name_arg(value, "the string") }?)))
}

/// Python's `pl.lit(None)`: a null literal of dtype Null.
#[no_mangle]
pub extern "C" fn expr_lit_null() -> *mut Expr {
    Box::into_raw(Box::new(lit(Null {})))
}

const NS_IN_DAY: i64 = 86_400_000_000_000;

fn temporal_literal(value: i64, dtype: &CompatDType) -> PolarsResult<Expr> {
    let scalar = match polars_dtype_from_compat(dtype) {
        Some(DataType::Date) => {
            Scalar::new_date(i32::try_from(value).map_err(|_| {
                polars_err!(
                    ComputeError: "{} days is outside the Date range", value
                )
            })?)
        }
        Some(DataType::Datetime(unit, None)) => {
            Scalar::new_datetime(value, unit, None)
        }
        Some(DataType::Duration(unit)) => Scalar::new_duration(value, unit),
        Some(DataType::Time) => {
            polars_ensure!(
                (0..NS_IN_DAY).contains(&value),
                ComputeError: "{} ns is outside the Time range", value
            );
            Scalar::new_time(value)
        }
        Some(dtype) => polars_bail!(
            ComputeError: "no temporal literal of dtype {}", dtype
        ),
        None => polars_bail!(ComputeError: "unknown dtype"),
    };
    Ok(lit(scalar))
}

/// A Date, naive Datetime, Duration or Time literal from its physical value
/// (days, or the dtype's unit since the epoch or midnight). NULL for any
/// other dtype, or a value outside the dtype's range.
#[no_mangle]
pub extern "C" fn expr_lit_temporal(
    value: i64,
    dtype: CompatDType,
) -> *mut Expr {
    temporal_literal(value, &dtype)
        .map_or(ptr::null_mut(), |e| Box::into_raw(Box::new(e)))
}

/// As `expr_lit_temporal`, recording why a value has no literal.
#[no_mangle]
pub extern "C" fn expr_lit_temporal_v2(
    value: i64,
    dtype: CompatDType,
) -> *mut Expr {
    boxed_result(|| temporal_literal(value, &dtype))
}

/// A zoned Datetime literal from its unit's count since the epoch, UTC.
#[no_mangle]
pub extern "C" fn expr_lit_datetime_tz(
    value: i64,
    unit: i32,
    tz: *const c_char,
) -> *mut Expr {
    clear_last_error();
    match datetime_tz_dtype(unit, tz) {
        Some(DataType::Datetime(unit, tz)) => {
            Box::into_raw(Box::new(lit(Scalar::new_datetime(value, unit, tz))))
        }
        _ => ptr::null_mut(),
    }
}

#[no_mangle]
pub extern "C" fn expr_alias_v2(e: *const Expr, name: StrArg) -> *mut Expr {
    boxed_unguarded(|| {
        let e = unsafe { deref_arg(e, "expression") }?;
        Ok(e.clone().alias(unsafe { name_arg(name, "the name") }?))
    })
}

expr_unop!(expr_name_keep, |e| e.name().keep());

/// Build a literal Expr from a Series (consumes nothing — clones the
/// Series). Useful as the right-hand side of `is_in`.
#[no_mangle]
pub extern "C" fn expr_lit_series(s: *const Series) -> *mut Expr {
    if s.is_null() {
        return ptr::null_mut();
    }
    let ss = unsafe { (*s).clone() };
    Box::into_raw(Box::new(lit(ss)))
}

/// A scalar literal of a one-row series' value, which broadcasts to the
/// frame's height as Python's `pl.lit` of a list or dict does; a literal
/// series does not.
#[no_mangle]
pub extern "C" fn expr_lit_scalar(s: *const Series) -> *mut Expr {
    boxed_result(|| {
        let s = unsafe { deref_arg(s, "series") }?;
        polars_ensure!(
            s.len() == 1,
            ComputeError: "expr_lit_scalar takes a one-row series, got {} rows",
            s.len()
        );
        let value = s.get(0)?.into_static();
        Ok(lit(Scalar::new(s.dtype().clone(), value)))
    })
}
