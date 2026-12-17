use crate::prelude::*;
use crate::{boxed_result, deref_arg};

/// A Series literal on the right of `is_in` is the collection itself, so it
/// is imploded into one list value, as Python does with a list argument;
/// polars 0.55 reads a same-dtype right side as deprecated and warns.
fn as_collection(e: Expr) -> Expr {
    match e {
        Expr::Literal(v @ LiteralValue::Series(_)) => {
            match v.clone().implode() {
                Ok(list) => Expr::Literal(list),
                Err(_) => Expr::Literal(v),
            }
        }
        other => other,
    }
}

expr_binop!(expr_is_in, |a, b| a.is_in(as_collection(b), false));
expr_unop!(expr_is_unique, |e| e.is_unique());
expr_unop!(expr_is_duplicated, |e| e.is_duplicated());
expr_unop!(expr_is_first_distinct, |e| e.is_first_distinct());
expr_unop!(expr_is_last_distinct, |e| e.is_last_distinct());

#[no_mangle]
pub extern "C" fn expr_bool_any(e: *const Expr, ignore_nulls: u8) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().any(ignore_nulls != 0))
    })
}

#[no_mangle]
pub extern "C" fn expr_bool_all(e: *const Expr, ignore_nulls: u8) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().all(ignore_nulls != 0))
    })
}

/// `is_between` with a `closed` selector: 0 = both, 1 = left, 2 = right,
/// 3 = none (any other value treated as `both`).
#[no_mangle]
pub extern "C" fn expr_is_between(
    e: *const Expr,
    lower: *const Expr,
    upper: *const Expr,
    closed: u8,
) -> *mut Expr {
    if e.is_null() || lower.is_null() || upper.is_null() {
        return ptr::null_mut();
    }
    let ee = unsafe { (*e).clone() };
    let lo = unsafe { (*lower).clone() };
    let hi = unsafe { (*upper).clone() };
    let c = match closed {
        1 => ClosedInterval::Left,
        2 => ClosedInterval::Right,
        3 => ClosedInterval::None,
        _ => ClosedInterval::Both,
    };
    Box::into_raw(Box::new(ee.is_between(lo, hi, c)))
}
