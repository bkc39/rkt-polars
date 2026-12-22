use crate::prelude::*;
use crate::{boxed_result, deref_arg};

#[no_mangle]
pub extern "C" fn expr_str_split(
    e: *const Expr,
    by: *const Expr,
    inclusive: u8,
    literal: u8,
    strict: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone().str();
        let by = unsafe { deref_arg(by, "by") }?.clone();
        Ok(match (literal != 0, inclusive != 0) {
            (true, false) => e.split(by),
            (true, true) => e.split_inclusive(by),
            (false, false) => e.split_regex(by, strict != 0),
            (false, true) => e.split_regex_inclusive(by, strict != 0),
        })
    })
}

#[no_mangle]
pub extern "C" fn expr_str_split_exact(
    e: *const Expr,
    by: *const Expr,
    n: usize,
    inclusive: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone().str();
        let by = unsafe { deref_arg(by, "by") }?.clone();
        Ok(if inclusive != 0 {
            e.split_exact_inclusive(by, n)
        } else {
            e.split_exact(by, n)
        })
    })
}

#[no_mangle]
pub extern "C" fn expr_str_splitn(
    e: *const Expr,
    by: *const Expr,
    n: usize,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone().str();
        let by = unsafe { deref_arg(by, "by") }?.clone();
        Ok(e.splitn(by, n))
    })
}
