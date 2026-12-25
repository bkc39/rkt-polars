use crate::prelude::*;
use crate::{boxed_result, deref_arg, dtype_text_arg, StrArg};

/// The values equal to one in `old` as the one beside it in `new`, in the
/// column's own dtype; the rest stay.
#[no_mangle]
pub extern "C" fn expr_replace(
    e: *const Expr,
    old: *const Expr,
    new: *const Expr,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let old = unsafe { deref_arg(old, "old") }?;
        let new = unsafe { deref_arg(new, "new") }?;
        Ok(e.clone().replace(old.clone(), new.clone()))
    })
}

/// As `expr_replace`, but every value must be in `old` unless `default` is
/// not NULL, and the result has the dtype `return_dtype` spells, or that of
/// the new values when it is NULL.
#[no_mangle]
pub extern "C" fn expr_replace_strict(
    e: *const Expr,
    old: *const Expr,
    new: *const Expr,
    default: *const Expr,
    return_dtype: StrArg,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let old = unsafe { deref_arg(old, "old") }?;
        let new = unsafe { deref_arg(new, "new") }?;
        let default = unsafe { default.as_ref() };
        let return_dtype = if return_dtype.is_null() {
            None
        } else {
            Some(dtype_text_arg(return_dtype)?)
        };
        Ok(e.clone().replace_strict(
            old.clone(),
            new.clone(),
            default.cloned(),
            return_dtype,
        ))
    })
}
