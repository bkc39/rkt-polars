use crate::prelude::*;
use crate::{boxed_result, deref_arg, dtype_text_arg, StrArg};

#[no_mangle]
pub extern "C" fn expr_str_json_decode(
    e: *const Expr,
    dtype: StrArg,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        let dtype = dtype_text_arg(dtype)?;
        Ok(e.str().json_decode(dtype))
    })
}
