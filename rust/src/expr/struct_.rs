use crate::prelude::*;
use crate::{boxed_result, deref_arg, str_list_arg, StrListArg};

#[no_mangle]
pub extern "C" fn expr_struct_field(
    e: *const Expr,
    names: StrListArg,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let names = unsafe { str_list_arg(names) }?;
        match names.as_slice() {
            [] => polars_bail!(ComputeError: "struct.field needs a name"),
            [name] => Ok(e.clone().struct_().field_by_name(name)),
            many => {
                Ok(e.clone().struct_().field_by_names(many.iter().copied()))
            }
        }
    })
}

#[no_mangle]
pub extern "C" fn expr_struct_field_by_index(
    e: *const Expr,
    index: i64,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().struct_().field_by_index(index))
    })
}

#[no_mangle]
pub extern "C" fn expr_struct_rename_fields(
    e: *const Expr,
    names: StrListArg,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let names = unsafe { str_list_arg(names) }?;
        Ok(e.clone().struct_().rename_fields(names))
    })
}

#[no_mangle]
pub extern "C" fn expr_struct_json_encode(e: *const Expr) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().struct_().json_encode())
    })
}
