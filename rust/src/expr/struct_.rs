use crate::prelude::*;
use crate::{
    boxed_result, deref_arg, exprs_arg, name_arg, str_list_arg, StrArg,
    StrListArg,
};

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

/// Python's `pl.field`: a field of the struct `with_fields` is editing.
#[no_mangle]
pub extern "C" fn expr_field(names: StrListArg) -> *mut Expr {
    boxed_result(|| {
        let names = unsafe { str_list_arg(names) }?;
        polars_ensure!(!names.is_empty(), ComputeError: "field needs a name");
        Ok(Expr::Field(
            names.into_iter().map(PlSmallStr::from).collect(),
        ))
    })
}

#[no_mangle]
pub extern "C" fn expr_struct_with_fields(
    e: *const Expr,
    fields: *const *const Expr,
    n: usize,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let fields = unsafe { exprs_arg(fields, n) }?;
        Ok(e.clone().struct_().with_fields(fields))
    })
}

#[no_mangle]
pub extern "C" fn expr_name_prefix_fields(
    e: *const Expr,
    prefix: StrArg,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let prefix = unsafe { name_arg(prefix, "the prefix") }?;
        Ok(e.clone().name().prefix_fields(prefix))
    })
}

#[no_mangle]
pub extern "C" fn expr_name_suffix_fields(
    e: *const Expr,
    suffix: StrArg,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let suffix = unsafe { name_arg(suffix, "the suffix") }?;
        Ok(e.clone().name().suffix_fields(suffix))
    })
}
