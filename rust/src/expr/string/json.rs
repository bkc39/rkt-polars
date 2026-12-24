use crate::prelude::*;
use crate::{boxed_result, deref_arg, dtype_text_arg, StrArg};

/// `dtype` with each Array as the List it is decoded from: polars' JSON
/// reader has no Array.
fn arrays_as_lists(dtype: &DataType) -> DataType {
    match dtype {
        DataType::Array(inner, _) | DataType::List(inner) => {
            DataType::List(Box::new(arrays_as_lists(inner)))
        }
        DataType::Struct(fields) => DataType::Struct(
            fields
                .iter()
                .map(|f| {
                    Field::new(f.name().clone(), arrays_as_lists(f.dtype()))
                })
                .collect(),
        ),
        leaf => leaf.clone(),
    }
}

#[no_mangle]
pub extern "C" fn expr_str_json_decode(
    e: *const Expr,
    dtype: StrArg,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?.clone();
        let dtype = dtype_text_arg(dtype)?;
        let lists = arrays_as_lists(&dtype);
        let decoded = e.str().json_decode(lists.clone());
        Ok(if lists == dtype {
            decoded
        } else {
            decoded.strict_cast(dtype)
        })
    })
}
