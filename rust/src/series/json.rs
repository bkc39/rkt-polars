use std::num::NonZeroUsize;

use crate::prelude::*;
use crate::{boxed_result, deref_arg, infer_schema_length};

#[no_mangle]
pub extern "C" fn series_str_json_decode(
    s_ptr: *const Series,
    has_rows: u8,
    rows: usize,
) -> *mut Series {
    boxed_result(|| {
        let s = unsafe { deref_arg(s_ptr, "series") }?;
        let rows = infer_schema_length(has_rows != 0, rows)?;
        let decoded =
            s.str()?.json_decode(None, rows.map(NonZeroUsize::get))?;
        Ok(decoded.with_name(s.name().clone()))
    })
}
