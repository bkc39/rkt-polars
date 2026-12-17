use crate::prelude::*;
use crate::{
    boxed_result, clear_last_error, deref_arg, explode_options, guard_panic,
    record, set_last_error,
};

#[no_mangle]
pub extern "C" fn series_head(s_ptr: *mut Series, n: usize) -> *mut Series {
    boxed_result(|| {
        let s = unsafe { deref_arg(s_ptr, "series") }?;
        Ok(s.head(Some(n)))
    })
}

#[no_mangle]
pub extern "C" fn series_tail(s_ptr: *mut Series, n: usize) -> *mut Series {
    boxed_result(|| {
        let s = unsafe { deref_arg(s_ptr, "series") }?;
        Ok(s.tail(Some(n)))
    })
}

#[no_mangle]
pub extern "C" fn series_slice(
    s_ptr: *mut Series,
    offset: i64,
    length: usize,
) -> *mut Series {
    boxed_result(|| {
        let s = unsafe { deref_arg(s_ptr, "series") }?;
        Ok(s.slice(offset, length))
    })
}

#[no_mangle]
pub extern "C" fn series_reverse(s_ptr: *mut Series) -> *mut Series {
    boxed_result(|| {
        let s = unsafe { deref_arg(s_ptr, "series") }?;
        Ok(s.reverse())
    })
}

#[no_mangle]
pub extern "C" fn series_drop_nulls(s_ptr: *mut Series) -> *mut Series {
    boxed_result(|| {
        let s = unsafe { deref_arg(s_ptr, "series") }?;
        Ok(s.drop_nulls())
    })
}

#[no_mangle]
pub extern "C" fn series_unique(s_ptr: *mut Series) -> *mut Series {
    boxed_result(|| {
        let s = unsafe { deref_arg(s_ptr, "series") }?;
        s.unique()
    })
}

#[no_mangle]
pub extern "C" fn series_sort_with_options(
    s_ptr: *mut Series,
    descending: u8,
    nulls_last: u8,
) -> *mut Series {
    clear_last_error();
    if s_ptr.is_null() {
        set_last_error("series is null");
        return ptr::null_mut();
    }
    let s = unsafe { &*s_ptr };
    let opts = SortOptions::default()
        .with_order_descending(descending != 0)
        .with_nulls_last(nulls_last != 0);
    guard_panic(|| record(s.sort_with(opts)))
        .map_or(ptr::null_mut(), |out| Box::into_raw(Box::new(out)))
}

/// The cells of a List or Array series, one per row; any other series is
/// unchanged.
///
/// # Safety
/// `s` is NULL or a live series.
#[no_mangle]
pub unsafe extern "C" fn series_explode(
    s: *const Series,
    empty_as_null: u8,
    keep_nulls: u8,
) -> *mut Series {
    boxed_result(|| {
        let s = unsafe { deref_arg(s, "series") }?;
        s.explode(explode_options(empty_as_null, keep_nulls))
    })
}

/// A one-row List series of every value of `s`, in order.
///
/// # Safety
/// `s` is NULL or a live series.
#[no_mangle]
pub unsafe extern "C" fn series_implode(s: *const Series) -> *mut Series {
    boxed_result(|| {
        let s = unsafe { deref_arg(s, "series") }?;
        Ok(s.implode()?.into_series())
    })
}
