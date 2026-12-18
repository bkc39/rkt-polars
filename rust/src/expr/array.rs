use crate::prelude::*;
use crate::{boxed_result, deref_arg};

fn of_arrays(e: *const Expr, build: fn(ArrayNameSpace) -> Expr) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(build(e.clone().arr()))
    })
}

#[no_mangle]
pub extern "C" fn expr_arr_len(e: *const Expr) -> *mut Expr {
    of_arrays(e, ArrayNameSpace::len)
}

#[no_mangle]
pub extern "C" fn expr_arr_sum(e: *const Expr) -> *mut Expr {
    of_arrays(e, ArrayNameSpace::sum)
}

#[no_mangle]
pub extern "C" fn expr_arr_mean(e: *const Expr) -> *mut Expr {
    of_arrays(e, ArrayNameSpace::mean)
}

#[no_mangle]
pub extern "C" fn expr_arr_min(e: *const Expr) -> *mut Expr {
    of_arrays(e, ArrayNameSpace::min)
}

#[no_mangle]
pub extern "C" fn expr_arr_max(e: *const Expr) -> *mut Expr {
    of_arrays(e, ArrayNameSpace::max)
}

#[no_mangle]
pub extern "C" fn expr_arr_to_list(e: *const Expr) -> *mut Expr {
    of_arrays(e, ArrayNameSpace::to_list)
}

#[no_mangle]
pub extern "C" fn expr_arr_get(
    e: *const Expr,
    index: *const Expr,
    null_on_oob: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let index = unsafe { deref_arg(index, "index") }?;
        Ok(e.clone().arr().get(index.clone(), null_on_oob != 0))
    })
}

#[no_mangle]
pub extern "C" fn expr_arr_slice(
    e: *const Expr,
    offset: *const Expr,
    length: *const Expr,
    as_array: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let offset = unsafe { deref_arg(offset, "offset") }?;
        let length = unsafe { deref_arg(length, "length") }?;
        e.clone()
            .arr()
            .slice(offset.clone(), length.clone(), as_array != 0)
    })
}

#[no_mangle]
pub extern "C" fn expr_arr_tail(
    e: *const Expr,
    n: *const Expr,
    as_array: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let n = unsafe { deref_arg(n, "n") }?;
        e.clone().arr().tail(n.clone(), as_array != 0)
    })
}

#[no_mangle]
pub extern "C" fn expr_arr_contains(
    e: *const Expr,
    item: *const Expr,
    nulls_equal: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let item = unsafe { deref_arg(item, "item") }?;
        Ok(e.clone().arr().contains(item.clone(), nulls_equal != 0))
    })
}

#[no_mangle]
pub extern "C" fn expr_arr_sort(
    e: *const Expr,
    descending: u8,
    nulls_last: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let options = SortOptions::default()
            .with_order_descending(descending != 0)
            .with_nulls_last(nulls_last != 0);
        Ok(e.clone().arr().sort(options))
    })
}

#[no_mangle]
pub extern "C" fn expr_arr_join(
    e: *const Expr,
    separator: *const Expr,
    ignore_nulls: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let separator = unsafe { deref_arg(separator, "separator") }?;
        Ok(e.clone().arr().join(separator.clone(), ignore_nulls != 0))
    })
}

#[no_mangle]
pub extern "C" fn expr_arr_eval(
    e: *const Expr,
    evaluation: *const Expr,
    as_list: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let evaluation = unsafe { deref_arg(evaluation, "evaluation") }?;
        Ok(e.clone().arr().eval(evaluation.clone(), as_list != 0))
    })
}

#[no_mangle]
pub extern "C" fn expr_arr_agg(
    e: *const Expr,
    evaluation: *const Expr,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let evaluation = unsafe { deref_arg(evaluation, "evaluation") }?;
        Ok(e.clone().arr().agg(evaluation.clone()))
    })
}
