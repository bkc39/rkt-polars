use crate::prelude::*;
use crate::{boxed_result, deref_arg, str_list_arg, StrListArg};

fn of_lists(e: *const Expr, build: fn(ListNameSpace) -> Expr) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(build(e.clone().list()))
    })
}

#[no_mangle]
pub extern "C" fn expr_element() -> *mut Expr {
    boxed_result(|| Ok(element()))
}

#[no_mangle]
pub extern "C" fn expr_list_eval(
    e: *const Expr,
    evaluation: *const Expr,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let evaluation = unsafe { deref_arg(evaluation, "evaluation") }?;
        Ok(e.clone().list().eval(evaluation.clone()))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_agg(
    e: *const Expr,
    evaluation: *const Expr,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let evaluation = unsafe { deref_arg(evaluation, "evaluation") }?;
        Ok(e.clone().list().agg(evaluation.clone()))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_len(e: *const Expr) -> *mut Expr {
    of_lists(e, ListNameSpace::len)
}

#[no_mangle]
pub extern "C" fn expr_list_sum(e: *const Expr) -> *mut Expr {
    of_lists(e, ListNameSpace::sum)
}

#[no_mangle]
pub extern "C" fn expr_list_mean(e: *const Expr) -> *mut Expr {
    of_lists(e, ListNameSpace::mean)
}

#[no_mangle]
pub extern "C" fn expr_list_min(e: *const Expr) -> *mut Expr {
    of_lists(e, ListNameSpace::min)
}

#[no_mangle]
pub extern "C" fn expr_list_max(e: *const Expr) -> *mut Expr {
    of_lists(e, ListNameSpace::max)
}

#[no_mangle]
pub extern "C" fn expr_list_get(
    e: *const Expr,
    index: *const Expr,
    null_on_oob: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let index = unsafe { deref_arg(index, "index") }?;
        Ok(e.clone().list().get(index.clone(), null_on_oob != 0))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_slice(
    e: *const Expr,
    offset: *const Expr,
    length: *const Expr,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let offset = unsafe { deref_arg(offset, "offset") }?;
        let length = unsafe { deref_arg(length, "length") }?;
        Ok(e.clone().list().slice(offset.clone(), length.clone()))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_tail(e: *const Expr, n: *const Expr) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let n = unsafe { deref_arg(n, "n") }?;
        Ok(e.clone().list().tail(n.clone()))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_contains(
    e: *const Expr,
    item: *const Expr,
    nulls_equal: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let item = unsafe { deref_arg(item, "item") }?;
        Ok(e.clone().list().contains(item.clone(), nulls_equal != 0))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_sort(
    e: *const Expr,
    descending: u8,
    nulls_last: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let options = SortOptions::default()
            .with_order_descending(descending != 0)
            .with_nulls_last(nulls_last != 0);
        Ok(e.clone().list().sort(options))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_join(
    e: *const Expr,
    separator: *const Expr,
    ignore_nulls: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let separator = unsafe { deref_arg(separator, "separator") }?;
        Ok(e.clone().list().join(separator.clone(), ignore_nulls != 0))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_to_array(
    e: *const Expr,
    width: usize,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().list().to_array(width))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_to_struct(
    e: *const Expr,
    names: StrListArg,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let names = unsafe { str_list_arg(names) }?;
        Ok(e.clone()
            .list()
            .to_struct(names.into_iter().map(PlSmallStr::from).collect()))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_median(e: *const Expr) -> *mut Expr {
    of_lists(e, ListNameSpace::median)
}

#[no_mangle]
pub extern "C" fn expr_list_arg_min(e: *const Expr) -> *mut Expr {
    of_lists(e, ListNameSpace::arg_min)
}

#[no_mangle]
pub extern "C" fn expr_list_arg_max(e: *const Expr) -> *mut Expr {
    of_lists(e, ListNameSpace::arg_max)
}

#[no_mangle]
pub extern "C" fn expr_list_std(e: *const Expr, ddof: u8) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().list().std(ddof))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_var(e: *const Expr, ddof: u8) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().list().var(ddof))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_shift(e: *const Expr, n: *const Expr) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let n = unsafe { deref_arg(n, "n") }?;
        Ok(e.clone().list().shift(n.clone()))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_diff(
    e: *const Expr,
    n: i64,
    null_behavior: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let null_behavior = if null_behavior == 1 {
            polars::series::ops::NullBehavior::Drop
        } else {
            polars::series::ops::NullBehavior::Ignore
        };
        Ok(e.clone().list().diff(n, null_behavior))
    })
}

#[no_mangle]
pub extern "C" fn expr_list_item(e: *const Expr, allow_empty: u8) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().list().agg(element().item(allow_empty != 0)))
    })
}
