use super::test_util;
use super::*;

mod aggregation;
mod array;
mod core;
mod cut;
mod division;
mod horizontal;
mod list;
mod meta;
mod name;
mod nested;
mod null_nan;
mod over;
mod range;
mod replace;
mod rolling;
mod selectors;
mod sort;
mod string_split;
mod struct_results;
mod structs;
mod temporal;

fn column(name: &str) -> *mut Expr {
    let n = test_util::str_block(name);
    let e = expr_col_v2(n.as_ptr());
    assert!(!e.is_null(), "expr_col returned null for {:?}", name);
    e
}

fn aliased(e: *const Expr, name: &str) -> *mut Expr {
    let n = test_util::str_block(name);
    let out = expr_alias_v2(e, n.as_ptr());
    assert!(!out.is_null(), "expr_alias returned null for {:?}", name);
    out
}

fn built(e: *mut Expr) -> Expr {
    test_util::take_box(e)
        .unwrap_or_else(|| panic!("refused: {:?}", test_util::recorded_error()))
}

fn selected(columns: Vec<Series>, e: Expr) -> Series {
    let df = test_util::plan_of(columns).select([e]).collect().unwrap();
    df.columns()[0].as_materialized_series().clone()
}
