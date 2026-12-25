use super::test_util::*;
use super::*;

fn coalesced(exprs: &[Expr]) -> *mut Expr {
    let exprs = expr_pointers(exprs);
    expr_coalesce(exprs.as_ptr(), exprs.len())
}

#[test]
fn coalesce_takes_the_first_value_that_is_not_null() {
    let a = Series::new("a".into(), [Some(1i64), None, None]);
    let b = Series::new("b".into(), [Some(9i64), Some(2), None]);
    let e = built(coalesced(&[col("a"), col("b"), lit(0i64)]));
    let out = selected(vec![a, b], e);
    assert_eq!(out.name().as_str(), "a");
    assert_eq!(i64_values(&out), [Some(1), Some(2), Some(0)]);
}

#[test]
fn coalesce_reports_no_expressions_and_a_null_one() {
    set_last_error("stale");
    assert!(expr_coalesce(ptr::null(), 0).is_null());
    assert_eq!(
        recorded_error().as_deref(),
        Some("coalesce needs at least one expression")
    );
    let x = col("x");
    let exprs: [*const Expr; 2] = [&x, ptr::null()];
    set_last_error("stale");
    assert!(expr_coalesce(exprs.as_ptr(), 2).is_null());
    assert_eq!(recorded_error().as_deref(), Some("an expression is null"));
}

#[test]
fn interpolate_fills_between_values_only() {
    let v =
        Series::new("v".into(), [None, Some(1.0), None, None, Some(4.0), None]);
    let out = selected(vec![v], built(expr_interpolate(&col("v"), 0)));
    let got: Vec<Option<f64>> = out.f64().unwrap().iter().collect();
    let want = [None, Some(1.0), Some(2.0), Some(3.0), Some(4.0), None];
    assert_eq!(got, want);
}

#[test]
fn interpolate_nearest_keeps_integers() {
    let v = Series::new("v".into(), [Some(20i64), None, Some(5)]);
    let out = selected(vec![v], built(expr_interpolate(&col("v"), 1)));
    assert_eq!(i64_values(&out), [Some(20), Some(5), Some(5)]);
}

#[test]
fn interpolate_reports_a_null_expression_and_an_unknown_code() {
    set_last_error("stale");
    assert!(expr_interpolate(ptr::null(), 0).is_null());
    assert_eq!(recorded_error().as_deref(), Some("expr is null"));
    assert!(expr_interpolate(&col("v"), 9).is_null());
    assert_eq!(
        recorded_error().as_deref(),
        Some("unknown interpolation method code 9")
    );
}
