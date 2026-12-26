use super::test_util::*;
use super::*;

fn sizes() -> Vec<Series> {
    vec![Series::new(
        "size".into(),
        [Some("S"), Some("M"), Some("L"), None],
    )]
}

fn listed(s: Series) -> Expr {
    lit(s).implode(true)
}

fn small_and_large() -> Expr {
    listed(Series::new("".into(), ["S", "L"]))
}

#[test]
fn replace_keeps_the_rest_and_the_dtype() {
    let new = listed(Series::new("".into(), ["small", "large"]));
    let e = expr_replace(&col("size"), &small_and_large(), &new);
    let out = selected(sizes(), built(e));
    let got: Vec<Option<&str>> = out.str().unwrap().iter().collect();
    assert_eq!(got, [Some("small"), Some("M"), Some("large"), None]);
}

#[test]
fn replace_strict_takes_a_default_and_a_dtype() {
    let new = listed(Series::new("".into(), [1i64, 3]));
    let zero = lit(0i64);
    let e = expr_replace_strict(
        &col("size"),
        &small_and_large(),
        &new,
        &zero,
        ptr::null(),
    );
    let out = selected(sizes(), built(e));
    assert_eq!(i64_values(&out), [Some(1), Some(0), Some(3), Some(0)]);

    let u8_text = str_block("uint8");
    let e = expr_replace_strict(
        &col("size"),
        &small_and_large(),
        &new,
        &zero,
        u8_text.as_ptr(),
    );
    assert_eq!(selected(sizes(), built(e)).dtype(), &DataType::UInt8);
}

#[test]
fn replace_strict_refuses_a_value_it_does_not_name() {
    let new = listed(Series::new("".into(), [1i64, 3]));
    let e = built(expr_replace_strict(
        &col("size"),
        &small_and_large(),
        &new,
        ptr::null(),
        ptr::null(),
    ));
    let refused = plan_of(sizes()).select([e]).collect().unwrap_err();
    assert!(
        refused.to_string().contains("incomplete mapping specified"),
        "{refused}"
    );
}

#[test]
fn replace_entries_report_a_null_argument_and_an_unknown_dtype() {
    let x = col("x");
    let null = ptr::null();
    for (args, want) in [
        ([null, &x as *const Expr, &x], "expr is null"),
        ([&x, null, &x], "old is null"),
        ([&x, &x, null], "new is null"),
    ] {
        let [e, old, new] = args;
        assert!(expr_replace(e, old, new).is_null());
        assert_eq!(recorded_error().as_deref(), Some(want));
        assert!(expr_replace_strict(e, old, new, null, ptr::null()).is_null());
        assert_eq!(recorded_error().as_deref(), Some(want));
    }
    let nope = str_block("nope");
    set_last_error("stale");
    assert!(expr_replace_strict(&x, &x, &x, null, nope.as_ptr()).is_null());
    let reason = recorded_error().expect("a reason");
    assert!(reason.starts_with("malformed dtype text"), "{reason}");
}
