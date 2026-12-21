use super::test_util::*;
use super::*;

fn explode(e: &Expr, empty_as_null: u8, keep_nulls: u8) -> Expr {
    built(expr_explode(e, empty_as_null, keep_nulls))
}

fn implode(e: &Expr, maintain_order: u8) -> Expr {
    built(expr_implode(e, maintain_order))
}

fn struct_of(exprs: &[Expr]) -> Expr {
    let exprs = expr_pointers(exprs);
    built(expr_as_struct(exprs.as_ptr(), exprs.len()))
}

fn lists_of(exprs: &[Expr]) -> Expr {
    let exprs = expr_pointers(exprs);
    built(expr_concat_list(exprs.as_ptr(), exprs.len()))
}

fn assert_lists(got: &Series, name: &str, rows: &[Option<&[i64]>]) {
    let want = int_lists(name, rows);
    assert_eq!(got.name(), want.name());
    assert_eq!(got.dtype(), want.dtype());
    assert!(got.equals_missing(&want), "{got:?} != {want:?}");
}

#[test]
fn explode_takes_each_pair_of_flags() {
    for (empty_as_null, keep_nulls, _, values) in EXPLODED {
        let e = explode(&col("v"), empty_as_null, keep_nulls);
        let out = selected(vec![int_lists("v", &LIST_ROWS)], e);
        assert_eq!(out.name().as_str(), "v");
        assert_eq!(i64_values(&out), values, "{empty_as_null}{keep_nulls}");
    }
}

#[test]
fn explode_leaves_a_flat_expression_alone() {
    let flat = Series::new("v".into(), [Some(1i64), None]);
    let out = selected(vec![flat], explode(&col("v"), 0, 0));
    assert_eq!(i64_values(&out), [Some(1), None]);
}

#[test]
fn implode_gives_one_list_and_passes_the_order_flag() {
    let v = col("v");
    assert_eq!(implode(&v, 0), v.clone().implode(false));
    assert_eq!(implode(&v, 1), v.clone().implode(true));
    let values = Series::new("v".into(), [3i64, 1, 2]);
    let out = selected(vec![values], implode(&v, 1));
    assert_lists(&out, "v", &[Some(&[3, 1, 2])]);
    let empty = Series::new("v".into(), Vec::<i64>::new());
    let out = selected(vec![empty], implode(&v, 1));
    assert_lists(&out, "v", &[Some(&[])]);
}

#[test]
fn as_struct_takes_its_fields_in_order() {
    let x = Series::new("x".into(), [1i64, 2]);
    let y = Series::new("y".into(), [Some(3i64), None]);
    let out = selected(vec![x, y], struct_of(&[col("y"), col("x")]));
    assert_eq!(out.name().as_str(), "y");
    assert_eq!(
        out.dtype(),
        &DataType::Struct(vec![
            Field::new("y".into(), DataType::Int64),
            Field::new("x".into(), DataType::Int64),
        ])
    );
    let fields = out.struct_().unwrap().fields_as_series();
    assert_eq!(i64_values(&fields[0]), [Some(3), None]);
    assert_eq!(i64_values(&fields[1]), [Some(1), Some(2)]);
}

#[test]
fn concat_list_joins_lists_and_appends_scalars() {
    let lists = int_lists("v", &[Some(&[4]), None]);
    let x = Series::new("x".into(), [1i64, 2]);
    let out = selected(vec![lists, x], lists_of(&[col("v"), col("x")]));
    assert_lists(&out, "v", &[Some(&[4, 1]), None]);
}

#[test]
fn no_expressions_are_refused() {
    set_last_error("stale");
    assert!(expr_as_struct(ptr::null(), 0).is_null());
    assert_eq!(
        recorded_error().as_deref(),
        Some("as_struct needs at least one expression")
    );
    set_last_error("stale");
    assert!(expr_concat_list(ptr::null(), 0).is_null());
    let reason = recorded_error().expect("a reason");
    assert!(reason.contains("concat_list"), "{reason}");
}

#[test]
fn nested_verbs_report_a_null_expression() {
    type Verb = fn(*const Expr) -> *mut Expr;
    let verbs: [(&str, Verb); 2] = [
        ("expr_explode", |e| expr_explode(e, 1, 1)),
        ("expr_implode", |e| expr_implode(e, 1)),
    ];
    for (name, verb) in verbs {
        set_last_error("stale");
        assert!(verb(ptr::null()).is_null(), "{name}");
        assert_eq!(recorded_error().as_deref(), Some("expr is null"), "{name}");
    }
}

#[test]
fn nested_verbs_report_a_null_among_their_inputs() {
    type Verb = fn(*const *const Expr, usize) -> *mut Expr;
    let verbs: [(&str, Verb); 2] = [
        ("expr_as_struct", |es, n| expr_as_struct(es, n)),
        ("expr_concat_list", |es, n| expr_concat_list(es, n)),
    ];
    let x = col("x");
    let exprs: [*const Expr; 2] = [&x, ptr::null()];
    for (name, verb) in verbs {
        for (exprs, n) in [(ptr::null(), 1), (exprs.as_ptr(), 2)] {
            set_last_error("stale");
            assert!(verb(exprs, n).is_null(), "{name}");
            assert_eq!(
                recorded_error().as_deref(),
                Some("an expression is null"),
                "{name}"
            );
        }
    }
}

#[test]
fn nested_verbs_clear_a_stale_reason() {
    let x = col("x");
    let exprs: [*const Expr; 1] = [&x];
    let verbs: [(&str, fn(*const *const Expr) -> *mut Expr); 4] = [
        ("expr_explode", |es| expr_explode(unsafe { *es }, 1, 1)),
        ("expr_implode", |es| expr_implode(unsafe { *es }, 1)),
        ("expr_as_struct", |es| expr_as_struct(es, 1)),
        ("expr_concat_list", |es| expr_concat_list(es, 1)),
    ];
    for (name, verb) in verbs {
        set_last_error("stale");
        assert!(take_box(verb(exprs.as_ptr())).is_some(), "{name}");
        assert_eq!(recorded_error(), None, "{name}");
    }
}

fn plus(a: Expr, b: Expr) -> Expr {
    built(expr_add(&a, &b))
}

#[test]
fn expr_add_lifts_scalar_over_list() {
    let out =
        selected(vec![int_lists("v", &LIST_ROWS)], plus(col("v"), lit(2)));
    assert_lists(&out, "v", &[Some(&[3, 4]), Some(&[]), None, Some(&[5])]);
}

#[test]
fn expr_add_lists_elementwise() {
    let v = int_lists("v", &[Some(&[1, 2]), Some(&[3]), None]);
    let w = int_lists("w", &[Some(&[10, 20]), Some(&[30]), Some(&[1])]);
    let out = selected(vec![v, w], plus(col("v"), col("w")));
    assert_lists(&out, "v", &[Some(&[11, 22]), Some(&[33]), None]);
}
