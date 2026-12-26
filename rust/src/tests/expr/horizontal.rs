use super::test_util::*;
use super::*;

type Build = fn(*const *const Expr, usize) -> *mut Expr;

const BUILDS: [(&str, Build); 9] = [
    ("sum", |e, n| expr_sum_horizontal(e, n, 1)),
    ("sum, strict", |e, n| expr_sum_horizontal(e, n, 0)),
    ("mean", |e, n| expr_mean_horizontal(e, n, 1)),
    ("mean, strict", |e, n| expr_mean_horizontal(e, n, 0)),
    ("min", |e, n| expr_min_horizontal(e, n)),
    ("max", |e, n| expr_max_horizontal(e, n)),
    ("any", |e, n| expr_any_horizontal(e, n)),
    ("all", |e, n| expr_all_horizontal(e, n)),
    ("concat_str", |e, n| {
        expr_concat_str(e, n, str_block("-").as_ptr(), 0)
    }),
];

fn built_from(build: Build, exprs: &[Expr]) -> Expr {
    let exprs = expr_pointers(exprs);
    built(build(exprs.as_ptr(), exprs.len()))
}

fn quarters() -> Vec<Series> {
    vec![
        Series::new("q1".into(), [Some(1i64), Some(2), None]),
        Series::new("q2".into(), [Some(10i64), None, None]),
    ]
}

fn texts(s: &Series) -> Vec<Option<String>> {
    s.str()
        .unwrap()
        .iter()
        .map(|v| v.map(str::to_owned))
        .collect()
}

#[test]
fn row_wise_numbers_skip_nulls_unless_told_not_to() {
    let row = |build| {
        selected(quarters(), built_from(build, &[col("q1"), col("q2")]))
    };
    let sum = row(BUILDS[0].1);
    assert_eq!(sum.name().as_str(), "q1");
    assert_eq!(i64_values(&sum), [Some(11), Some(2), Some(0)]);
    assert_eq!(i64_values(&row(BUILDS[1].1)), [Some(11), None, None]);
    let mean: Vec<_> = row(BUILDS[2].1).f64().unwrap().iter().collect();
    assert_eq!(mean, [Some(5.5), Some(2.0), None]);
    let mean: Vec<_> = row(BUILDS[3].1).f64().unwrap().iter().collect();
    assert_eq!(mean, [Some(5.5), None, None]);
}

#[test]
fn row_wise_extremes_take_literals() {
    let inputs = [col("q1"), col("q2"), lit(5i64)];
    let low = selected(quarters(), built_from(BUILDS[4].1, &inputs));
    assert_eq!(i64_values(&low), [Some(1), Some(2), Some(5)]);
    let high = selected(quarters(), built_from(BUILDS[5].1, &inputs));
    assert_eq!(i64_values(&high), [Some(10), Some(5), Some(5)]);
}

#[test]
fn row_wise_logic_keeps_an_undecided_null() {
    let a = Series::new("a".into(), [Some(true), Some(false), None]);
    let b = Series::new("b".into(), [None, Some(true), Some(false)]);
    let row = |build| -> Vec<Option<bool>> {
        let e = built_from(build, &[col("a"), col("b")]);
        selected(vec![a.clone(), b.clone()], e)
            .bool()
            .unwrap()
            .iter()
            .collect()
    };
    assert_eq!(row(BUILDS[6].1), [Some(true), Some(true), None]);
    assert_eq!(row(BUILDS[7].1), [None, Some(false), Some(false)]);
}

#[test]
fn concat_str_joins_text_and_numbers() {
    let s = Series::new("s".into(), [Some("a"), None, Some("c")]);
    let n = Series::new("n".into(), [Some(1i64), Some(2), None]);
    let joined = |ignore_nulls| {
        let exprs = [col("s"), col("n")];
        let exprs = expr_pointers(&exprs);
        let dash = str_block("-");
        let e = expr_concat_str(exprs.as_ptr(), 2, dash.as_ptr(), ignore_nulls);
        texts(&selected(vec![s.clone(), n.clone()], built(e)))
    };
    let text = |v: &str| Some(v.to_owned());
    assert_eq!(joined(0), [text("a-1"), None, None]);
    assert_eq!(joined(1), [text("a-1"), text("2"), text("c")]);
}

#[test]
fn row_wise_entries_report_no_input_and_a_null_one() {
    let x = col("x");
    let exprs: [*const Expr; 2] = [&x, ptr::null()];
    for (name, build) in BUILDS {
        set_last_error("stale");
        assert!(build(ptr::null(), 0).is_null(), "{name}");
        assert_eq!(
            recorded_error().as_deref(),
            Some("a row-wise expression needs at least one input"),
            "{name}"
        );
        assert!(build(exprs.as_ptr(), 2).is_null(), "{name}");
        assert_eq!(
            recorded_error().as_deref(),
            Some("an expression is null"),
            "{name}"
        );
    }
}

#[test]
fn concat_str_reports_a_null_separator() {
    let x = col("x");
    let exprs: [*const Expr; 1] = [&x];
    assert!(expr_concat_str(exprs.as_ptr(), 1, ptr::null(), 0).is_null());
    assert_eq!(recorded_error().as_deref(), Some("the separator is null"));
}
