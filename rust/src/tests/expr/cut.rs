use super::test_util::*;
use super::*;

fn ages() -> Vec<Series> {
    vec![Series::new(
        "age".into(),
        [Some(5i64), Some(18), Some(40), Some(90), None],
    )]
}

fn labels_of(s: &Series) -> Vec<Option<String>> {
    let text = s.cast(&DataType::String).unwrap();
    text.str()
        .unwrap()
        .iter()
        .map(|v| v.map(str::to_owned))
        .collect()
}

fn owned(labels: [Option<&str>; 5]) -> Vec<Option<String>> {
    labels.map(|v| v.map(str::to_owned)).to_vec()
}

#[test]
fn cut_labels_its_bins() {
    let cut = |labels: StrListArg, left_closed| {
        let e = expr_cut(
            &col("age"),
            [18.0, 65.0].as_ptr(),
            2,
            labels,
            left_closed,
            0,
        );
        labels_of(&selected(ages(), built(e)))
    };
    let (low, mid, high) = ("(-inf, 18]", "(18, 65]", "(65, inf]");
    assert_eq!(
        cut(ptr::null(), 0),
        owned([Some(low), Some(low), Some(mid), Some(high), None])
    );
    let names = str_list_block(&["child", "adult", "senior"]);
    assert_eq!(
        cut(names.as_ptr(), 1),
        owned([
            Some("child"),
            Some("adult"),
            Some("adult"),
            Some("senior"),
            None
        ])
    );
}

#[test]
fn cut_can_include_its_breaks() {
    let e = expr_cut(&col("age"), [18.0, 65.0].as_ptr(), 2, ptr::null(), 0, 1);
    let out = selected(ages(), built(e));
    let fields = out.struct_().unwrap().fields_as_series();
    assert_eq!(fields[0].name().as_str(), "breakpoint");
    assert_eq!(fields[1].name().as_str(), "category");
    let breaks: Vec<Option<f64>> = fields[0].f64().unwrap().iter().collect();
    let inf = f64::INFINITY;
    assert_eq!(
        breaks,
        [Some(18.0), Some(18.0), Some(65.0), Some(inf), None]
    );
}

#[test]
fn qcut_takes_quantiles_or_a_number_of_bins() {
    let names = str_list_block(&["low", "high"]);
    let want =
        owned([Some("low"), Some("low"), Some("high"), Some("high"), None]);
    let half =
        expr_qcut(&col("age"), [0.5].as_ptr(), 1, names.as_ptr(), 0, 0, 0);
    assert_eq!(labels_of(&selected(ages(), built(half))), want);
    let two = expr_qcut_uniform(&col("age"), 2, names.as_ptr(), 0, 0, 0);
    assert_eq!(labels_of(&selected(ages(), built(two))), want);
}

#[test]
fn qcut_takes_equal_quantiles_only_when_allowed() {
    let ones = Series::new("x".into(), [1i64, 1, 1]);
    let e = |allowed| {
        let quantiles = [0.25, 0.5];
        built(expr_qcut(
            &col("x"),
            quantiles.as_ptr(),
            2,
            ptr::null(),
            0,
            allowed,
            0,
        ))
    };
    let refused = plan_of(vec![ones.clone()]).select([e(0)]).collect();
    let refused = refused.unwrap_err().to_string();
    assert!(refused.contains("quantiles are not unique"), "{refused}");
    let bin = || Some("(-inf, 1]".to_owned());
    assert_eq!(
        labels_of(&selected(vec![ones], e(1))),
        [bin(), bin(), bin()]
    );
}

#[test]
fn cut_entries_report_a_null_argument() {
    let x = col("x");
    let (no_expr, no_numbers) = (ptr::null(), ptr::null());
    let refused = |e: *mut Expr, want| {
        assert!(e.is_null(), "{want}");
        assert_eq!(recorded_error().as_deref(), Some(want));
    };
    let cut = |e, n| expr_cut(e, no_numbers, n, ptr::null(), 0, 0);
    refused(cut(no_expr, 0), "expr is null");
    refused(cut(&x, 2), "the breaks are null");
    let qcut = |e, n| expr_qcut(e, no_numbers, n, ptr::null(), 0, 0, 0);
    refused(qcut(no_expr, 0), "expr is null");
    refused(qcut(&x, 2), "the quantiles are null");
    refused(
        expr_qcut_uniform(no_expr, 2, ptr::null(), 0, 0, 0),
        "expr is null",
    );
}
