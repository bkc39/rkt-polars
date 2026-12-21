use super::test_util::*;
use super::*;

fn value_counts_by(
    e: *const Expr,
    sort: u8,
    parallel: u8,
    name: &str,
    normalize: u8,
) -> *mut Expr {
    let name = str_block(name);
    expr_value_counts(e, sort, parallel, name.as_ptr(), normalize)
}

fn extract_groups_by(e: *const Expr, pattern: &str) -> *mut Expr {
    let pattern = str_block(pattern);
    expr_str_extract_groups(e, pattern.as_ptr())
}

fn to_struct_by(e: *const Expr, names: &[&str]) -> *mut Expr {
    let names = str_list_block(names);
    expr_list_to_struct(e, names.as_ptr())
}

fn field_names(s: &Series) -> Vec<String> {
    s.struct_()
        .unwrap()
        .fields_as_series()
        .iter()
        .map(|f| f.name().to_string())
        .collect()
}

fn u32_values(s: &Series) -> Vec<Option<u32>> {
    s.u32().unwrap().iter().collect()
}

fn str_values(s: &Series) -> Vec<Option<&str>> {
    s.str().unwrap().iter().collect()
}

fn nulls(s: &Series) -> Vec<Option<bool>> {
    s.is_null().iter().collect()
}

fn ints() -> Series {
    Series::new("x".into(), [Some(1i64), Some(1), Some(2), None])
}

type Call = fn(*const Expr) -> *mut Expr;

const ENTRIES: [(&str, Call); 5] = [
    ("expr_value_counts", |e| {
        value_counts_by(e, 1, 0, "count", 0)
    }),
    ("expr_rle", |e| expr_rle(e)),
    ("expr_rle_id", |e| expr_rle_id(e)),
    ("expr_str_extract_groups", |e| extract_groups_by(e, "(a)")),
    ("expr_list_to_struct", |e| to_struct_by(e, &["a"])),
];

#[test]
fn struct_result_entries_report_a_null_expr() {
    for (name, call) in ENTRIES {
        set_last_error("stale");
        assert!(call(ptr::null()).is_null(), "{name}");
        assert_eq!(recorded_error(), Some("expr is null".into()), "{name}");
    }
}

#[test]
fn struct_result_entries_clear_a_stale_reason() {
    let x = col("x");
    for (name, call) in ENTRIES {
        set_last_error("stale");
        assert!(take_box(call(&x)).is_some(), "{name}");
        assert_eq!(recorded_error(), None, "{name}");
    }
}

#[test]
fn struct_result_entries_build_their_polars_method() {
    let x = col("x");
    let s = col("s");
    let n = col("n");
    let ab: Arc<[PlSmallStr]> =
        [PlSmallStr::from("a"), PlSmallStr::from("b")].into();
    let none: Arc<[PlSmallStr]> = Vec::<PlSmallStr>::new().into();
    for (got, want) in [
        (
            value_counts_by(&x, 1, 0, "n", 1),
            x.clone().value_counts(true, false, "n", true),
        ),
        (
            value_counts_by(&x, 0, 1, "count", 0),
            x.clone().value_counts(false, true, "count", false),
        ),
        (expr_rle(&x), x.clone().rle()),
        (expr_rle_id(&x), x.clone().rle_id()),
        (
            extract_groups_by(&s, "(?<a>x)(y)"),
            s.clone().str().extract_groups("(?<a>x)(y)").unwrap(),
        ),
        (
            to_struct_by(&n, &["a", "b"]),
            n.clone().list().to_struct(ab),
        ),
        (to_struct_by(&n, &[]), n.clone().list().to_struct(none)),
    ] {
        assert_eq!(built(got), want);
    }
}

#[test]
fn value_counts_refuses_a_null_name() {
    set_last_error("stale");
    assert!(expr_value_counts(&col("x"), 0, 0, ptr::null(), 0).is_null());
    assert_eq!(recorded_error().as_deref(), Some("the name is null"));
}

#[test]
fn str_extract_groups_refuses_a_null_pattern() {
    set_last_error("stale");
    assert!(expr_str_extract_groups(&col("s"), ptr::null()).is_null());
    assert_eq!(recorded_error().as_deref(), Some("the pattern is null"));
}

#[test]
fn str_extract_groups_reports_an_invalid_pattern() {
    set_last_error("stale");
    assert!(extract_groups_by(&col("s"), "(").is_null());
    let reason = recorded_error().unwrap_or_default();
    assert!(reason.contains("unclosed group"), "{reason}");
}

#[test]
fn value_counts_counts_each_value() {
    let out = selected(
        vec![ints()],
        built(value_counts_by(&col("x"), 1, 0, "count", 0)),
    );
    assert_eq!(out.name().as_str(), "x");
    assert_eq!(
        out.dtype(),
        &DataType::Struct(vec![
            Field::new("x".into(), DataType::Int64),
            Field::new("count".into(), DataType::UInt32),
        ])
    );
    let fields = out.struct_().unwrap().fields_as_series();
    assert_eq!(i64_values(&fields[0])[0], Some(1));
    assert_eq!(u32_values(&fields[1]), [Some(2), Some(1), Some(1)]);
    let shares = selected(
        vec![ints()],
        built(value_counts_by(&col("x"), 0, 0, "proportion", 1)),
    );
    assert_eq!(field_names(&shares), ["x", "proportion"]);
    let fields = shares.struct_().unwrap().fields_as_series();
    assert_eq!(fields[1].dtype(), &DataType::Float64);
    let mut rows: Vec<(Option<i64>, Option<f64>)> = i64_values(&fields[0])
        .into_iter()
        .zip(fields[1].f64().unwrap().iter())
        .collect();
    rows.sort_by_key(|(x, _)| (x.is_none(), *x));
    let got: Vec<Option<f64>> = rows.into_iter().map(|(_, p)| p).collect();
    assert_eq!(got, [Some(0.5), Some(0.25), Some(0.25)]);
}

#[test]
fn rle_gives_runs_and_rle_id_numbers_them() {
    let x = Series::new("x".into(), [Some(1i64), Some(1), Some(2), None, None]);
    let runs = selected(vec![x.clone()], built(expr_rle(&col("x"))));
    assert_eq!(runs.name().as_str(), "x");
    assert_eq!(field_names(&runs), ["len", "value"]);
    let fields = runs.struct_().unwrap().fields_as_series();
    assert_eq!(u32_values(&fields[0]), [Some(2), Some(1), Some(2)]);
    assert_eq!(i64_values(&fields[1]), [Some(1), Some(2), None]);
    let ids = selected(vec![x], built(expr_rle_id(&col("x"))));
    assert_eq!(ids.dtype(), &DataType::UInt32);
    assert_eq!(
        u32_values(&ids),
        [Some(0), Some(0), Some(1), Some(2), Some(2)]
    );
}

#[test]
fn str_extract_groups_names_fields_by_name_or_position() {
    let s = Series::new("s".into(), [Some("xy"), Some("z"), None]);
    let out =
        selected(vec![s], built(extract_groups_by(&col("s"), "(?<a>x)(y)")));
    assert_eq!(field_names(&out), ["a", "2"]);
    let fields = out.struct_().unwrap().fields_as_series();
    assert_eq!(str_values(&fields[0]), [Some("x"), None, None]);
    assert_eq!(str_values(&fields[1]), [Some("y"), None, None]);
    assert_eq!(nulls(&out), [Some(false), Some(false), Some(true)]);
}

#[test]
fn list_to_struct_takes_elements_by_position() {
    let rows: [Option<&[i64]>; 3] = [Some(&[1, 2, 3]), Some(&[4]), None];
    let n = int_lists("n", &rows);
    let out =
        selected(vec![n.clone()], built(to_struct_by(&col("n"), &["a", "b"])));
    assert_eq!(field_names(&out), ["a", "b"]);
    let fields = out.struct_().unwrap().fields_as_series();
    assert_eq!(i64_values(&fields[0]), [Some(1), Some(4), None]);
    assert_eq!(i64_values(&fields[1]), [Some(2), None, None]);
    assert_eq!(nulls(&out), [Some(false), Some(false), Some(false)]);
    let empty = selected(vec![n], built(to_struct_by(&col("n"), &[])));
    assert_eq!(empty.dtype(), &DataType::Struct(vec![]));
}
