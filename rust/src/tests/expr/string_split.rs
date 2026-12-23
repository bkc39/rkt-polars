use super::test_util::*;
use super::*;

fn json_decode_by(e: *const Expr, dtype: &str) -> *mut Expr {
    let dtype = str_block(dtype);
    expr_str_json_decode(e, dtype.as_ptr())
}

fn strings(rows: &[Option<&str>]) -> Series {
    Series::new("s".into(), rows)
}

fn field_names(s: &Series) -> Vec<String> {
    s.struct_()
        .unwrap()
        .fields_as_series()
        .iter()
        .map(|f| f.name().to_string())
        .collect()
}

fn str_values(s: &Series) -> Vec<Option<String>> {
    s.str()
        .unwrap()
        .iter()
        .map(|v| v.map(String::from))
        .collect()
}

fn decode_failure(rows: &[Option<&str>]) -> String {
    decode_failure_as("int64", rows)
}

fn decoded(dtype: &str, rows: &[Option<&str>]) -> Series {
    selected(vec![strings(rows)], built(json_decode_by(&col("s"), dtype)))
}

fn decode_failure_as(dtype: &str, rows: &[Option<&str>]) -> String {
    plan_of(vec![strings(rows)])
        .select([built(json_decode_by(&col("s"), dtype))])
        .collect()
        .unwrap_err()
        .to_string()
}

type Call = fn(*const Expr, *const Expr) -> *mut Expr;

const SPLITS: [(&str, Call); 3] = [
    ("expr_str_split", |e, by| expr_str_split(e, by, 0, 1, 1)),
    ("expr_str_split_exact", |e, by| {
        expr_str_split_exact(e, by, 1, 0)
    }),
    ("expr_str_splitn", |e, by| expr_str_splitn(e, by, 2)),
];

#[test]
fn string_split_entries_report_a_null_expr() {
    let by = lit(" ");
    for (name, call) in SPLITS {
        set_last_error("stale");
        assert!(call(ptr::null(), &by).is_null(), "{name}");
        assert_eq!(recorded_error(), Some("expr is null".into()), "{name}");
    }
    set_last_error("stale");
    assert!(json_decode_by(ptr::null(), "int64").is_null());
    assert_eq!(recorded_error(), Some("expr is null".into()));
}

#[test]
fn string_split_entries_report_a_null_by() {
    let s = col("s");
    for (name, call) in SPLITS {
        set_last_error("stale");
        assert!(call(&s, ptr::null()).is_null(), "{name}");
        assert_eq!(recorded_error(), Some("by is null".into()), "{name}");
    }
}

#[test]
fn string_split_entries_clear_a_stale_reason() {
    let (s, by) = (col("s"), lit(" "));
    for (name, call) in SPLITS {
        set_last_error("stale");
        assert!(take_box(call(&s, &by)).is_some(), "{name}");
        assert_eq!(recorded_error(), None, "{name}");
    }
    set_last_error("stale");
    assert!(take_box(json_decode_by(&s, "int64")).is_some());
    assert_eq!(recorded_error(), None);
}

#[test]
fn string_split_entries_build_their_polars_method() {
    let (s, sp, ws) = (col("s"), lit(" "), lit(r"\s+"));
    let st = || s.clone().str();
    for (got, want) in [
        (expr_str_split(&s, &sp, 0, 1, 0), st().split(sp.clone())),
        (expr_str_split(&s, &sp, 0, 1, 1), st().split(sp.clone())),
        (
            expr_str_split(&s, &sp, 1, 1, 0),
            st().split_inclusive(sp.clone()),
        ),
        (
            expr_str_split(&s, &ws, 0, 0, 1),
            st().split_regex(ws.clone(), true),
        ),
        (
            expr_str_split(&s, &ws, 0, 0, 0),
            st().split_regex(ws.clone(), false),
        ),
        (
            expr_str_split(&s, &ws, 1, 0, 0),
            st().split_regex_inclusive(ws.clone(), false),
        ),
        (
            expr_str_split_exact(&s, &sp, 0, 0),
            st().split_exact(sp.clone(), 0),
        ),
        (
            expr_str_split_exact(&s, &sp, 2, 1),
            st().split_exact_inclusive(sp.clone(), 2),
        ),
        (expr_str_splitn(&s, &sp, 1), st().splitn(sp.clone(), 1)),
        (
            json_decode_by(&s, "int64"),
            st().json_decode(DataType::Int64),
        ),
    ] {
        assert_eq!(built(got), want);
    }
}

#[test]
fn split_exact_names_fields_and_never_nulls_the_struct() {
    let rows = strings(&[Some("a b"), None, Some("")]);
    let got = selected(
        vec![rows.clone()],
        built(expr_str_split_exact(&col("s"), &lit(" "), 1, 0)),
    );
    assert_eq!(field_names(&got), ["field_0", "field_1"]);
    let fields = got.struct_().unwrap().fields_as_series();
    assert_eq!(
        str_values(&fields[0]),
        [Some("a".into()), None, Some("".into())]
    );
    assert_eq!(str_values(&fields[1]), [Some("b".into()), None, None]);
    assert_eq!(got.null_count(), 0);
    let none =
        selected(vec![rows], built(expr_str_splitn(&col("s"), &lit(" "), 0)));
    assert_eq!(none.len(), 3);
    assert!(field_names(&none).is_empty());
}

#[test]
fn json_decode_reads_the_dtype_text() {
    let rows = strings(&[Some(r#"{"a":1,"b":true}"#), None]);
    let e = json_decode_by(&col("s"), r#"(struct ("a" int64) ("b" boolean))"#);
    let got = selected(vec![rows], built(e));
    assert_eq!(field_names(&got), ["a", "b"]);
    assert_eq!(got.null_count(), 1);
    let a = &got.struct_().unwrap().fields_as_series()[0];
    assert_eq!(a.i64().unwrap().get(0), Some(1));
}

#[test]
fn json_decode_records_a_malformed_dtype_text() {
    let s = col("s");
    set_last_error("stale");
    assert!(json_decode_by(&s, "(struct").is_null());
    let reason = recorded_error().unwrap();
    assert!(
        reason.starts_with("malformed dtype text at byte "),
        "{reason}"
    );
    let not_utf8 = bytes_block(&[0xff, b'i']);
    set_last_error("stale");
    assert!(expr_str_json_decode(&s, not_utf8.as_ptr()).is_null());
    assert_eq!(
        recorded_error().as_deref(),
        Some("a string is not valid UTF-8")
    );
    set_last_error("stale");
    assert!(expr_str_json_decode(&s, ptr::null()).is_null());
    assert_eq!(recorded_error().as_deref(), Some("dtype text is null"));
}

#[test]
fn json_decode_refuses_a_row_that_is_not_one_value() {
    for rows in [
        &[Some("1,2"), Some("3")][..],
        &[Some("\"a"), Some("b\"")][..],
        &[Some("")][..],
        &[Some("1"), Some("[2"), Some("3]")][..],
    ] {
        let reason = decode_failure(rows);
        assert!(reason.contains("is not a single JSON value"), "{reason}");
    }
    let rows = strings(&[Some("1"), Some(" 2 "), Some("null"), None]);
    let got = selected(vec![rows], built(json_decode_by(&col("s"), "int64")));
    let got: Vec<Option<i64>> = got.i64().unwrap().iter().collect();
    assert_eq!(got, [Some(1), Some(2), None, None]);
    let rows = strings(&[Some(r#""a,b""#), Some(r#""x\"]""#)]);
    let got = selected(vec![rows], built(json_decode_by(&col("s"), "string")));
    assert_eq!(str_values(&got), [Some("a,b".into()), Some("x\"]".into())]);
}

fn pairs(inner: DataType) -> DataType {
    DataType::Array(Box::new(inner), 2)
}

#[test]
fn json_decode_casts_lists_to_arrays() {
    let got = decoded(
        "(array int64 2)",
        &[Some("[1,2]"), None, Some("null"), Some("[3,null]")],
    );
    assert_eq!(got.dtype(), &pairs(DataType::Int64));
    assert_eq!(got.null_count(), 2);
    let rows: Vec<Option<Vec<Option<i64>>>> = (0..got.len())
        .map(|i| got.array().unwrap().get_as_series(i))
        .map(|row| row.map(|cells| i64_values(&cells)))
        .collect();
    let want = [Some(vec![Some(1), Some(2)]), None, None];
    assert_eq!(rows[..3], want);
    assert_eq!(rows[3], Some(vec![Some(3), None]));
}

#[test]
fn json_decode_casts_an_array_at_any_depth() {
    let ints = || pairs(DataType::Int64);
    let field = Field::new("a".into(), ints());
    for (text, row, want) in [
        (
            "(list (array int64 2))",
            "[[1,2],[3,4]]",
            DataType::List(Box::new(ints())),
        ),
        ("(array (array int64 2) 2)", "[[1,2],[3,4]]", pairs(ints())),
        (
            r#"(struct ("a" (array int64 2)))"#,
            r#"{"a":[1,2]}"#,
            DataType::Struct(vec![field]),
        ),
    ] {
        for rows in [&[Some(row), None][..], &[None], &[]] {
            assert_eq!(decoded(text, rows).dtype(), &want, "{text}");
        }
    }
}

#[test]
fn json_decode_refuses_an_array_of_another_length() {
    for rows in [
        &[Some("[1,2]"), Some("[1]")][..],
        &[Some("[1]"), Some("[1,2,3]")],
    ] {
        let reason = decode_failure_as("(array int64 2)", rows);
        assert!(
            reason.contains("not all elements have the specified width 2"),
            "{reason}"
        );
    }
}

#[test]
fn json_decode_without_an_array_adds_no_cast() {
    let s = col("s");
    let ints = DataType::List(Box::new(DataType::Int64));
    assert_eq!(
        built(json_decode_by(&s, "(list int64)")),
        s.clone().str().json_decode(ints)
    );
}

#[test]
fn json_decode_reads_decimals() {
    let got = decoded(
        "(decimal 10 2)",
        &[Some("1.25"), Some(r#""1.255""#), Some("-2"), None],
    );
    assert_eq!(got.dtype(), &DataType::Decimal(10, 2));
    let unscaled: Vec<Option<i128>> =
        got.decimal().unwrap().physical().iter().collect();
    assert_eq!(unscaled, [Some(125), Some(126), Some(-200), None]);
}

/// The fork checks a float against the precision after scaling it.
#[test]
fn a_float_past_a_decimals_precision_does_not_fit() {
    for row in ["1234.5", "12345.0", "999.995"] {
        let reason = decode_failure_as("(decimal 5 2)", &[Some(row)]);
        assert!(reason.contains("error deserializing"), "{row}: {reason}");
    }
    let floats = Series::new("x".into(), [1.0f64, 1e9, 99999999.995]);
    let got = selected(vec![floats], col("x").cast(DataType::Decimal(10, 2)));
    let unscaled: Vec<Option<i128>> =
        got.decimal().unwrap().physical().iter().collect();
    assert_eq!(unscaled, [Some(100), None, None]);
}
