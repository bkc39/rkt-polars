use super::test_util::*;
use super::*;

fn person() -> Series {
    let age = Series::new("age".into(), [Some(31i64), None]);
    let name = Series::new("name".into(), ["Ann", "Bob"]);
    StructChunked::from_series("person".into(), 2, [age, name].iter())
        .unwrap()
        .into_series()
}

fn field(e: &Expr, names: &[&str]) -> *mut Expr {
    let names = str_list_block(names);
    expr_struct_field(e, names.as_ptr())
}

fn rename(e: &Expr, names: &[&str]) -> *mut Expr {
    let names = str_list_block(names);
    expr_struct_rename_fields(e, names.as_ptr())
}

fn fields_of(e: &Expr) -> StructNameSpace {
    e.clone().struct_()
}

/// The frame a plan selecting `e` from `person` gives.
fn selecting(e: *mut Expr) -> DataFrame {
    plan_of(vec![person()])
        .select([built(e)])
        .collect()
        .unwrap()
}

fn names_of(df: &DataFrame) -> Vec<String> {
    df.get_column_names()
        .iter()
        .map(|name| name.to_string())
        .collect()
}

fn strings(df: &DataFrame, i: usize) -> Vec<Option<String>> {
    let column = df.columns()[i].as_materialized_series();
    column
        .str()
        .unwrap()
        .iter()
        .map(|s| s.map(str::to_string))
        .collect()
}

type Call = fn(*const Expr) -> *mut Expr;

const ENTRIES: [(&str, Call); 7] = [
    ("expr_struct_field", |e| {
        let names = str_list_block(&["a"]);
        expr_struct_field(e, names.as_ptr())
    }),
    ("expr_struct_field_by_index", |e| {
        expr_struct_field_by_index(e, 0)
    }),
    ("expr_struct_rename_fields", |e| {
        let names = str_list_block(&["a"]);
        expr_struct_rename_fields(e, names.as_ptr())
    }),
    ("expr_struct_json_encode", |e| expr_struct_json_encode(e)),
    ("expr_struct_with_fields", |e| {
        expr_struct_with_fields(e, ptr::null(), 0)
    }),
    ("expr_name_prefix_fields", |e| {
        let prefix = str_block("a_");
        expr_name_prefix_fields(e, prefix.as_ptr())
    }),
    ("expr_name_suffix_fields", |e| {
        let suffix = str_block("_b");
        expr_name_suffix_fields(e, suffix.as_ptr())
    }),
];

#[test]
fn struct_entries_report_a_null_expr() {
    for (name, call) in ENTRIES {
        set_last_error("stale");
        assert!(call(ptr::null()).is_null(), "{name}");
        assert_eq!(recorded_error(), Some("expr is null".into()), "{name}");
    }
}

#[test]
fn struct_entries_clear_a_stale_reason() {
    let x = col("x");
    for (name, call) in ENTRIES {
        set_last_error("stale");
        assert!(take_box(call(&x)).is_some(), "{name}");
        assert_eq!(recorded_error(), None, "{name}");
    }
}

#[test]
fn struct_entries_build_their_polars_method() {
    let s = col("s");
    for (got, want) in [
        (field(&s, &["a"]), fields_of(&s).field_by_name("a")),
        (field(&s, &["*"]), fields_of(&s).field_by_names(["*"])),
        (
            field(&s, &["^a.*$"]),
            fields_of(&s).field_by_names(["^a.*$"]),
        ),
        (
            field(&s, &["a", "b"]),
            fields_of(&s).field_by_names(["a", "b"]),
        ),
        (
            expr_struct_field_by_index(&s, -1),
            fields_of(&s).field_by_index(-1),
        ),
        (
            rename(&s, &["x", "y"]),
            fields_of(&s).rename_fields(["x", "y"]),
        ),
        (
            rename(&s, &[]),
            fields_of(&s).rename_fields(Vec::<&str>::new()),
        ),
        (expr_struct_json_encode(&s), fields_of(&s).json_encode()),
    ] {
        assert_eq!(built(got), want);
    }
}

#[test]
fn struct_field_needs_a_name() {
    let s = col("s");
    set_last_error("stale");
    assert!(field(&s, &[]).is_null());
    let reason = recorded_error().unwrap_or_default();
    assert!(reason.contains("struct.field needs a name"), "{reason}");
    set_last_error("stale");
    assert!(expr_struct_field(&s, ptr::null()).is_null());
    let reason = recorded_error().unwrap_or_default();
    assert!(reason.contains("struct.field needs a name"), "{reason}");
}

#[test]
fn struct_field_reads_a_name_a_pattern_or_an_index() {
    let s = col("person");
    let ann_bob = vec![Some("Ann".to_string()), Some("Bob".to_string())];
    let name = selecting(field(&s, &["name"]));
    assert_eq!(names_of(&name), ["name"]);
    assert_eq!(strings(&name, 0), ann_bob);
    for (got, want) in [
        (field(&s, &["name", "age"]), &["age", "name"][..]),
        (field(&s, &["*"]), &["age", "name"][..]),
        (field(&s, &["^n.*$"]), &["name"][..]),
        (field(&s, &["^.*e$", "age"]), &["age", "name"][..]),
        (field(&s, &["^zz$"]), &[][..]),
        (expr_struct_field_by_index(&s, 0), &["age"][..]),
        (expr_struct_field_by_index(&s, -1), &["name"][..]),
    ] {
        assert_eq!(names_of(&selecting(got)), want);
    }
    let missing = plan_of(vec![person()])
        .select([built(field(&s, &["height"]))])
        .collect()
        .unwrap_err()
        .to_string();
    assert!(missing.contains("height"), "{missing}");
}

#[test]
fn struct_rename_fields_keeps_the_values() {
    let out = selecting(rename(&col("person"), &["years", "who"]));
    let out = out.columns()[0].as_materialized_series();
    assert_eq!(out.name().as_str(), "person");
    assert_eq!(
        out.dtype(),
        &DataType::Struct(vec![
            Field::new("years".into(), DataType::Int64),
            Field::new("who".into(), DataType::String),
        ])
    );
    let fields = out.struct_().unwrap().fields_as_series();
    assert_eq!(i64_values(&fields[0]), [Some(31), None]);
}

#[test]
fn struct_json_encode_gives_a_string_per_row() {
    let out = selecting(expr_struct_json_encode(&col("person")));
    assert_eq!(
        strings(&out, 0),
        [
            Some(r#"{"age":31,"name":"Ann"}"#.to_string()),
            Some(r#"{"age":null,"name":"Bob"}"#.to_string()),
        ]
    );
}

/// A List of Int64 pairs, sliced past its first row so that its offsets
/// start above 0: `[null, [3, 4]]` alone.
fn sliced_pairs() -> Series {
    let first: [Option<&[i64]>; 1] = [Some(&[9, 9])];
    let second: [Option<&[i64]>; 2] = [None, Some(&[3, 4])];
    let pairs =
        DataType::List(Box::new(DataType::Array(Box::new(DataType::Int64), 2)));
    let rows = vec![Some(int_lists("", &first)), Some(int_lists("", &second))];
    Series::new("l".into(), rows)
        .cast(&pairs)
        .unwrap()
        .slice(1, 1)
}

#[test]
fn struct_json_encode_puts_a_sliced_lists_nulls_on_their_own_rows() {
    let out = selected(
        vec![sliced_pairs()],
        built(expr_struct_json_encode(&col("l"))),
    );
    let got: Vec<Option<&str>> = out.str().unwrap().iter().collect();
    assert_eq!(got, [Some("[null,[3,4]]")]);
}

fn pl_field(names: &[&str]) -> *mut Expr {
    let names = str_list_block(names);
    expr_field(names.as_ptr())
}

fn with_fields(e: &Expr, fields: &[Expr]) -> *mut Expr {
    let fields: Vec<*const Expr> =
        fields.iter().map(|f| f as *const Expr).collect();
    expr_struct_with_fields(e, fields.as_ptr(), fields.len())
}

fn prefix(e: &Expr, prefix: &str) -> *mut Expr {
    let prefix = str_block(prefix);
    expr_name_prefix_fields(e, prefix.as_ptr())
}

fn suffix(e: &Expr, suffix: &str) -> *mut Expr {
    let suffix = str_block(suffix);
    expr_name_suffix_fields(e, suffix.as_ptr())
}

fn select_error(e: *mut Expr) -> String {
    plan_of(vec![person()])
        .select([built(e)])
        .collect()
        .unwrap_err()
        .to_string()
}

#[test]
fn field_needs_a_name() {
    set_last_error("stale");
    assert!(pl_field(&[]).is_null());
    assert_eq!(recorded_error().as_deref(), Some("field needs a name"));
    set_last_error("stale");
    assert!(expr_field(ptr::null()).is_null());
    assert_eq!(recorded_error().as_deref(), Some("field needs a name"));
    set_last_error("stale");
    assert!(take_box(pl_field(&["x"])).is_some());
    assert_eq!(recorded_error(), None);
}

#[test]
fn struct_with_fields_refuses_a_null_field() {
    let s = col("s");
    let fields: [*const Expr; 1] = [ptr::null()];
    set_last_error("stale");
    assert!(expr_struct_with_fields(&s, fields.as_ptr(), 1).is_null());
    assert_eq!(recorded_error().as_deref(), Some("an expression is null"));
}

#[test]
fn name_fields_refuse_a_null_string() {
    let s = col("s");
    set_last_error("stale");
    assert!(expr_name_prefix_fields(&s, ptr::null()).is_null());
    assert_eq!(recorded_error().as_deref(), Some("the prefix is null"));
    set_last_error("stale");
    assert!(expr_name_suffix_fields(&s, ptr::null()).is_null());
    assert_eq!(recorded_error().as_deref(), Some("the suffix is null"));
}

#[test]
fn field_and_with_fields_build_their_polars_method() {
    let s = col("s");
    let doubled = Expr::Field(["x".into()].into()) * lit(2);
    for (got, want) in [
        (pl_field(&["x"]), Expr::Field(["x".into()].into())),
        (
            pl_field(&["x", "y"]),
            Expr::Field(["x".into(), "y".into()].into()),
        ),
        (
            with_fields(&s, std::slice::from_ref(&doubled)),
            fields_of(&s).with_fields(vec![doubled.clone()]),
        ),
        (with_fields(&s, &[]), fields_of(&s).with_fields(vec![])),
        (prefix(&s, "a_"), s.clone().name().prefix_fields("a_")),
        (suffix(&s, "_b"), s.clone().name().suffix_fields("_b")),
    ] {
        assert_eq!(built(got), want);
    }
}

#[test]
fn with_fields_reads_the_original_fields() {
    let age = || built(pl_field(&["age"]));
    let out = selecting(with_fields(
        &col("person"),
        &[age() * lit(2), age().alias("was")],
    ));
    let out = out.columns()[0].as_materialized_series();
    let fields = out.struct_().unwrap().fields_as_series();
    let names: Vec<&str> = fields.iter().map(|f| f.name().as_str()).collect();
    assert_eq!(names, ["age", "name", "was"]);
    assert_eq!(i64_values(&fields[0]), [Some(62), None]);
    assert_eq!(i64_values(&fields[2]), [Some(31), None]);
    let missing = select_error(with_fields(
        &col("person"),
        &[built(pl_field(&["height"]))],
    ));
    assert!(
        missing.contains("field `height` does not exist on struct with fields"),
        "{missing}"
    );
    let outside = select_error(pl_field(&["age"]));
    assert!(
        outside.contains("`pl.field()` called outside of struct context"),
        "{outside}"
    );
}

#[test]
fn name_fields_rename_the_top_level() {
    for (got, want) in [
        (prefix(&col("person"), "p_"), ["p_age", "p_name"]),
        (suffix(&col("person"), "_1"), ["age_1", "name_1"]),
    ] {
        let out = selecting(got);
        let out = out.columns()[0].as_materialized_series();
        assert_eq!(out.name().as_str(), "person");
        let fields = out.struct_().unwrap().fields_as_series();
        let names: Vec<&str> =
            fields.iter().map(|f| f.name().as_str()).collect();
        assert_eq!(names, want);
    }
}
