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

const ENTRIES: [(&str, Call); 4] = [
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
