use super::division::div_plan;
use super::test_util::*;
use super::*;

fn dtype(tag: CompatDTypeTag) -> CompatDType {
    CompatDType {
        tag: tag as i32,
        time_unit: CompatTimeUnit::None as i32,
        flags: 0,
        array_width: 0,
    }
}

fn make_frame() -> (*mut DataFrame, Vec<*mut Series>) {
    let cols = vec![
        make_i32("x", &[1, 2]),
        make_f64("y", &[0.5, 1.5]),
        make_f64("sepal_length", &[5.1, 4.9]),
        make_str("species", &["a", "b"]),
    ];
    let df = make_df(&cols);
    (df, cols)
}

fn drop_frame(df: *mut DataFrame, cols: Vec<*mut Series>) {
    dataframe_drop(df);
    for c in cols {
        series_drop(c);
    }
}

fn select_names(
    df: *mut DataFrame,
    exprs: &[*mut Expr],
) -> Option<Vec<String>> {
    let lf = dataframe_lazy(df);
    let ptrs: Vec<*const Expr> =
        exprs.iter().map(|e| *e as *const Expr).collect();
    let projected = lazyframe_select(lf, ptrs.as_ptr(), ptrs.len());
    assert!(!projected.is_null());
    let out = lazyframe_collect(projected);
    let names = if out.is_null() {
        None
    } else {
        let names = read_column_names(out);
        dataframe_drop(out);
        Some(names)
    };
    lazyframe_drop(projected);
    lazyframe_drop(lf);
    names
}

fn exclude(e: *mut Expr, names: &[&str]) -> *mut Expr {
    let names = str_list_block(names);
    expr_exclude_v2(e, names.as_ptr())
}

fn col(name: &str) -> *mut Expr {
    let n = str_block(name);
    let e = expr_col_v2(n.as_ptr());
    assert!(!e.is_null());
    e
}

fn check_select(exprs: &[*mut Expr], expected: &[&str]) {
    let (df, cols) = make_frame();
    assert_eq!(select_names(df, exprs), Some(strings(expected)));
    for e in exprs {
        expr_drop(*e);
    }
    drop_frame(df, cols);
}

fn strings(names: &[&str]) -> Vec<String> {
    names.iter().map(|s| s.to_string()).collect()
}

#[test]
fn all_selects_every_column_in_order() {
    check_select(&[expr_all()], &["x", "y", "sepal_length", "species"]);
}

#[test]
fn exclude_drops_named_columns() {
    let e = exclude(expr_all(), &["y", "species"]);
    assert!(!e.is_null());
    check_select(&[e], &["x", "sepal_length"]);
}

#[test]
fn exclude_by_regex_name() {
    let e = exclude(expr_all(), &["^sepal_.*$"]);
    assert!(!e.is_null());
    check_select(&[e], &["x", "y", "species"]);
}

#[test]
fn exclude_absent_name_is_noop() {
    let e = exclude(expr_all(), &["nope"]);
    assert!(!e.is_null());
    check_select(&[e], &["x", "y", "sepal_length", "species"]);
}

#[test]
fn exclude_on_dtype_col() {
    let e = exclude(expr_dtype_col(dtype(CompatDTypeTag::Float64)), &["y"]);
    assert!(!e.is_null());
    check_select(&[e], &["sepal_length"]);
}

#[test]
fn exclude_on_regex_col() {
    let e = exclude(col("^s.*$"), &["species"]);
    assert!(!e.is_null());
    check_select(&[e], &["sepal_length"]);
}

#[test]
fn exclude_without_expanding_input_returns_null() {
    let plain = col("x");
    assert!(exclude(plain, &["y"]).is_null());
    expr_drop(plain);
}

#[test]
fn exclude_null_input_returns_null() {
    assert!(exclude(ptr::null_mut(), &["y"]).is_null());
}

#[test]
fn exclude_zero_names_returns_null() {
    let e = expr_all();
    assert!(expr_exclude_v2(e, ptr::null()).is_null());
    assert_eq!(recorded_error().as_deref(), Some("exclude needs a name"));
    expr_drop(e);
}

#[test]
fn multi_column_recognises_expanding_leaves() {
    let plain = col("x");
    let re = col("^s.*$");
    let wild = expr_all();
    let dt = expr_dtype_col(dtype(CompatDTypeTag::Int32));
    let alias = str_block("z");
    let over_wild = expr_alias_v2(wild, alias.as_ptr());
    let first = selector_by_index([0].as_ptr(), 1, 1);
    assert_eq!(expr_multi_column(plain), 0);
    assert_eq!(expr_multi_column(re), 1);
    assert_eq!(expr_multi_column(wild), 1);
    assert_eq!(expr_multi_column(dt), 1);
    assert_eq!(expr_multi_column(over_wild), 1);
    assert_eq!(expr_multi_column(first), 1);
    assert_eq!(expr_multi_column(ptr::null()), 0);
    for e in [plain, re, wild, dt, over_wild, first] {
        expr_drop(e);
    }
}

#[test]
fn dtype_col_selects_matching_columns() {
    check_select(
        &[expr_dtype_col(dtype(CompatDTypeTag::Float64))],
        &["y", "sepal_length"],
    );
    check_select(&[expr_dtype_col(dtype(CompatDTypeTag::Int32))], &["x"]);
    check_select(
        &[expr_dtype_col(dtype(CompatDTypeTag::String))],
        &["species"],
    );
    check_select(&[expr_dtype_col(dtype(CompatDTypeTag::Int64))], &[]);
}

#[test]
fn dtype_col_rejected_tag_returns_null() {
    assert!(expr_dtype_col(dtype(CompatDTypeTag::List)).is_null());
}

#[test]
fn regex_col_expands_in_schema_order() {
    check_select(&[col("^.*(?:s).*$")], &["sepal_length", "species"]);
}

#[test]
fn invalid_regex_collect_returns_null() {
    let (df, cols) = make_frame();
    let e = col("^(?=a)$");
    assert_eq!(select_names(df, &[e]), None);
    expr_drop(e);
    drop_frame(df, cols);
}

#[test]
fn name_keep_names_each_expanded_column_after_itself() {
    let one = expr_lit_i32(1);
    let wide = col("^(x|y)$");
    let divided = expr_div(one, wide);
    let kept = expr_name_keep(divided);
    assert!(!kept.is_null());
    assert_eq!(
        take_str(expr_to_string_v2(kept)),
        div_plan("dyn int: 1", "cs.matches(\"^(x|y)$\")") + ".name.keep()"
    );
    check_select(&[kept], &["x", "y"]);
    for e in [divided, wide, one] {
        expr_drop(e);
    }
}

#[test]
fn name_keep_null_input_returns_null() {
    assert!(expr_name_keep(std::ptr::null()).is_null());
}

fn mixed_columns() -> Vec<Series> {
    let days = Series::new("day".into(), [0i32])
        .cast(&DataType::Date)
        .unwrap();
    let stamp = |name: &str, unit, zone| {
        Series::new(name.into(), [0i64])
            .cast(&DataType::Datetime(unit, zone))
            .unwrap()
    };
    let span = |name: &str, unit| {
        Series::new(name.into(), [0i64])
            .cast(&DataType::Duration(unit))
            .unwrap()
    };
    let list = |name: &str, s: Series| Series::new(name.into(), [s]);
    let ints = list("ints", Series::new("".into(), [1i64, 2]));
    vec![
        Series::new("id".into(), [1i64]),
        Series::new("w".into(), [0.5f64]),
        Series::new("small".into(), [1u8]),
        Series::new("name".into(), ["a"]),
        days,
        stamp("naive", TimeUnit::Milliseconds, None),
        stamp("utc", TimeUnit::Microseconds, Some(TimeZone::UTC)),
        span("ms", TimeUnit::Milliseconds),
        span("ns", TimeUnit::Nanoseconds),
        ints.cast(&DataType::Array(Box::new(DataType::Int64), 2))
            .unwrap()
            .with_name("pair".into()),
        ints,
        list("words", Series::new("".into(), ["x"])),
    ]
}

fn picked(e: *mut Expr) -> PolarsResult<Vec<String>> {
    let schema = test_util::plan_of(mixed_columns())
        .select([built(e)])
        .collect_schema()?;
    Ok(schema.iter_names().map(|name| name.to_string()).collect())
}

fn check_picked(e: *mut Expr, names: &[&str]) {
    assert_eq!(picked(e).unwrap(), names);
}

fn refused(e: *mut Expr) -> String {
    assert!(e.is_null());
    recorded_error().expect("a recorded reason")
}

fn family(name: &str) -> *mut Expr {
    selector_dtype_family(str_block(name).as_ptr())
}

fn named(names: &[&str], strict: u8) -> *mut Expr {
    selector_by_name(str_list_block(names).as_ptr(), strict)
}

fn combined(op: &str, a: *mut Expr, b: *mut Expr) -> *mut Expr {
    let out = selector_combine(str_block(op).as_ptr(), a, b);
    expr_drop(a);
    expr_drop(b);
    out
}

#[test]
fn cols_keep_the_order_given_and_expand_patterns() {
    let cols = |names: &[&str]| expr_cols(str_list_block(names).as_ptr());
    check_picked(cols(&["w", "id"]), &["w", "id"]);
    check_picked(cols(&["^.*s$", "id"]), &["id", "ms", "ns", "ints", "words"]);
    let missing = picked(cols(&["id", "zz"])).unwrap_err().to_string();
    assert!(missing.contains("zz"), "{missing}");
}

#[test]
fn dtype_cols_pick_any_of_the_dtypes_in_schema_order() {
    let texts = [DataType::Float64, DataType::Int64].map(|t| dtype_to_text(&t));
    let texts: Vec<&str> = texts.iter().map(String::as_str).collect();
    let dtypes = str_list_block(&texts);
    check_picked(expr_dtype_cols(dtypes.as_ptr()), &["id", "w"]);
    let malformed = refused(expr_dtype_cols(str_list_block(&["?"]).as_ptr()));
    assert!(malformed.contains("malformed dtype text"), "{malformed}");
}

#[test]
fn exclude_takes_a_selector() {
    let (e, numeric) = (expr_all(), family("nested"));
    let kept = expr_exclude_selector(e, numeric);
    check_picked(
        kept,
        &[
            "id", "w", "small", "name", "day", "naive", "utc", "ms", "ns",
        ],
    );
    let plain = column("id");
    assert_eq!(
        refused(expr_exclude_selector(plain, numeric)),
        "exclude needs a multi-column expression"
    );
    for e in [e, numeric, plain] {
        expr_drop(e);
    }
}

#[test]
fn by_name_reads_no_pattern_and_may_miss() {
    check_picked(named(&["w", "id"], 1), &["w", "id"]);
    check_picked(named(&["^.*$", "id"], 0), &["id"]);
    assert!(picked(named(&["zz"], 1)).is_err());
}

#[test]
fn by_index_counts_from_either_end() {
    let at =
        |is: &[i64], strict| selector_by_index(is.as_ptr(), is.len(), strict);
    check_picked(at(&[-1, 0], 1), &["words", "id"]);
    check_picked(at(&[0, 99], 0), &["id"]);
    assert!(picked(at(&[99], 1)).is_err());
    assert_eq!(
        refused(selector_by_index(ptr::null(), 1, 1)),
        "indices are null"
    );
}

#[test]
fn matches_finds_a_pattern_anywhere_in_the_name() {
    check_picked(
        selector_matches(str_block("^n|d$").as_ptr()),
        &["id", "name", "naive", "ns"],
    );
}

#[test]
fn each_dtype_family_picks_its_dtypes() {
    let cases: [(&str, &[&str]); 13] = [
        ("integer", &["id", "small"]),
        ("unsigned-integer", &["small"]),
        ("signed-integer", &["id"]),
        ("float", &["w"]),
        ("numeric", &["id", "w", "small"]),
        ("decimal", &[]),
        ("temporal", &["day", "naive", "utc", "ms", "ns"]),
        ("enum", &[]),
        ("categorical", &[]),
        ("nested", &["pair", "ints", "words"]),
        ("struct", &[]),
        ("list", &["ints", "words"]),
        ("array", &["pair"]),
    ];
    for (name, want) in cases {
        assert_eq!(picked(family(name)).unwrap(), want, "{name}");
    }
    assert_eq!(refused(family("fruit")), "no dtype family fruit");
}

#[test]
fn list_and_array_take_an_inner_selector() {
    let none = ptr::null();
    let integer = family("integer");
    check_picked(selector_list(none), &["ints", "words"]);
    check_picked(selector_list(integer), &["ints"]);
    check_picked(selector_array(none, -1), &["pair"]);
    check_picked(selector_array(integer, 2), &["pair"]);
    check_picked(selector_array(integer, 3), &[]);
    let by_name = named(&["id"], 1);
    let reason = refused(selector_list(by_name));
    assert!(reason.contains("does not select by dtype"), "{reason}");
    expr_drop(by_name);
    expr_drop(integer);
}

#[test]
fn an_inner_intersection_is_not_an_exclusive_or() {
    let both = combined("intersection", family("numeric"), family("integer"));
    check_picked(selector_list(both), &["ints"]);
    expr_drop(both);
}

#[test]
fn datetime_and_duration_take_units_and_zones() {
    let datetime = |units, zones: &[&str], any, unset| {
        selector_datetime(units, str_list_block(zones).as_ptr(), any, unset)
    };
    check_picked(datetime(7, &[], 1, 1), &["naive", "utc"]);
    check_picked(datetime(7, &[], 1, 0), &["utc"]);
    check_picked(datetime(7, &[], 0, 1), &["naive"]);
    check_picked(datetime(7, &["UTC"], 0, 0), &["utc"]);
    check_picked(datetime(7, &["UTC"], 0, 1), &["naive", "utc"]);
    check_picked(datetime(7, &["Europe/Paris"], 0, 0), &[]);
    check_picked(datetime(4, &[], 1, 1), &["naive"]);
    check_picked(selector_duration(7), &["ms", "ns"]);
    check_picked(selector_duration(1), &["ns"]);
    assert_eq!(refused(selector_duration(8)), "no time units 8");
}

#[test]
fn combine_is_each_set_operation() {
    let cases: [(&str, &[&str]); 4] = [
        ("union", &["id", "w", "small", "name"]),
        ("intersection", &["id"]),
        ("difference", &["w", "small"]),
        ("symmetric-difference", &["w", "small", "name"]),
    ];
    for (op, want) in cases {
        let e = combined(op, family("numeric"), named(&["name", "id"], 1));
        assert_eq!(picked(e).unwrap(), want, "{op}");
    }
    check_picked(
        combined("union", family("float"), column("name")),
        &["w", "name"],
    );
    let reason = refused(combined("nand", family("float"), family("float")));
    assert_eq!(reason, "no set operation nand");
    let computed = selector_combine(
        str_block("union").as_ptr(),
        expr_all(),
        expr_lit_i32(1),
    );
    assert!(refused(computed).contains("is not a selector"));
}
