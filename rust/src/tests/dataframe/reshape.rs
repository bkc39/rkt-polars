use super::test_util::*;
use super::*;

/// Long-form table: id ∈ {1,2}, type ∈ {"x","y"}, value ∈ ints.
fn make_long() -> (*mut DataFrame, *mut Series, *mut Series, *mut Series) {
    let id = make_i32("id", &[1, 1, 2, 2]);
    let ty = make_str("type", &["x", "y", "x", "y"]);
    let v = make_i32("value", &[10, 11, 20, 21]);
    let df = make_df(&[id, ty, v]);
    (df, id, ty, v)
}

#[test]
fn pivot_with_first_agg() {
    let (df, id, ty, v) = make_long();
    let on_arr = str_list_block(&["type"]);
    let idx_arr = str_list_block(&["id"]);
    let val_arr = str_list_block(&["value"]);
    let out = dataframe_pivot_v2(
        df,
        on_arr.as_ptr(),
        idx_arr.as_ptr(),
        val_arr.as_ptr(),
        CompatPivotAgg::First as i32,
    );
    assert!(!out.is_null());
    // 2 unique ids x (id col + x col + y col) = 2 rows, 3 cols.
    assert_eq!(dataframe_height(out), 2);
    assert_eq!(dataframe_width(out), 3);
    dataframe_drop(out);
    dataframe_drop(df);
    series_drop(id);
    series_drop(ty);
    series_drop(v);
}

#[test]
fn pivot_unknown_agg_returns_null() {
    let (df, id, ty, v) = make_long();
    let on_arr = str_list_block(&["type"]);
    let idx_arr = str_list_block(&["id"]);
    let val_arr = str_list_block(&["value"]);
    let out = dataframe_pivot_v2(
        df,
        on_arr.as_ptr(),
        idx_arr.as_ptr(),
        val_arr.as_ptr(),
        999,
    );
    assert!(out.is_null());
    dataframe_drop(df);
    series_drop(id);
    series_drop(ty);
    series_drop(v);
}

#[test]
fn unpivot_melts_wide_to_long() {
    // Wide-form: id + a + b.
    let id = make_i32("id", &[1, 2]);
    let a = make_i32("a", &[10, 20]);
    let b = make_i32("b", &[100, 200]);
    let df = make_df(&[id, a, b]);
    let on = str_list_block(&["a", "b"]);
    let idx = str_list_block(&["id"]);
    let out = dataframe_unpivot_v2(df, on.as_ptr(), idx.as_ptr());
    assert!(!out.is_null());
    // 2 ids * 2 value columns -> 4 rows.
    assert_eq!(dataframe_height(out), 4);
    // Columns: id + "variable" + "value".
    assert_eq!(read_column_names(out), vec!["id", "variable", "value"]);
    dataframe_drop(out);
    dataframe_drop(df);
    series_drop(id);
    series_drop(a);
    series_drop(b);
}

#[test]
fn unpivot_with_no_on_melts_every_non_index_column() {
    let id = make_i32("id", &[1, 2]);
    let a = make_i32("a", &[10, 20]);
    let b = make_i32("b", &[100, 200]);
    let df = make_df(&[id, a, b]);
    let idx = str_list_block(&["id"]);
    let out = dataframe_unpivot_v2(df, ptr::null(), idx.as_ptr());
    assert!(!out.is_null());
    assert_eq!(dataframe_height(out), 4);
    assert_eq!(read_column_names(out), vec!["id", "variable", "value"]);
    dataframe_drop(out);
    dataframe_drop(df);
    series_drop(id);
    series_drop(a);
    series_drop(b);
}

#[test]
fn unpivot_only_melts_the_columns_named_or_none() {
    let id = make_i32("id", &[1, 2]);
    let a = make_i32("a", &[10, 20]);
    let df = make_df(&[id, a]);
    let on = str_list_block(&["a"]);
    let idx = str_list_block(&["id"]);
    for (on, height) in [(on.as_ptr(), 2), (ptr::null(), 0)] {
        let out = dataframe_unpivot_only(df, on, idx.as_ptr());
        assert_eq!(dataframe_height(out), height);
        assert_eq!(read_column_names(out), ["id", "variable", "value"]);
        dataframe_drop(out);
    }
    dataframe_drop(df);
    series_drop(id);
    series_drop(a);
}

#[test]
fn unpivot_unknown_column_returns_null() {
    let (df, id, ty, v) = make_long();
    let on = str_list_block(&["nope"]);
    let idx = str_list_block(&["id"]);
    let out = dataframe_unpivot_v2(df, on.as_ptr(), idx.as_ptr());
    assert!(out.is_null());
    dataframe_drop(df);
    series_drop(id);
    series_drop(ty);
    series_drop(v);
}

fn collected(plan: *mut LazyFrame) -> Result<DataFrame, String> {
    take_box(plan)
        .and_then(|mut lf| take_box(lazyframe_collect(&mut lf)))
        .ok_or_else(|| recorded_error().expect("a reason"))
}

fn exploded(
    lf: &LazyFrame,
    columns: &[Expr],
    empty_as_null: u8,
    keep_nulls: u8,
) -> Result<DataFrame, String> {
    let columns = expr_pointers(columns);
    collected(lazyframe_explode(
        lf,
        columns.as_ptr(),
        columns.len(),
        empty_as_null,
        keep_nulls,
    ))
}

fn unnested(
    lf: &LazyFrame,
    columns: &[Expr],
    separator: Option<&str>,
) -> Result<DataFrame, String> {
    let columns = expr_pointers(columns);
    let separator = separator.map(str_block);
    collected(lazyframe_unnest(
        lf,
        columns.as_ptr(),
        columns.len(),
        0,
        separator.as_ref().map_or(ptr::null(), |s| s.as_ptr()),
    ))
}

fn names(df: &DataFrame) -> Vec<&str> {
    df.get_column_names()
        .into_iter()
        .map(|name| name.as_str())
        .collect()
}

fn cells(df: &DataFrame, name: &str) -> Vec<Option<i64>> {
    i64_values(df.column(name).unwrap().as_materialized_series())
}

fn struct_of(name: &str, fields: &[Series], valid: &[u8]) -> Series {
    let fields: Vec<*const Series> =
        fields.iter().map(|field| field as *const Series).collect();
    let rows = valid.len();
    let out = series_new_struct(
        fields.as_ptr(),
        fields.len(),
        rows,
        valid.as_ptr(),
        rows,
    );
    take_box(out).expect("a struct").with_name(name.into())
}

/// A name, a struct whose second row is null, and a struct with no null.
fn people() -> LazyFrame {
    let home = [
        Series::new("city".into(), &["Oslo", "Rome"]),
        Series::new("zip".into(), [1i64, 2]),
    ];
    let place = [Series::new("x".into(), [3i64, 4])];
    plan_of(vec![
        Series::new("name".into(), &["Ann", "Bob"]),
        struct_of("home", &home, &[1, 0]),
        struct_of("place", &place, &[1, 1]),
    ])
}

#[test]
fn explode_takes_each_pair_of_flags() {
    let lf = plan_of(vec![
        Series::new("g".into(), [0i64, 1, 2, 3]),
        int_lists("v", &LIST_ROWS),
    ]);
    for (empty_as_null, keep_nulls, rows, values) in EXPLODED {
        let df = exploded(&lf, &[col("v")], empty_as_null, keep_nulls).unwrap();
        let flags = (empty_as_null, keep_nulls);
        assert_eq!(names(&df), ["g", "v"], "{flags:?}");
        assert_eq!(cells(&df, "g"), rows, "{flags:?}");
        assert_eq!(cells(&df, "v"), values, "{flags:?}");
    }
}

#[test]
fn explode_takes_several_columns_by_any_selector() {
    let lf = plan_of(vec![
        int_lists("v", &LIST_ROWS),
        Series::new("g".into(), [0i64, 1, 2, 3]),
        int_lists("w", &[Some(&[4, 5]), Some(&[]), None, Some(&[6])]),
    ]);
    let lists = DataType::List(Box::new(DataType::Int64));
    let selections = [
        vec![col("v"), col("w")],
        vec![col("w"), col("v"), col("w")],
        vec![col("^[vw]$")],
        vec![col("w"), col("^v$")],
        vec![dtype_col(&lists).as_selector().as_expr()],
        vec![(all() - by_name(["g"], true, false)).as_expr()],
    ];
    for columns in selections {
        let df = exploded(&lf, &columns, 1, 1).unwrap();
        assert_eq!(names(&df), ["v", "g", "w"], "{columns:?}");
        assert_eq!(cells(&df, "v"), EXPLODED[0].3, "{columns:?}");
        assert_eq!(cells(&df, "g"), EXPLODED[0].2, "{columns:?}");
        assert_eq!(
            cells(&df, "w"),
            [Some(4), Some(5), None, None, Some(6)],
            "{columns:?}"
        );
    }
}

#[test]
fn explode_reports_what_it_refuses() {
    let lf = plan_of(vec![
        Series::new("flat".into(), [0i64, 1]),
        int_lists("v", &[Some(&[1, 2]), None]),
        int_lists("short", &[Some(&[3]), None]),
    ]);
    let cases = [
        (vec![], "no columns provided in explode"),
        (vec![col("^none$")], "no columns provided in explode"),
        (vec![col("flat")], "i64"),
        (vec![col("v"), col("short")], "matching element counts"),
        (vec![col("v"), col("zz")], "zz"),
        (
            vec![col("v"), col("v").alias("q")],
            "expr `col(\"v\").alias(\"q\")` is not a selector",
        ),
    ];
    for (columns, reason) in cases {
        let got = exploded(&lf, &columns, 1, 1).unwrap_err();
        assert!(got.contains(reason), "{reason}: {got}");
    }
}

#[test]
fn explode_passes_a_flat_column_of_no_rows() {
    let lf = plan_of(vec![Series::new("flat".into(), Vec::<i64>::new())]);
    let df = exploded(&lf, &[col("flat")], 1, 1).unwrap();
    assert_eq!(names(&df), ["flat"]);
    assert_eq!(df.height(), 0);
}

#[test]
fn unnest_puts_the_fields_where_the_struct_was() {
    let df = unnested(&people(), &[col("home")], None).unwrap();
    assert_eq!(names(&df), ["name", "city", "zip", "place"]);
    assert_eq!(cells(&df, "zip"), [Some(1), None]);
    assert_eq!(df.column("city").unwrap().null_count(), 1);
}

#[test]
fn unnest_prefixes_the_fields_given_a_separator() {
    let cases = [
        ("_", ["name", "home_city", "home_zip", "place"]),
        ("", ["name", "homecity", "homezip", "place"]),
    ];
    for (separator, expected) in cases {
        let df = unnested(&people(), &[col("home")], Some(separator)).unwrap();
        assert_eq!(names(&df), expected);
    }
}

#[test]
fn unnest_takes_every_struct_without_reading_the_columns() {
    let lf = people();
    let df = collected(lazyframe_unnest(&lf, ptr::null(), 3, 1, ptr::null()));
    assert_eq!(names(&df.unwrap()), ["name", "city", "zip", "x"]);
    let flat = plan_of(vec![Series::new("n".into(), [1i64])]);
    let df = collected(lazyframe_unnest(&flat, ptr::null(), 0, 1, ptr::null()));
    assert_eq!(names(&df.unwrap()), ["n"]);
}

#[test]
fn unnest_of_no_columns_changes_nothing() {
    for columns in [vec![], vec![col("^none$")]] {
        let df = unnested(&people(), &columns, None).unwrap();
        assert_eq!(names(&df), ["name", "home", "place"]);
    }
}

#[test]
fn unnest_reports_what_it_refuses() {
    let cases = [
        (col("name"), "'name'"),
        (col("zz"), "zz"),
        (
            col("home").alias("q"),
            "expr `col(\"home\").alias(\"q\")` is not a selector",
        ),
    ];
    for (column, reason) in cases {
        let got = unnested(&people(), &[column], None).unwrap_err();
        assert!(got.contains(reason), "{reason}: {got}");
    }
    let clash = plan_of(vec![
        Series::new("x".into(), [1i64]),
        struct_of("s", &[Series::new("x".into(), [2i64])], &[1]),
    ]);
    let got = unnested(&clash, &[col("s")], None).unwrap_err();
    assert!(got.contains("'x'"), "{got}");
    let df = unnested(&clash, &[col("s")], Some(".")).unwrap();
    assert_eq!(names(&df), ["x", "s.x"]);
}

#[test]
fn unnest_refuses_a_malformed_separator() {
    let (lf, bad) = (people(), [2u64, 1]);
    let got = collected(lazyframe_unnest(&lf, ptr::null(), 0, 1, bad.as_ptr()));
    assert_eq!(got.unwrap_err(), StrError::Truncated.to_string());
}

type PlanVerb =
    fn(*const LazyFrame, *const *const Expr, usize) -> *mut LazyFrame;

const PLAN_VERBS: [(&str, PlanVerb); 2] = [
    ("lazyframe_explode", |lf, columns, n| {
        lazyframe_explode(lf, columns, n, 1, 1)
    }),
    ("lazyframe_unnest", |lf, columns, n| {
        lazyframe_unnest(lf, columns, n, 0, ptr::null())
    }),
];

#[test]
fn nested_plan_verbs_take_many_columns() {
    let lf = plan_of(vec![
        int_lists("v", &[Some(&[1, 2])]),
        struct_of("home", &[Series::new("zip".into(), [1i64])], &[1]),
    ]);
    let df = exploded(&lf, &vec![col("v"); 20_000], 1, 1).unwrap();
    assert_eq!(cells(&df, "v"), [Some(1), Some(2)]);
    let df = unnested(&lf, &vec![col("home"); 20_000], None).unwrap();
    assert_eq!(names(&df), ["v", "zip"]);
}

#[test]
fn nested_plan_verbs_report_a_null_argument() {
    let (lf, v) = (people(), col("home"));
    let lf: *const LazyFrame = &lf;
    let columns: [*const Expr; 2] = [&v, ptr::null()];
    let cases = [
        (ptr::null(), columns.as_ptr(), 1, "lazyframe is null"),
        (lf, ptr::null(), 1, "an expression is null"),
        (lf, columns.as_ptr(), 2, "an expression is null"),
    ];
    for (name, verb) in PLAN_VERBS {
        for (lf, columns, n, reason) in cases {
            set_last_error("stale");
            assert!(verb(lf, columns, n).is_null(), "{name}: {reason}");
            assert_eq!(recorded_error().as_deref(), Some(reason), "{name}");
        }
    }
}

#[test]
fn nested_plan_verbs_clear_a_stale_reason() {
    let (lf, v) = (people(), col("home"));
    let columns: [*const Expr; 1] = [&v];
    for (name, verb) in PLAN_VERBS {
        set_last_error("stale");
        assert!(take_box(verb(&lf, columns.as_ptr(), 1)).is_some(), "{name}");
        assert_eq!(recorded_error(), None, "{name}");
    }
}

fn int_list_column(name: &str, rows: &[Option<&[i64]>]) -> Series {
    let rows: Vec<Option<Series>> = rows
        .iter()
        .map(|row| row.map(|cells| Series::new("".into(), cells)))
        .collect();
    Series::new(name.into(), rows)
}

#[test]
fn explode_refuses_a_null_beside_an_empty_list_when_one_flag_is_off() {
    let lf = plan_of(vec![
        Series::new("g".into(), [1i64, 2, 3]),
        int_list_column("a", &[None, Some(&[1]), Some(&[])]),
        int_list_column("b", &[Some(&[]), Some(&[7]), None]),
    ]);
    let columns = [col("a"), col("b")];
    for (empty_as_null, keep_nulls) in [(0, 1), (1, 0)] {
        let reason =
            exploded(&lf, &columns, empty_as_null, keep_nulls).unwrap_err();
        assert!(reason.contains("matching element counts"), "{reason}");
    }
    let df = exploded(&lf, &columns, 1, 1).unwrap();
    assert_eq!(cells(&df, "g"), [Some(1), Some(2), Some(3)]);
    let df = exploded(&lf, &columns, 0, 0).unwrap();
    assert_eq!(cells(&df, "g"), [Some(2)]);
    assert_eq!(cells(&df, "a"), [Some(1)]);
    assert_eq!(cells(&df, "b"), [Some(7)]);
}

#[test]
fn explode_keeps_the_row_of_a_width0_array_under_each_flag() {
    let width0 = DataType::Array(Box::new(DataType::Int64), 0);
    let empty: &[i64] = &[];
    let cases: [([Option<&[i64]>; 3], [&[i64]; 4]); 2] = [
        (
            [Some(empty), None, Some(empty)],
            [&[1, 2, 3], &[1, 3], &[2], &[]],
        ),
        ([None, Some(empty), None], [&[1, 2, 3], &[2], &[1, 3], &[]]),
    ];
    for (rows, wants) in cases {
        let v = int_list_column("v", &rows).cast(&width0).unwrap();
        let lf = plan_of(vec![Series::new("g".into(), [1i64, 2, 3]), v]);
        for ((empty_as_null, keep_nulls), want) in
            [(1, 1), (1, 0), (0, 1), (0, 0)].into_iter().zip(wants)
        {
            let df =
                exploded(&lf, &[col("v")], empty_as_null, keep_nulls).unwrap();
            let want: Vec<Option<i64>> =
                want.iter().copied().map(Some).collect();
            assert_eq!(
                cells(&df, "g"),
                want,
                "{rows:?} {empty_as_null} {keep_nulls}"
            );
        }
    }
}
