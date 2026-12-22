use super::test_util::*;
use super::*;

type Row = Option<&'static [Option<i64>]>;
type Rows = Vec<Option<Vec<Option<i64>>>>;

const ROWS: [Row; 4] = [
    Some(&[Some(3), Some(1), None]),
    Some(&[Some(2), Some(2), Some(5)]),
    None,
    Some(&[None, None, None]),
];

const WIDE: [Row; 2] = [
    Some(&[Some(1), Some(2), Some(3)]),
    Some(&[Some(4), Some(5), Some(6)]),
];

const TAGS: [Option<&[Option<&str>]>; 4] = [
    Some(&[Some("b"), Some("a")]),
    Some(&[Some("c"), None]),
    None,
    Some(&[None, None]),
];

fn int_array(width: usize) -> DataType {
    DataType::Array(Box::new(DataType::Int64), width)
}

fn int_list() -> DataType {
    DataType::List(Box::new(DataType::Int64))
}

fn int_arrays(rows: &[Row], width: usize) -> Series {
    let lists: Vec<Option<Series>> = rows
        .iter()
        .map(|row| row.map(|cells| Series::new(PlSmallStr::EMPTY, cells)))
        .collect();
    Series::new("v".into(), lists)
        .cast(&int_array(width))
        .unwrap()
}

fn v() -> Series {
    int_arrays(&ROWS, 3)
}

fn tags() -> Series {
    let lists: Vec<Option<Series>> = TAGS
        .iter()
        .map(|row| row.map(|cells| Series::new(PlSmallStr::EMPTY, cells)))
        .collect();
    Series::new("v".into(), lists)
        .cast(&DataType::Array(Box::new(DataType::String), 2))
        .unwrap()
}

/// `v` beside an index column, a length column and an item column.
fn indexed() -> Vec<Series> {
    vec![
        v(),
        Series::new("i".into(), [0i64, -1, 0, 5]),
        Series::new("n".into(), [Some(2i64), Some(1), Some(1), None]),
        Series::new("k".into(), [Some(3i64), Some(2), Some(1), None]),
    ]
}

/// The rows of an Int64 List or Array series.
fn int_rows(s: &Series) -> Rows {
    let lists = s.cast(&int_list()).unwrap();
    let lists = lists.list().unwrap();
    (0..lists.len())
        .map(|i| lists.get_as_series(i).map(|cells| i64_values(&cells)))
        .collect()
}

fn rows_of(rows: &[Row]) -> Rows {
    rows.iter()
        .map(|row| row.map(|cells| cells.to_vec()))
        .collect()
}

fn assert_cells(
    columns: Vec<Series>,
    e: *mut Expr,
    dtype: DataType,
    want: &[Row],
) {
    let e = built(e);
    let out = selected(columns, e.clone());
    assert_eq!(out.name().as_str(), "v", "{e}");
    assert_eq!(out.dtype(), &dtype, "{e}");
    assert_eq!(int_rows(&out), rows_of(want), "{e}");
}

fn assert_ints(e: *mut Expr, want: [Option<i64>; 4]) {
    let e = built(e);
    let out = selected(indexed(), e.clone());
    assert_eq!(out.name().as_str(), "v", "{e}");
    let out = out.cast(&DataType::Int64).unwrap();
    assert_eq!(i64_values(&out), want, "{e}");
}

fn assert_bools(e: *mut Expr, want: [Option<bool>; 4]) {
    let e = built(e);
    let out = selected(indexed(), e.clone());
    let got: Vec<Option<bool>> = out.bool().unwrap().iter().collect();
    assert_eq!(got, want, "{e}");
}

fn assert_joined(e: *mut Expr, want: [Option<&str>; 4]) {
    let e = built(e);
    let out = selected(vec![tags()], e.clone());
    let got: Vec<Option<&str>> = out.str().unwrap().iter().collect();
    assert_eq!(got, want, "{e}");
}

/// The reason a plan running `e` on `columns` fails with.
fn failure(columns: Vec<Series>, e: *mut Expr) -> String {
    plan_of(columns)
        .select([built(e)])
        .collect()
        .unwrap_err()
        .to_string()
}

fn arr(e: &Expr) -> ArrayNameSpace {
    e.clone().arr()
}

fn options(descending: bool, nulls_last: bool) -> SortOptions {
    SortOptions::default()
        .with_order_descending(descending)
        .with_nulls_last(nulls_last)
}

type Call = fn([*const Expr; 3]) -> *mut Expr;

/// Each entry that takes expressions, with the names it gives them.
const ENTRIES: [(&str, &[&str], Call); 15] = [
    ("expr_arr_len", &["expr"], |[e, _, _]| expr_arr_len(e)),
    ("expr_arr_sum", &["expr"], |[e, _, _]| expr_arr_sum(e)),
    ("expr_arr_mean", &["expr"], |[e, _, _]| expr_arr_mean(e)),
    ("expr_arr_min", &["expr"], |[e, _, _]| expr_arr_min(e)),
    ("expr_arr_max", &["expr"], |[e, _, _]| expr_arr_max(e)),
    ("expr_arr_to_list", &["expr"], |[e, _, _]| {
        expr_arr_to_list(e)
    }),
    ("expr_arr_get", &["expr", "index"], |[e, i, _]| {
        expr_arr_get(e, i, 1)
    }),
    (
        "expr_arr_slice",
        &["expr", "offset", "length"],
        |[e, offset, length]| expr_arr_slice(e, offset, length, 0),
    ),
    ("expr_arr_tail", &["expr", "n"], |[e, n, _]| {
        expr_arr_tail(e, n, 0)
    }),
    ("expr_arr_contains", &["expr", "item"], |[e, item, _]| {
        expr_arr_contains(e, item, 1)
    }),
    ("expr_arr_sort", &["expr"], |[e, _, _]| {
        expr_arr_sort(e, 0, 0)
    }),
    ("expr_arr_join", &["expr", "separator"], |[e, sep, _]| {
        expr_arr_join(e, sep, 1)
    }),
    ("expr_arr_eval", &["expr", "evaluation"], |[e, f, _]| {
        expr_arr_eval(e, f, 0)
    }),
    ("expr_arr_agg", &["expr", "evaluation"], |[e, f, _]| {
        expr_arr_agg(e, f)
    }),
    ("expr_list_to_array", &["expr"], |[e, _, _]| {
        expr_list_to_array(e, 2)
    }),
];

#[test]
fn array_entries_report_each_null_argument() {
    let x = col("x");
    let x: *const Expr = &x;
    for (name, arguments, call) in ENTRIES {
        for (i, argument) in arguments.iter().enumerate() {
            let mut exprs = [x; 3];
            exprs[i] = ptr::null();
            set_last_error("stale");
            assert!(call(exprs).is_null(), "{name}: {argument}");
            assert_eq!(
                recorded_error(),
                Some(format!("{argument} is null")),
                "{name}"
            );
        }
    }
}

#[test]
fn array_entries_clear_a_stale_reason() {
    let x = col("x");
    let x: *const Expr = &x;
    for (name, _, call) in ENTRIES {
        set_last_error("stale");
        assert!(take_box(call([x; 3])).is_some(), "{name}");
        assert_eq!(recorded_error(), None, "{name}");
    }
}

#[test]
fn array_entries_build_their_polars_method() {
    let (v, a, b) = (col("v"), col("a"), col("b"));
    for (got, want) in [
        (expr_arr_len(&v), arr(&v).len()),
        (expr_arr_sum(&v), arr(&v).sum()),
        (expr_arr_mean(&v), arr(&v).mean()),
        (expr_arr_min(&v), arr(&v).min()),
        (expr_arr_max(&v), arr(&v).max()),
        (expr_arr_to_list(&v), arr(&v).to_list()),
        (expr_arr_agg(&v, &a), arr(&v).agg(a.clone())),
        (
            expr_arr_slice(&v, &a, &b, 0),
            arr(&v).slice(a.clone(), b.clone(), false).unwrap(),
        ),
        (
            expr_arr_slice(&v, &lit(1i64), &lit(2i64), 1),
            arr(&v).slice(lit(1i64), lit(2i64), true).unwrap(),
        ),
        (
            expr_arr_tail(&v, &a, 0),
            arr(&v).tail(a.clone(), false).unwrap(),
        ),
        (
            expr_arr_tail(&v, &lit(2i64), 1),
            arr(&v).tail(lit(2i64), true).unwrap(),
        ),
        (expr_list_to_array(&v, 3), v.clone().list().to_array(3)),
    ] {
        assert_eq!(built(got), want);
    }
}

#[test]
fn array_entries_pass_their_flags() {
    let (v, a) = (col("v"), col("a"));
    for (flag, on) in [(0, false), (1, true)] {
        for (got, want) in [
            (expr_arr_get(&v, &a, flag), arr(&v).get(a.clone(), on)),
            (
                expr_arr_contains(&v, &a, flag),
                arr(&v).contains(a.clone(), on),
            ),
            (expr_arr_join(&v, &a, flag), arr(&v).join(a.clone(), on)),
            (expr_arr_eval(&v, &a, flag), arr(&v).eval(a.clone(), on)),
            (expr_arr_sort(&v, flag, 0), arr(&v).sort(options(on, false))),
            (expr_arr_sort(&v, 0, flag), arr(&v).sort(options(false, on))),
        ] {
            assert_eq!(built(got), want);
        }
    }
}

#[test]
fn a_column_offset_or_length_with_as_array_is_refused_when_built() {
    let calls: [(fn() -> *mut Expr, &str); 3] = [
        (
            || expr_arr_slice(&col("v"), &col("a"), &lit(1i64), 1),
            "Offset",
        ),
        (
            || expr_arr_slice(&col("v"), &lit(0i64), &col("a"), 1),
            "Length",
        ),
        (|| expr_arr_tail(&col("v"), &col("a"), 1), "Offset"),
    ];
    for (call, part) in calls {
        assert!(call().is_null(), "{part}");
        let reason = recorded_error().unwrap_or_default();
        let want = format!("{part} must be a constant `i64` value");
        assert!(reason.contains(&want), "{reason}");
    }
}

#[test]
fn array_reductions_give_one_value_per_array() {
    let v = col("v");
    assert_ints(expr_arr_len(&v), [Some(3), Some(3), None, Some(3)]);
    assert_ints(expr_arr_sum(&v), [Some(4), Some(9), None, Some(0)]);
    assert_ints(expr_arr_min(&v), [Some(1), Some(2), None, None]);
    assert_ints(expr_arr_max(&v), [Some(3), Some(5), None, None]);
    let mean = selected(indexed(), built(expr_arr_mean(&v)));
    let mean: Vec<Option<f64>> = mean.f64().unwrap().iter().collect();
    assert_eq!(mean, [Some(2.0), Some(3.0), None, None]);
}

#[test]
fn array_get_reads_an_index_or_a_column_of_them() {
    let v = col("v");
    assert_ints(
        expr_arr_get(&v, &lit(1i64), 1),
        [Some(1), Some(2), None, None],
    );
    assert_ints(expr_arr_get(&v, &lit(3i64), 1), [None; 4]);
    assert_ints(
        expr_arr_get(&v, &col("i"), 1),
        [Some(3), Some(5), None, None],
    );
    // A null index gives a null row, not an out-of-bounds error.
    assert_ints(expr_arr_get(&v, &col("n"), 0), [None, Some(2), None, None]);
    assert_ints(expr_arr_get(&v, &lit(i64::MIN), 1), [None; 4]);
    for index in [lit(3i64), col("i")] {
        let reason = failure(indexed(), expr_arr_get(&v, &index, 0));
        assert!(reason.contains("out of bounds"), "{reason}");
    }
}

#[test]
fn array_get_of_a_null_index_on_a_full_row_is_null() {
    let (v, i) = (col("v"), col("i"));
    let frame = || {
        vec![
            int_arrays(&WIDE, 3),
            Series::new("i".into(), [None, Some(1i64)]),
        ]
    };
    let got = selected(frame(), built(expr_arr_get(&v, &i, 0)));
    assert_eq!(i64_values(&got), [None, Some(5)]);
    let past_i64 = || {
        vec![
            int_arrays(&WIDE[..1], 3),
            Series::new("i".into(), [u64::MAX]),
        ]
    };
    let reason = failure(past_i64(), expr_arr_get(&v, &i, 0));
    assert!(reason.contains("out of bounds"), "{reason}");
    let got = selected(past_i64(), built(expr_arr_get(&v, &i, 1)));
    assert_eq!(i64_values(&got), [None]);
}

#[test]
fn array_slice_and_tail_give_lists() {
    let (v, i, n) = (col("v"), col("i"), col("n"));
    assert_cells(
        indexed(),
        expr_arr_slice(&v, &lit(0i64), &lit(2i64), 0),
        int_list(),
        &[
            Some(&[Some(3), Some(1)]),
            Some(&[Some(2), Some(2)]),
            None,
            Some(&[None, None]),
        ],
    );
    assert_cells(
        indexed(),
        expr_arr_tail(&v, &lit(2i64), 0),
        int_list(),
        &[
            Some(&[Some(1), None]),
            Some(&[Some(2), Some(5)]),
            None,
            Some(&[None, None]),
        ],
    );
    assert_cells(
        indexed(),
        expr_arr_slice(&v, &lit(-2i64), &lit(1i64), 0),
        int_list(),
        &[Some(&[Some(1)]), Some(&[Some(2)]), None, Some(&[None])],
    );
    assert_cells(
        indexed(),
        expr_arr_slice(&v, &i, &n, 0),
        int_list(),
        &[Some(&[Some(3), Some(1)]), Some(&[Some(5)]), None, None],
    );
    assert_cells(
        indexed(),
        expr_arr_tail(&v, &n, 0),
        int_list(),
        &[Some(&[Some(1), None]), Some(&[Some(5)]), None, None],
    );
}

#[test]
fn array_slice_and_tail_as_array_give_arrays() {
    let wide = || vec![int_arrays(&WIDE, 3)];
    let v = col("v");
    assert_cells(
        wide(),
        expr_arr_slice(&v, &lit(0i64), &lit(2i64), 1),
        int_array(2),
        &[Some(&[Some(1), Some(2)]), Some(&[Some(4), Some(5)])],
    );
    assert_cells(
        wide(),
        expr_arr_slice(&v, &lit(1i64), &lit(i64::MAX), 1),
        int_array(2),
        &[Some(&[Some(2), Some(3)]), Some(&[Some(5), Some(6)])],
    );
    assert_cells(
        wide(),
        expr_arr_tail(&v, &lit(1i64), 1),
        int_array(1),
        &[Some(&[Some(3)]), Some(&[Some(6)])],
    );
}

#[test]
fn array_contains_finds_a_null_only_when_nulls_are_equal() {
    let v = col("v");
    let (yes, no) = (Some(true), Some(false));
    for flag in [0, 1] {
        let two = expr_arr_contains(&v, &lit(2i64), flag);
        assert_bools(two, [no, yes, None, no]);
    }
    assert_bools(expr_arr_contains(&v, &col("k"), 1), [yes, yes, None, yes]);
    let null = lit(Null {});
    assert_bools(expr_arr_contains(&v, &null, 1), [yes, no, None, yes]);
    assert_bools(expr_arr_contains(&v, &null, 0), [None; 4]);
}

#[test]
fn array_sort_keeps_the_width() {
    let v = col("v");
    let nulls: Row = Some(&[None, None, None]);
    assert_cells(
        indexed(),
        expr_arr_sort(&v, 0, 0),
        int_array(3),
        &[
            Some(&[None, Some(1), Some(3)]),
            Some(&[Some(2), Some(2), Some(5)]),
            None,
            nulls,
        ],
    );
    assert_cells(
        indexed(),
        expr_arr_sort(&v, 1, 1),
        int_array(3),
        &[
            Some(&[Some(3), Some(1), None]),
            Some(&[Some(5), Some(2), Some(2)]),
            None,
            nulls,
        ],
    );
}

#[test]
fn array_join_skips_nulls_or_gives_null() {
    let v = col("v");
    assert_joined(
        expr_arr_join(&v, &lit("-"), 1),
        [Some("b-a"), Some("c"), None, Some("")],
    );
    assert_joined(
        expr_arr_join(&v, &lit("-"), 0),
        [Some("b-a"), None, None, None],
    );
}

#[test]
fn array_eval_keeps_the_width_unless_given_a_list() {
    let v = col("v");
    let e = built(expr_element());
    assert_cells(
        indexed(),
        expr_arr_eval(&v, &(e.clone() * lit(2i64)), 0),
        int_array(3),
        &[
            Some(&[Some(6), Some(2), None]),
            Some(&[Some(4), Some(4), Some(10)]),
            None,
            Some(&[None, None, None]),
        ],
    );
    assert_cells(
        indexed(),
        expr_arr_eval(&v, &e.clone().sum(), 1),
        int_list(),
        &[Some(&[Some(4)]), Some(&[Some(9)]), None, Some(&[Some(0)])],
    );
    let reason = failure(indexed(), expr_arr_eval(&v, &e.clone().sum(), 0));
    assert!(reason.contains("non-length preserving"), "{reason}");
}

#[test]
fn array_agg_gives_a_value_per_array() {
    let v = col("v");
    let e = built(expr_element());
    assert_ints(
        expr_arr_agg(&v, &e.n_unique()),
        [Some(3), Some(2), None, Some(1)],
    );
}

#[test]
fn array_to_list_keeps_the_cells() {
    assert_cells(indexed(), expr_arr_to_list(&col("v")), int_list(), &ROWS);
}

#[test]
fn list_to_array_fixes_the_width() {
    let rows: [Option<&[i64]>; 3] = [Some(&[1, 2]), None, Some(&[3, 4])];
    let lists = || vec![int_lists("v", &rows)];
    let v = col("v");
    assert_cells(
        lists(),
        expr_list_to_array(&v, 2),
        int_array(2),
        &[Some(&[Some(1), Some(2)]), None, Some(&[Some(3), Some(4)])],
    );
    let reason = failure(lists(), expr_list_to_array(&v, 3));
    assert!(reason.contains("specified width 3"), "{reason}");
    let empty: [Option<&[i64]>; 2] = [Some(&[]), None];
    let out = selected(
        vec![int_lists("v", &empty)],
        built(expr_list_to_array(&v, 0)),
    );
    assert_eq!(out.dtype(), &int_array(0));
    assert_eq!((out.len(), out.null_count()), (2, 1));
}
