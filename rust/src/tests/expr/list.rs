use super::test_util::*;
use super::*;
use polars::series::ops::NullBehavior::{Drop, Ignore};

type Row = Option<&'static [Option<i64>]>;

const ROWS: [Row; 4] = [
    Some(&[Some(3), Some(1), None, Some(3)]),
    Some(&[]),
    None,
    Some(&[Some(2)]),
];

const BOOLS: [Option<&[Option<bool>]>; 5] = [
    Some(&[Some(true), Some(false)]),
    Some(&[Some(false)]),
    Some(&[]),
    None,
    Some(&[None]),
];

const TAGS: [Option<&[Option<&str>]>; 5] = [
    Some(&[Some("b"), Some("a"), Some("b")]),
    Some(&[Some("c"), None]),
    None,
    Some(&[]),
    Some(&[None]),
];

fn lists(rows: Vec<Option<Series>>) -> Series {
    Series::new("v".into(), rows)
}

fn v() -> Series {
    lists(
        ROWS.iter()
            .map(|row| row.map(|cells| Series::new(PlSmallStr::EMPTY, cells)))
            .collect(),
    )
}

fn bools() -> Series {
    lists(
        BOOLS
            .iter()
            .map(|row| row.map(|cells| Series::new(PlSmallStr::EMPTY, cells)))
            .collect(),
    )
}

fn tags() -> Series {
    lists(
        TAGS.iter()
            .map(|row| row.map(|cells| Series::new(PlSmallStr::EMPTY, cells)))
            .collect(),
    )
}

/// The first `rows` rows of `v`.
fn v_of(rows: usize) -> Series {
    v().slice(0, rows)
}

/// `v` beside an index column and a length column.
fn indexed() -> Vec<Series> {
    vec![
        v(),
        Series::new("i".into(), [0i64, 0, 0, -1]),
        Series::new("n".into(), [Some(2i64), Some(1), Some(1), None]),
    ]
}

fn int_rows(s: &Series) -> Vec<Option<Vec<Option<i64>>>> {
    let lists = s.list().unwrap();
    (0..lists.len())
        .map(|i| lists.get_as_series(i).map(|cells| i64_values(&cells)))
        .collect()
}

fn assert_rows(e: *mut Expr, want: [Row; 4]) {
    let e = built(e);
    let out = selected(indexed(), e.clone());
    let want: Vec<_> = want
        .iter()
        .map(|row| row.map(|cells| cells.to_vec()))
        .collect();
    assert_eq!(out.name().as_str(), "v", "{e}");
    assert_eq!(
        out.dtype(),
        &DataType::List(Box::new(DataType::Int64)),
        "{e}"
    );
    assert_eq!(int_rows(&out), want, "{e}");
}

fn assert_ints(e: *mut Expr, want: [Option<i64>; 4]) {
    let e = built(e);
    let out = selected(indexed(), e.clone());
    assert_eq!(out.name().as_str(), "v", "{e}");
    let out = out.cast(&DataType::Int64).unwrap();
    assert_eq!(i64_values(&out), want, "{e}");
}

fn assert_bools<const N: usize>(
    column: Series,
    e: *mut Expr,
    want: [Option<bool>; N],
) {
    let e = built(e);
    let out = selected(vec![column], e.clone());
    let got: Vec<Option<bool>> = out.bool().unwrap().iter().collect();
    assert_eq!(got, want, "{e}");
}

fn assert_joined(e: *mut Expr, want: [Option<&str>; 5]) {
    let e = built(e);
    let out = selected(vec![tags()], e.clone());
    let got: Vec<Option<&str>> = out.str().unwrap().iter().collect();
    assert_eq!(got, want, "{e}");
}

fn list(e: &Expr) -> ListNameSpace {
    e.clone().list()
}

fn options(descending: bool, nulls_last: bool) -> SortOptions {
    SortOptions::default()
        .with_order_descending(descending)
        .with_nulls_last(nulls_last)
}

type Call = fn([*const Expr; 3]) -> *mut Expr;

/// Each entry that takes expressions, with the names it gives them.
const ENTRIES: [(&str, &[&str], Call); 24] = [
    ("expr_list_eval", &["expr", "evaluation"], |[e, f, _]| {
        expr_list_eval(e, f)
    }),
    ("expr_list_agg", &["expr", "evaluation"], |[e, f, _]| {
        expr_list_agg(e, f)
    }),
    ("expr_list_len", &["expr"], |[e, _, _]| expr_list_len(e)),
    ("expr_list_sum", &["expr"], |[e, _, _]| expr_list_sum(e)),
    ("expr_list_mean", &["expr"], |[e, _, _]| expr_list_mean(e)),
    ("expr_list_min", &["expr"], |[e, _, _]| expr_list_min(e)),
    ("expr_list_max", &["expr"], |[e, _, _]| expr_list_max(e)),
    ("expr_list_median", &["expr"], |[e, _, _]| {
        expr_list_median(e)
    }),
    ("expr_list_std", &["expr"], |[e, _, _]| expr_list_std(e, 1)),
    ("expr_list_var", &["expr"], |[e, _, _]| expr_list_var(e, 1)),
    ("expr_list_arg_min", &["expr"], |[e, _, _]| {
        expr_list_arg_min(e)
    }),
    ("expr_list_arg_max", &["expr"], |[e, _, _]| {
        expr_list_arg_max(e)
    }),
    ("expr_list_shift", &["expr", "n"], |[e, n, _]| {
        expr_list_shift(e, n)
    }),
    ("expr_list_diff", &["expr"], |[e, _, _]| {
        expr_list_diff(e, 1, 0)
    }),
    ("expr_list_item", &["expr"], |[e, _, _]| {
        expr_list_item(e, 0)
    }),
    ("expr_list_get", &["expr", "index"], |[e, i, _]| {
        expr_list_get(e, i, 1)
    }),
    (
        "expr_list_slice",
        &["expr", "offset", "length"],
        |[e, offset, length]| expr_list_slice(e, offset, length),
    ),
    ("expr_list_tail", &["expr", "n"], |[e, n, _]| {
        expr_list_tail(e, n)
    }),
    ("expr_list_contains", &["expr", "item"], |[e, item, _]| {
        expr_list_contains(e, item, 1)
    }),
    ("expr_list_sort", &["expr"], |[e, _, _]| {
        expr_list_sort(e, 0, 0)
    }),
    ("expr_list_join", &["expr", "separator"], |[e, sep, _]| {
        expr_list_join(e, sep, 1)
    }),
    ("expr_unique", &["expr"], |[e, _, _]| expr_unique(e, 1)),
    ("expr_bool_any", &["expr"], |[e, _, _]| expr_bool_any(e, 1)),
    ("expr_bool_all", &["expr"], |[e, _, _]| expr_bool_all(e, 1)),
];

#[test]
fn list_entries_report_each_null_argument() {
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
fn list_entries_clear_a_stale_reason() {
    let x = col("x");
    let x: *const Expr = &x;
    for (name, _, call) in ENTRIES {
        set_last_error("stale");
        assert!(take_box(call([x; 3])).is_some(), "{name}");
        assert_eq!(recorded_error(), None, "{name}");
    }
    set_last_error("stale");
    assert!(take_box(expr_element()).is_some());
    assert_eq!(recorded_error(), None);
}

#[test]
fn list_entries_build_their_polars_method() {
    let (v, a, b) = (col("v"), col("a"), col("b"));
    for (got, want) in [
        (expr_element(), element()),
        (expr_list_eval(&v, &a), list(&v).eval(a.clone())),
        (expr_list_agg(&v, &a), list(&v).agg(a.clone())),
        (expr_list_len(&v), list(&v).len()),
        (expr_list_sum(&v), list(&v).sum()),
        (expr_list_mean(&v), list(&v).mean()),
        (expr_list_min(&v), list(&v).min()),
        (expr_list_max(&v), list(&v).max()),
        (
            expr_list_slice(&v, &a, &b),
            list(&v).slice(a.clone(), b.clone()),
        ),
        (expr_list_tail(&v, &a), list(&v).tail(a.clone())),
        (expr_list_median(&v), list(&v).median()),
        (expr_list_std(&v, 0), list(&v).std(0)),
        (expr_list_std(&v, 1), list(&v).std(1)),
        (expr_list_var(&v, 0), list(&v).var(0)),
        (expr_list_var(&v, 1), list(&v).var(1)),
        (expr_list_arg_min(&v), list(&v).arg_min()),
        (expr_list_arg_max(&v), list(&v).arg_max()),
        (expr_list_shift(&v, &a), list(&v).shift(a.clone())),
        (expr_list_diff(&v, 2, 0), list(&v).diff(2, Ignore)),
        (expr_list_diff(&v, -2, 1), list(&v).diff(-2, Drop)),
    ] {
        assert_eq!(built(got), want);
    }
}

#[test]
fn list_entries_pass_their_flags() {
    let (v, a) = (col("v"), col("a"));
    for (flag, on) in [(0, false), (1, true)] {
        for (got, want) in [
            (expr_list_get(&v, &a, flag), list(&v).get(a.clone(), on)),
            (
                expr_list_contains(&v, &a, flag),
                list(&v).contains(a.clone(), on),
            ),
            (expr_list_join(&v, &a, flag), list(&v).join(a.clone(), on)),
            (
                expr_list_sort(&v, flag, 0),
                list(&v).sort(options(on, false)),
            ),
            (
                expr_list_sort(&v, 0, flag),
                list(&v).sort(options(false, on)),
            ),
            (expr_list_item(&v, flag), list(&v).agg(element().item(on))),
            (expr_bool_any(&v, flag), v.clone().any(on)),
            (expr_bool_all(&v, flag), v.clone().all(on)),
        ] {
            assert_eq!(built(got), want);
        }
    }
    assert_eq!(built(expr_unique(&v, 0)), v.clone().unique());
    assert_eq!(built(expr_unique(&v, 1)), v.clone().unique_stable());
}

#[test]
fn list_reductions_give_one_value_per_list() {
    let v = col("v");
    assert_ints(expr_list_len(&v), [Some(4), Some(0), None, Some(1)]);
    assert_ints(expr_list_sum(&v), [Some(7), Some(0), None, Some(2)]);
    assert_ints(expr_list_min(&v), [Some(1), None, None, Some(2)]);
    assert_ints(expr_list_max(&v), [Some(3), None, None, Some(2)]);
    let mean = selected(indexed(), built(expr_list_mean(&v)));
    let mean: Vec<Option<f64>> = mean.f64().unwrap().iter().collect();
    assert_eq!(mean, [Some(7.0 / 3.0), None, None, Some(2.0)]);
}

#[test]
fn list_get_reads_an_index_or_a_column_of_them() {
    let v = col("v");
    let want = [Some(3), None, None, Some(2)];
    for index in [lit(0i64), lit(-1i64), col("i")] {
        assert_ints(expr_list_get(&v, &index, 1), want);
    }
    let strict = built(expr_list_get(&v, &lit(0i64), 0));
    let reason = plan_of(indexed())
        .select([strict])
        .collect()
        .unwrap_err()
        .to_string();
    assert!(reason.contains("get index is out of bounds"), "{reason}");
}

#[test]
fn list_slice_and_tail_cut_each_list() {
    let (v, i, n) = (col("v"), col("i"), col("n"));
    let head: Row = Some(&[Some(3), Some(1)]);
    let tail: Row = Some(&[None, Some(3)]);
    let empty: Row = Some(&[]);
    let two: Row = Some(&[Some(2)]);
    assert_rows(
        expr_list_slice(&v, &lit(0i64), &lit(2i64)),
        [head, empty, None, two],
    );
    assert_rows(
        expr_list_slice(&v, &lit(-2i64), &lit(1i64)),
        [Some(&[None]), empty, None, empty],
    );
    assert_rows(expr_list_slice(&v, &i, &n), [head, empty, None, None]);
    assert_rows(expr_list_tail(&v, &lit(2i64)), [tail, empty, None, two]);
    assert_rows(expr_list_tail(&v, &n), [tail, empty, None, None]);
}

#[test]
fn a_null_offset_or_length_gives_a_null_row_in_any_frame() {
    let (v, i, n) = (col("v"), col("i"), col("n"));
    let null = lit(Null {}).cast(DataType::Int64);
    let of_null = [
        expr_list_slice(&v, &lit(0i64), &n),
        expr_list_slice(&v, &i, &lit(1i64)),
        expr_list_slice(&v, &i, &n),
        expr_list_tail(&v, &n),
        expr_list_slice(&v, &lit(0i64), &null),
        expr_list_slice(&v, &null, &lit(1i64)),
    ]
    .map(built);
    for rows in 0..4 {
        let nulls = Series::full_null("i".into(), rows, &DataType::Int64);
        let frame =
            vec![v_of(rows), nulls.clone(), nulls.with_name("n".into())];
        for e in &of_null {
            let out = selected(frame.clone(), e.clone());
            assert_eq!(out.dtype(), frame[0].dtype(), "{rows} rows: {e}");
            assert_eq!(int_rows(&out), vec![None; rows], "{rows} rows: {e}");
        }
    }
}

#[test]
fn list_contains_finds_a_null_only_when_nulls_are_equal() {
    let e = col("v");
    let (yes, no) = (Some(true), Some(false));
    for flag in [0, 1] {
        let three = expr_list_contains(&e, &lit(3i64), flag);
        assert_bools(v(), three, [yes, no, None, no]);
    }
    let null = lit(Null {});
    assert_bools(v(), expr_list_contains(&e, &null, 1), [yes, no, None, no]);
    assert_bools(v(), expr_list_contains(&e, &null, 0), [None; 4]);
}

#[test]
fn a_sliced_list_column_of_several_chunks_keeps_its_rows() {
    let mut twice = v();
    twice.append(&v()).unwrap();
    let cut = twice.slice(1, 4);
    assert_eq!(cut.n_chunks(), 2);
    let want = [Some(false), None, Some(false), Some(true)];
    let contains = built(expr_list_contains(&col("v"), &lit(3i64), 1));
    let is_in = built(expr_is_in(&col("x"), &col("v")));
    let threes = Series::new("x".into(), [3i64; 4]);
    for e in [contains, is_in] {
        let out = selected(vec![cut.clone(), threes.clone()], e.clone());
        let got: Vec<Option<bool>> = out.bool().unwrap().iter().collect();
        assert_eq!(got, want, "{e}");
    }
}

#[test]
fn list_sort_takes_each_pair_of_flags() {
    let v = col("v");
    let sorted: [(u8, u8, Row); 4] = [
        (0, 0, Some(&[None, Some(1), Some(3), Some(3)])),
        (1, 0, Some(&[None, Some(3), Some(3), Some(1)])),
        (0, 1, Some(&[Some(1), Some(3), Some(3), None])),
        (1, 1, Some(&[Some(3), Some(3), Some(1), None])),
    ];
    for (descending, nulls_last, first) in sorted {
        assert_rows(
            expr_list_sort(&v, descending, nulls_last),
            [first, Some(&[]), None, Some(&[Some(2)])],
        );
    }
}

#[test]
fn list_join_skips_nulls_or_gives_null() {
    let v = col("v");
    assert_joined(
        expr_list_join(&v, &lit("-"), 1),
        [Some("b-a-b"), Some("c"), None, Some(""), Some("")],
    );
    assert_joined(
        expr_list_join(&v, &lit("-"), 0),
        [Some("b-a-b"), None, None, Some(""), None],
    );
}

#[test]
fn list_eval_gives_a_list_per_list() {
    let v = col("v");
    let e = built(expr_element());
    let two: Row = Some(&[Some(2)]);
    assert_rows(
        expr_list_eval(&v, &(e.clone() * lit(2i64))),
        [
            Some(&[Some(6), Some(2), None, Some(6)]),
            Some(&[]),
            None,
            Some(&[Some(4)]),
        ],
    );
    assert_rows(
        expr_list_eval(&v, &built(expr_unique(&e, 1))),
        [Some(&[Some(3), Some(1), None]), Some(&[]), None, two],
    );
    let distinct = built(expr_list_eval(&v, &built(expr_unique(&e, 0))));
    assert_rows(
        expr_list_sort(&distinct, 0, 0),
        [Some(&[None, Some(1), Some(3)]), Some(&[]), None, two],
    );
}

#[test]
fn list_agg_gives_a_value_per_list() {
    let v = col("v");
    let e = built(expr_element());
    assert_ints(
        expr_list_agg(&v, &built(expr_n_unique(&e))),
        [Some(3), Some(0), None, Some(1)],
    );
    let (yes, no) = (Some(true), Some(false));
    for (evaluation, want) in [
        (expr_bool_any(&e, 1), [yes, no, no, None, no]),
        (expr_bool_any(&e, 0), [yes, no, no, None, None]),
        (expr_bool_all(&e, 1), [no, no, yes, None, yes]),
        (expr_bool_all(&e, 0), [no, no, yes, None, None]),
    ] {
        assert_bools(bools(), expr_list_agg(&v, &built(evaluation)), want);
    }
}

fn stacked_and_cut(s: Series) -> Vec<Series> {
    let mut twice = s.clone();
    twice.append(&s).unwrap();
    vec![s.clone(), twice, s.slice(1, 3)]
}

/// The fork gives a literal one value for each list, not for each element.
#[test]
fn list_agg_of_a_literal_gives_a_value_per_list() {
    let e = col("v");
    let chosen = when(lit(true)).then(lit(5i64)).otherwise(lit(6i64));
    for evaluation in [lit(5i64), chosen, lit(5i64).first()] {
        let agg = built(expr_list_agg(&e, &evaluation));
        for column in stacked_and_cut(v()) {
            let want: Vec<Option<i64>> = column
                .list()
                .unwrap()
                .iter()
                .map(|row| row.map(|_| 5))
                .collect();
            let mut plan = plan_of(vec![column.clone()]).select([agg.clone()]);
            let declared = plan.collect_schema().unwrap();
            assert_eq!(plan.collect().unwrap().schema(), &declared, "{agg}");
            let out = selected(vec![column], agg.clone());
            let out = out.cast(&DataType::Int64).unwrap();
            assert_eq!(i64_values(&out), want, "{agg}");
        }
    }
    let nulls = selected(vec![v()], built(expr_list_agg(&e, &lit(Null {}))));
    assert_eq!((nulls.len(), nulls.null_count()), (4, 4));
}

#[test]
fn array_eval_and_agg_take_a_literal() {
    let pairs = DataType::Array(Box::new(DataType::Int64), 2);
    let rows = lists(vec![
        Some(Series::new(PlSmallStr::EMPTY, [1i64, 2])),
        None,
        Some(Series::new(PlSmallStr::EMPTY, [3i64, 4])),
    ])
    .cast(&pairs)
    .unwrap();
    let five = || lit(5i64).cast(DataType::Int64);
    let agg = selected(vec![rows.clone()], col("v").arr().agg(five()));
    assert_eq!(i64_values(&agg), [Some(5), None, Some(5)]);
    let evaluated = selected(vec![rows], col("v").arr().eval(five(), true));
    let fives = Some(vec![Some(5); 2]);
    assert_eq!(int_rows(&evaluated), [fives.clone(), None, fives]);
}

#[test]
fn list_agg_of_an_element_keeps_a_null_row() {
    let nulls = |n| Series::new_null(PlSmallStr::EMPTY, n);
    let untyped = lists(vec![Some(nulls(2)), None, Some(nulls(0))]);
    let e = built(expr_element());
    let least = built(expr_list_agg(&col("v"), &e.clone().min()));
    let out = selected(vec![untyped], least);
    assert_eq!((out.len(), out.null_count()), (3, 3));

    let cell = |xs: &[i64]| {
        let x = Series::new("a".into(), xs);
        StructChunked::from_series(PlSmallStr::EMPTY, xs.len(), [x].iter())
            .unwrap()
            .into_series()
    };
    let structs = lists(vec![Some(cell(&[2, 3])), None, Some(cell(&[4]))]);
    let first = built(expr_list_agg(&col("v"), &e.first()));
    let out = selected(vec![structs], first);
    assert_eq!((out.len(), out.null_count()), (3, 1));
    let a = &out.struct_().unwrap().fields_as_series()[0];
    assert_eq!(
        (a.i64().unwrap().get(0), a.i64().unwrap().get(2)),
        (Some(2), Some(4))
    );
}

#[test]
fn list_diff_drops_no_more_than_a_list_holds() {
    let v = col("v");
    let empty: Row = Some(&[]);
    assert_rows(
        expr_list_diff(&v, 1, 0),
        [
            Some(&[None, Some(-2), None, None]),
            empty,
            None,
            Some(&[None]),
        ],
    );
    assert_rows(
        expr_list_diff(&v, 1, 1),
        [Some(&[Some(-2), None, None]), empty, None, empty],
    );
    assert_rows(
        expr_list_diff(&v, 3, 1),
        [Some(&[Some(0)]), empty, None, empty],
    );
    for n in [5, -5, i64::MAX, i64::MIN] {
        assert_rows(expr_list_diff(&v, n, 1), [empty, empty, None, empty]);
    }
}

#[test]
fn list_diff_has_the_dtype_its_plan_declares() {
    let e = built(expr_list_diff(&col("v"), 1, 0));
    for inner in [
        DataType::Int64,
        DataType::UInt32,
        DataType::Date,
        DataType::Decimal(10, 2),
    ] {
        let one = Series::new(PlSmallStr::EMPTY, [1i32, 3])
            .cast(&inner)
            .unwrap();
        let full = lists(vec![Some(one), None]);
        for column in [full.clone(), full.clear(), full.slice(1, 1)] {
            let mut plan = plan_of(vec![column]).select([e.clone()]);
            let declared = plan.collect_schema().unwrap();
            let out = plan.collect().unwrap();
            assert_eq!(out.schema(), &declared, "{inner}");
        }
    }
}

#[test]
fn list_shift_and_item_follow_each_list() {
    let v = col("v");
    let empty: Row = Some(&[]);
    assert_rows(
        expr_list_shift(&v, &col("i")),
        [ROWS[0], empty, None, Some(&[None])],
    );
    assert_rows(
        expr_list_shift(&v, &col("n")),
        [Some(&[None, None, Some(3), Some(1)]), empty, None, None],
    );
    let short = || vec![v_of(4).slice(1, 3)];
    let allowed = selected(short(), built(expr_list_item(&v, 1)));
    assert_eq!(i64_values(&allowed), [None, None, Some(2)]);
    let reason = plan_of(short())
        .select([built(expr_list_item(&v, 0))])
        .collect()
        .unwrap_err()
        .to_string();
    assert!(reason.contains("expected a single value"), "{reason}");
}
