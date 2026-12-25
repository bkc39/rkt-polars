use super::test_util::*;
use super::*;

type Call = fn([*const Expr; 2]) -> *mut Expr;

const ENTRIES: [(&str, &[&str], Call); 8] = [
    ("expr_len", &["expr"], |[e, _]| expr_len(e)),
    ("expr_quantile", &["expr", "quantile"], |[e, q]| {
        expr_quantile(e, q, 0)
    }),
    ("expr_mode", &["expr"], |[e, _]| expr_mode(e, 0)),
    ("expr_corr", &["a", "b"], |[a, b]| expr_corr(a, b, 0)),
    ("expr_cov", &["a", "b"], |[a, b]| expr_cov(a, b, 1)),
    ("expr_top_k", &["expr", "k"], |[e, k]| expr_top_k(e, k)),
    ("expr_bottom_k", &["expr", "k"], |[e, k]| {
        expr_bottom_k(e, k)
    }),
    ("expr_arg_sort", &["expr"], |[e, _]| expr_arg_sort(e, 0, 0)),
];

const METHODS: [(u8, QuantileMethod); 6] = [
    (0, QuantileMethod::Nearest),
    (1, QuantileMethod::Linear),
    (2, QuantileMethod::Lower),
    (3, QuantileMethod::Higher),
    (4, QuantileMethod::Midpoint),
    (5, QuantileMethod::Equiprobable),
];

fn sales() -> [Series; 2] {
    [
        Series::new("shop".into(), ["Oslo", "Oslo", "Oslo", "Rome", "Rome"]),
        Series::new(
            "ms".into(),
            [Some(10i64), Some(20), None, Some(5), Some(40)],
        ),
    ]
}

fn per_shop(e: Expr) -> Series {
    let df = plan_of(sales().to_vec())
        .group_by_stable([col("shop")])
        .agg([e])
        .collect()
        .unwrap();
    df.columns()[1].as_materialized_series().clone()
}

#[test]
fn aggregations_report_each_null_argument() {
    let x = col("x");
    for (name, arguments, call) in ENTRIES {
        for (i, argument) in arguments.iter().enumerate() {
            let mut exprs: [*const Expr; 2] = [&x; 2];
            exprs[i] = ptr::null();
            set_last_error("stale");
            assert!(call(exprs).is_null(), "{name}: {argument}");
            assert_eq!(
                recorded_error(),
                Some(format!("{argument} is null")),
                "{name}"
            );
        }
        set_last_error("stale");
        assert!(take_box(call([&x; 2])).is_some(), "{name}");
        assert_eq!(recorded_error(), None, "{name}");
    }
}

#[test]
fn row_count_and_len_count_nulls() {
    let ms = col("ms");
    assert_eq!(built(expr_row_count()), len());
    assert_eq!(built(expr_len(&ms)), ms.clone().len());
    for e in [built(expr_row_count()), built(expr_len(&ms))] {
        let counts = per_shop(e.clone()).cast(&DataType::Int64).unwrap();
        assert_eq!(i64_values(&counts), [Some(3), Some(2)]);
        let whole = selected(sales().to_vec(), e);
        assert_eq!(
            i64_values(&whole.cast(&DataType::Int64).unwrap()),
            [Some(5)]
        );
    }
}

#[test]
fn quantile_passes_its_method() {
    let (ms, q) = (col("ms"), lit(0.95));
    for (code, method) in METHODS {
        assert_eq!(
            built(expr_quantile(&ms, &q, code)),
            ms.clone().quantile(q.clone(), method)
        );
    }
}

#[test]
fn quantile_answers_each_group() {
    let (ms, q) = (col("ms"), lit(0.95));
    for (code, want) in [(0, [20.0, 40.0]), (1, [19.5, 38.25])] {
        let out = per_shop(built(expr_quantile(&ms, &q, code)));
        let got: Vec<f64> = out.f64().unwrap().into_no_null_iter().collect();
        for (got, want) in got.iter().zip(want) {
            assert!((got - want).abs() < 1e-9, "{got} != {want}");
        }
    }
}

#[test]
fn quantile_refuses_an_unknown_method_code() {
    let (ms, q) = (col("ms"), lit(0.5));
    set_last_error("stale");
    assert!(expr_quantile(&ms, &q, 9).is_null());
    assert_eq!(
        recorded_error().as_deref(),
        Some("unknown quantile method code 9")
    );
}

#[test]
fn entries_build_their_polars_method() {
    let (a, b, two) = (col("a"), col("b"), lit(2u64));
    for (got, want) in [
        (expr_mode(&a, 0), a.clone().mode(false)),
        (expr_mode(&a, 1), a.clone().mode(true)),
        (expr_top_k(&a, &two), a.clone().top_k(two.clone())),
        (expr_bottom_k(&a, &two), a.clone().bottom_k(two.clone())),
        (expr_arg_sort(&a, 1, 0), a.clone().arg_sort(true, false)),
        (expr_arg_sort(&a, 0, 1), a.clone().arg_sort(false, true)),
        (expr_corr(&a, &b, 0), pearson_corr(a.clone(), b.clone())),
        (
            expr_corr(&a, &b, 1),
            spearman_rank_corr(a.clone(), b.clone(), false),
        ),
        (expr_cov(&a, &b, 0), cov(a.clone(), b.clone(), 0)),
        (expr_cov(&a, &b, 1), cov(a.clone(), b.clone(), 1)),
    ] {
        assert_eq!(built(got), want);
    }
}

#[test]
fn largest_and_smallest_values_answer_each_group() {
    let (ms, one) = (col("ms"), lit(1u64));
    for (e, want) in [
        (expr_top_k(&ms, &one), [Some(20), Some(40)]),
        (expr_bottom_k(&ms, &one), [Some(10), Some(5)]),
    ] {
        let lists = per_shop(built(e));
        let values = lists.explode(ExplodeOptions {
            empty_as_null: true,
            keep_nulls: true,
        });
        assert_eq!(i64_values(&values.unwrap()), want);
    }
}

#[test]
fn corr_refuses_an_unknown_method_code() {
    let (a, b) = (col("a"), col("b"));
    set_last_error("stale");
    assert!(expr_corr(&a, &b, 9).is_null());
    assert_eq!(
        recorded_error().as_deref(),
        Some("unknown correlation method code 9")
    );
}
