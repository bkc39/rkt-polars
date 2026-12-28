use super::test_util::*;
use super::*;

const NO_SEED: *const u64 = ptr::null();
const NO_WEIGHTS: *const f64 = ptr::null();
const TRAILING: u8 = 0;
const CENTERED: u8 = 1;
const RIGHT: u8 = 2;
const HOUR: i64 = 3_600_000_000;
const DATES: [i32; 4] = [19783, 19784, 19786, 19790];

fn ints(name: &str, values: &[i64]) -> Series {
    Series::new(name.into(), values)
}

fn floats(s: &Series) -> Vec<Option<f64>> {
    let rounded = s.cast(&DataType::Float64).unwrap();
    let rounded = rounded.f64().unwrap();
    rounded
        .iter()
        .map(|v| v.map(|v| (v * 1e6).round() / 1e6))
        .collect()
}

fn rolling(code: u8, window: usize, center: u8, weights: &[f64]) -> Expr {
    let weights = match weights {
        [] => NO_WEIGHTS,
        _ => weights.as_ptr(),
    };
    let e = expr_rolling(
        &col("x"),
        code,
        1,
        0.5,
        NO_SEED,
        window,
        window,
        center,
        weights,
    );
    built(e)
}

fn rolling_by(code: u8, option: u8, window: &str, min_samples: usize) -> Expr {
    let window = str_block(window);
    built(expr_rolling_by(
        &col("x"),
        &col("k"),
        code,
        option,
        0.5,
        NO_SEED,
        window.as_ptr(),
        min_samples,
        RIGHT,
    ))
}

/// The dtype and values of `e`, whose dtype in the plan is the collected one.
fn typed(columns: Vec<Series>, e: Expr) -> (DataType, Vec<Option<i64>>) {
    let mut plan = plan_of(columns).select([e]);
    let schema = plan.collect_schema().unwrap();
    let df = plan.collect().unwrap();
    let out = df.columns()[0].as_materialized_series();
    assert_eq!(schema.get_at_index(0).unwrap().1, out.dtype());
    let values = out.cast(&DataType::Int64).unwrap();
    (out.dtype().clone(), values.i64().unwrap().iter().collect())
}

fn dates() -> Series {
    Series::new("x".into(), DATES)
        .cast(&DataType::Date)
        .unwrap()
}

fn refusal(columns: Vec<Series>, e: Expr) -> String {
    let refused = plan_of(columns).select([e]).collect();
    refused.unwrap_err().to_string()
}

#[test]
fn rolling_reduces_the_rows_of_its_window() {
    let of = |code, center| {
        let x = vec![ints("x", &[1, 2, 4, 8])];
        floats(&selected(x, rolling(code, 2, center, &[])))
    };
    assert_eq!(of(0, TRAILING), [None, Some(1.5), Some(3.0), Some(6.0)]);
    assert_eq!(of(1, TRAILING), [None, Some(3.0), Some(6.0), Some(12.0)]);
    assert_eq!(of(2, TRAILING), [None, Some(1.0), Some(2.0), Some(4.0)]);
    assert_eq!(of(3, TRAILING), [None, Some(2.0), Some(4.0), Some(8.0)]);
    assert_eq!(of(4, TRAILING), [None, Some(1.5), Some(3.0), Some(6.0)]);
    assert_eq!(of(6, TRAILING), [None, Some(0.5), Some(2.0), Some(8.0)]);
    assert_eq!(of(7, TRAILING), [None, Some(2.0), Some(2.0), Some(2.0)]);
    let x = vec![ints("x", &[1, 2, 3, 4, 5])];
    let centered = floats(&selected(x, rolling(1, 3, CENTERED, &[])));
    assert_eq!(centered, [None, Some(6.0), Some(9.0), Some(12.0), None]);
}

#[test]
fn rolling_skew_and_kurtosis_match_python() {
    let x = || vec![ints("x", &[1, 4, 2, 9])];
    let skew = |bias, window| {
        built(expr_rolling(
            &col("x"),
            8,
            bias,
            0.0,
            NO_SEED,
            window,
            window,
            0,
            NO_WEIGHTS,
        ))
    };
    let of = |bias| floats(&selected(x(), skew(bias, 3)));
    assert_eq!(of(1), [None, None, Some(0.381802), Some(0.47033)]);
    assert_eq!(of(0), [None, None, Some(0.93522), Some(1.15207)]);
    let empty = selected(vec![ints("x", &[])], skew(1, 3));
    assert_eq!((empty.len(), empty.dtype()), (0, &DataType::Float64));
    assert_eq!(
        selected(x(), rolling(9, 4, 0, &[])).dtype(),
        &DataType::Float64
    );
}

#[test]
fn a_huge_window_allocates_for_the_column() {
    let of = |code, center, x: Series| {
        let e = expr_rolling(
            &col("x"),
            code,
            1,
            0.5,
            NO_SEED,
            usize::MAX / 2,
            1,
            center,
            NO_WEIGHTS,
        );
        selected(vec![x], built(e))
    };
    let ranks = of(7, TRAILING, ints("x", &[2, 2, 1]));
    assert_eq!(ranks.dtype(), &IDX_DTYPE);
    assert_eq!(floats(&ranks), [Some(1.0), Some(1.0), Some(1.0)]);
    let medians = of(4, CENTERED, ints("x", &[1, 4, 2]));
    assert_eq!(floats(&medians), [Some(2.0); 3]);
    let holed = Series::new("x".into(), [Some(1i64), None, Some(2)]);
    for center in [TRAILING, CENTERED] {
        let medians = of(4, center, holed.clone());
        assert_eq!(floats(&medians)[2], Some(1.5));
    }
}

#[test]
fn a_rank_in_no_rows_is_null() {
    let holed = Series::new("x".into(), [Some(1i64), None, Some(3)]);
    let out = typed(vec![holed], rolling(7, 0, TRAILING, &[]));
    assert_eq!(out, (IDX_DTYPE, vec![None; 3]));
}

#[test]
fn a_mean_and_a_median_of_times_are_times() {
    let datetime = DataType::Datetime(TimeUnit::Microseconds, None);
    let start = i64::from(DATES[0]) * 24;
    let hours = |after: [i64; 3]| -> Vec<Option<i64>> {
        let instants = after.map(|h| Some((start + h) * HOUR));
        [None].into_iter().chain(instants).collect()
    };
    let mean = rolling(0, 2, TRAILING, &[1.0, 2.0]);
    let want = (datetime.clone(), hours([16, 56, 136]));
    assert_eq!(typed(vec![dates()], mean), want);
    let weightings: [&[f64]; 2] = [&[], &[1.0, 2.0]];
    for weights in weightings {
        let median = |x| typed(vec![x], rolling(4, 2, TRAILING, weights));
        let want = (datetime.clone(), hours([12, 48, 120]));
        assert_eq!(median(dates()), want);
        assert_eq!(median(dates().cast(&datetime).unwrap()), want);
        assert_eq!(median(dates().clear()), (datetime.clone(), vec![]));
        let millis = DataType::Duration(TimeUnit::Milliseconds);
        for dtype in [millis, DataType::Time] {
            let x = ints("x", &[0, 2, 6, 14]).cast(&dtype).unwrap();
            let want = (dtype, vec![None, Some(1), Some(4), Some(10)]);
            assert_eq!(median(x), want);
        }
    }
    let single = Series::new("x".into(), [1f32, 2.0]);
    let (dtype, _) = typed(vec![single], rolling(4, 2, TRAILING, &[]));
    assert_eq!(dtype, DataType::Float32);
}

#[test]
fn weights_multiply_the_rows_of_a_window() {
    let of = |code, center| {
        let x = vec![ints("x", &[1, 4, 2, 8, 5])];
        floats(&selected(x, rolling(code, 3, center, &[1.0, 2.0, 3.0])))
    };
    let mean = [Some(2.5), Some(5.333333), Some(5.5)];
    assert_eq!(of(0, TRAILING)[2..], mean);
    assert_eq!(of(0, CENTERED)[1..4], mean);
    let median = [Some(1.833333), Some(5.333333), Some(4.5)];
    assert_eq!(of(4, TRAILING)[..2], [None, None]);
    assert_eq!(of(4, TRAILING)[2..], median);
    assert_eq!(
        of(4, CENTERED),
        [None, median[0], median[1], median[2], None]
    );
}

#[test]
fn a_weighted_quantile_reads_no_row_past_its_column() {
    let short = || vec![ints("x", &[1, 2])];
    for center in [TRAILING, CENTERED] {
        let e = rolling(4, 3, center, &[1.0; 3]);
        assert_eq!(floats(&selected(short(), e)), [None, None]);
    }
}

#[test]
fn weights_refuse_nulls_and_text() {
    let holed = Series::new("x".into(), [Some(1i64), None, Some(3)]);
    let weighted = || rolling(0, 2, 0, &[1.0, 1.0]);
    let refused = refusal(vec![holed], weighted());
    assert!(refused.contains("a column without nulls"), "{refused}");
    let text = Series::new("x".into(), ["a", "b"]);
    let refused = refusal(vec![text], weighted());
    assert!(refused.contains("weights take numbers"), "{refused}");
    for code in [1, 2, 3, 5, 6] {
        let e = rolling(code, 2, 0, &[1.0, 1.0]);
        let refused = refusal(vec![dates()], e);
        assert!(refused.contains("got dtype `date`"), "{refused}");
    }
}

#[test]
fn a_weighted_sum_of_integers_runs_within_over() {
    let columns = vec![ints("g", &[1, 1, 2, 2]), ints("x", &[1, 2, 3, 5])];
    let e = rolling(1, 2, 0, &[1.0, 2.0]).over([col("g")]).unwrap();
    assert_eq!(
        floats(&selected(columns, e)),
        [None, Some(5.0), None, Some(13.0)]
    );
}

#[test]
fn rolling_by_reduces_the_rows_within_a_duration() {
    let of = |code, min_samples| {
        let columns =
            vec![ints("x", &[1, 2, 3, 4, 5]), ints("k", &[1, 2, 3, 5, 9])];
        floats(&selected(columns, rolling_by(code, 1, "2i", min_samples)))
    };
    let some = |values: [f64; 5]| values.map(Some);
    assert_eq!(of(0, 1), some([1.0, 1.5, 2.5, 4.0, 5.0]));
    assert_eq!(of(1, 0), some([1.0, 3.0, 5.0, 4.0, 5.0]));
    assert_eq!(of(1, 2), [None, Some(3.0), Some(5.0), None, None]);
    assert_eq!(of(4, 1), some([1.0, 1.5, 2.5, 4.0, 5.0]));
    assert_eq!(of(6, 1), [None, Some(0.5), Some(0.5), None, None]);
    assert_eq!(of(7, 1), some([1.0, 2.0, 2.0, 1.0, 1.0]));
}

#[test]
fn a_null_in_the_by_column_is_in_no_window() {
    let k = Series::new("k".into(), [None, Some(1i64), None, Some(2)]);
    let x = ints("x", &[1, 2, 3, 5]);
    let out = selected(vec![x, k], rolling_by(1, 0, "2i", 0));
    assert_eq!(floats(&out), [None, Some(2.0), None, Some(7.0)]);
}

#[test]
fn a_rank_by_a_column_keeps_its_dtype_where_no_row_has_one() {
    let null_k = || Series::full_null("k".into(), 4, &DataType::Int64);
    for (method, dtype) in [(0, DataType::Float64), (1, IDX_DTYPE)] {
        let e = || rolling_by(7, method, "2i", 1);
        let empty = vec![ints("x", &[]), ints("k", &[])];
        assert_eq!(typed(empty, e()), (dtype.clone(), vec![]));
        let x = || ints("x", &[2, 1, 5, 7]);
        let out = typed(vec![x(), null_k()], e());
        assert_eq!(out, (dtype.clone(), vec![None; 4]));
        let k = Series::new("k".into(), [None, None, Some(1i64), Some(2)]);
        let columns = vec![x(), k, ints("g", &[1, 1, 2, 2])];
        let out = typed(columns, e().over([col("g")]).unwrap());
        assert_eq!(out, (dtype, vec![None, None, Some(1), Some(2)]));
    }
}

#[test]
fn ewm_weights_later_rows_more() {
    let of = |code, adjust, bias, min_samples| {
        let e = expr_ewm(&col("x"), code, 0.5, adjust, bias, min_samples, 0);
        floats(&selected(vec![ints("x", &[1, 2, 3, 5])], built(e)))
    };
    let some = |values: [f64; 4]| values.map(Some);
    assert_eq!(of(0, 1, 0, 1), some([1.0, 1.666667, 2.428571, 3.8]));
    assert_eq!(of(0, 0, 0, 1), some([1.0, 1.5, 2.25, 3.625]));
    assert_eq!(of(0, 1, 0, 3), [None, None, Some(2.428571), Some(3.8)]);
    assert_eq!(
        of(1, 1, 0, 1),
        [None, Some(0.707107), Some(0.963624), Some(1.744379)]
    );
    assert_eq!(of(2, 1, 1, 1), some([0.0, 0.222222, 0.530612, 1.893333]));
}

#[test]
fn ewm_mean_by_halves_a_weight_each_half_life() {
    let day = str_block("1i");
    let e = expr_ewm_mean_by(&col("x"), &col("k"), day.as_ptr());
    let columns = vec![ints("x", &[1, 2, 3, 5]), ints("k", &[1, 2, 3, 5])];
    assert_eq!(
        floats(&selected(columns, built(e))),
        [Some(1.0), Some(1.5), Some(2.25), Some(4.3125)]
    );
}

#[test]
fn rolling_entries_report_a_bad_argument() {
    let x = col("x");
    let no_expr: *const Expr = ptr::null();
    let refused = |e: *mut Expr, want: &str| {
        assert!(e.is_null(), "{want}");
        let reason = recorded_error().unwrap_or_default();
        assert!(reason.contains(want), "{reason}");
    };
    let fixed = |e, code, option| {
        expr_rolling(e, code, option, 0.5, NO_SEED, 2, 2, 0, NO_WEIGHTS)
    };
    refused(fixed(no_expr, 0, 0), "expr is null");
    refused(fixed(&x, 10, 0), "unknown rolling code 10");
    refused(fixed(&x, 4, 9), "quantile");
    refused(fixed(&x, 7, 5), "unknown rank method code 5");
    let by = |e, k, code, window: &str, closed| {
        let window = str_block(window);
        let window = window.as_ptr();
        expr_rolling_by(e, k, code, 0, 0.5, NO_SEED, window, 1, closed)
    };
    refused(by(no_expr, &x, 0, "2d", 2), "expr is null");
    refused(by(&x, no_expr, 0, "2d", 2), "by is null");
    refused(by(&x, &x, 8, "2d", 2), "no rolling code 8 by a column");
    refused(by(&x, &x, 0, "often", 2), "expected leading integer");
    refused(by(&x, &x, 0, "2d", 4), "unknown closed code 4");
    refused(expr_ewm(no_expr, 0, 0.5, 1, 0, 1, 0), "expr is null");
    refused(expr_ewm(&x, 3, 0.5, 1, 0, 1, 0), "unknown ewm code 3");
    let day = str_block("1d");
    let day = day.as_ptr();
    refused(expr_ewm_mean_by(no_expr, &x, day), "expr is null");
    refused(expr_ewm_mean_by(&x, no_expr, day), "by is null");
}

fn windowed(e: Expr, period: &str, offset: Option<&str>, closed: u8) -> Expr {
    let period = str_block(period);
    let offset = offset.map(str_block);
    let offset = offset.as_ref().map_or(ptr::null(), |block| block.as_ptr());
    let day = col("day");
    built(expr_rolling_index(
        &e,
        &day,
        period.as_ptr(),
        offset,
        closed,
    ))
}

fn sales() -> Vec<Series> {
    vec![
        Series::new("day".into(), [19752, 19753, 19756, 19783])
            .cast(&DataType::Date)
            .unwrap(),
        ints("sold", &[1, 2, 3, 4]),
        ints("shop", &[1, 2, 1, 1]),
    ]
}

#[test]
fn an_expression_reduces_each_rows_window() {
    let sums = |offset, closed| {
        let e = windowed(col("sold").sum(), "4d", offset, closed);
        i64_values(&selected(sales(), e))
    };
    assert_eq!(sums(None, RIGHT), [1, 3, 5, 4].map(Some));
    assert_eq!(sums(None, 1), [0, 1, 3, 0].map(Some));
    assert_eq!(sums(Some("0d"), RIGHT), [5, 3, 0, 0].map(Some));
    let above = col("sold") - windowed(col("sold").mean(), "4d", None, RIGHT);
    assert_eq!(
        floats(&selected(sales(), above)),
        [0.0, 0.5, 0.5, 0.0].map(Some)
    );
}

#[test]
fn a_rolling_expression_runs_within_over() {
    let sum = windowed(col("sold").sum(), "4d", None, RIGHT);
    let by_shop = sum.over([col("shop")]).unwrap();
    assert_eq!(
        i64_values(&selected(sales(), by_shop)),
        [1, 2, 3, 4].map(Some)
    );
}

#[test]
fn a_plan_uses_one_rolling_expression_twice() {
    let sum = windowed(col("sold").sum(), "4d", None, RIGHT);
    let df = plan_of(sales())
        .with_columns([
            sum.clone().alias("x"),
            (sum.clone() + lit(1)).alias("y"),
        ])
        .filter(col("sold").gt(lit(1)))
        .with_columns([sum.alias("z")])
        .collect()
        .unwrap();
    let column =
        |name| i64_values(df.column(name).unwrap().as_materialized_series());
    assert_eq!(column("x"), [3, 5, 4].map(Some));
    assert_eq!(column("y"), [4, 6, 5].map(Some));
    assert_eq!(column("z"), [2, 5, 4].map(Some));
}

#[test]
fn a_rolling_expression_refuses_a_bad_argument() {
    let x = col("x");
    let no_expr: *const Expr = ptr::null();
    let refused = |e, index, period: &str, offset: &str, closed, want: &str| {
        let (period, offset) = (str_block(period), str_block(offset));
        let (period, offset) = (period.as_ptr(), offset.as_ptr());
        let built = expr_rolling_index(e, index, period, offset, closed);
        assert!(built.is_null(), "{want}");
        let reason = recorded_error().unwrap_or_default();
        assert!(reason.contains(want), "{reason}");
    };
    refused(no_expr, &x, "2d", "0d", 2, "expr is null");
    refused(&x, no_expr, "2d", "0d", 2, "index is null");
    refused(&x, &x, "often", "0d", 2, "expected leading integer");
    refused(&x, &x, "2d", "late", 2, "expected leading integer");
    refused(&x, &x, "2d", "0d", 4, "unknown closed code 4");
}
