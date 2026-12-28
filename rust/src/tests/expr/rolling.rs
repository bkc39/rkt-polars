use super::test_util::*;
use super::*;

const NO_SEED: *const u64 = ptr::null();
const NO_WEIGHTS: *const f64 = ptr::null();
const TRAILING: u8 = 0;
const CENTERED: u8 = 1;
const RIGHT: u8 = 2;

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
fn a_huge_window_of_a_rank_allocates_for_the_column() {
    let e = expr_rolling(
        &col("x"),
        7,
        1,
        0.0,
        NO_SEED,
        usize::MAX / 2,
        1,
        0,
        NO_WEIGHTS,
    );
    let out = selected(vec![ints("x", &[2, 2, 1])], built(e));
    assert_eq!(out.dtype(), &IDX_DTYPE);
    assert_eq!(floats(&out), [Some(1.0), Some(1.0), Some(1.0)]);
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
fn ewm_weights_later_rows_more() {
    let of = |code, adjust, bias, min_samples| {
        let e = expr_ewm(&col("x"), code, 0.5, adjust, bias, min_samples, 0);
        floats(&selected(vec![ints("x", &[1, 2, 3, 5])], built(e)))
    };
    let some = |values: [f64; 4]| values.map(Some);
    assert_eq!(of(0, 1, 0, 1), some([1.0, 1.666667, 2.428571, 3.8]));
    assert_eq!(of(0, 0, 0, 1), some([1.0, 1.5, 2.25, 3.625]));
    assert_eq!(of(0, 1, 0, 3), [None, None, Some(2.428571), Some(3.8)]);
    assert_eq!(of(1, 1, 0, 1), some([0.0, 0.707107, 0.963624, 1.744379]));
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
