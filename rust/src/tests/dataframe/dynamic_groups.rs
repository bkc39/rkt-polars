use super::test_util::*;
use super::*;

const LEFT: u8 = 1;
const RIGHT: u8 = 2;
const NO_KEYS: [Expr; 0] = [];

/// Days since 1970: 30 and 31 January, 3 February and 1 March 2024.
const DAYS: [i32; 4] = [19752, 19753, 19756, 19783];
const JANUARY: i32 = 19723;
const FEBRUARY: i32 = 19754;
const MARCH: i32 = 19783;

fn dates(days: &[i32]) -> Series {
    let days = Series::new("day".into(), days);
    days.cast(&DataType::Date).unwrap()
}

fn sales() -> LazyFrame {
    plan_of(vec![
        dates(&DAYS),
        Series::new("shop".into(), ["a", "b", "a", "a"]),
        Series::new("sold".into(), [1i64, 2, 3, 4]),
        Series::new("k".into(), [1i64, 2, 4, 9]),
    ])
}

struct Windows<'a> {
    index: Expr,
    keys: &'a [Expr],
    every: &'a str,
    period: &'a str,
    offset: &'a str,
    closed: u8,
    label: u8,
    start: u8,
    bounds: u8,
}

fn every(every: &str) -> Windows<'_> {
    Windows {
        index: col("day"),
        keys: &[],
        every,
        period: every,
        offset: "0ns",
        closed: LEFT,
        label: 0,
        start: 0,
        bounds: 0,
    }
}

fn dynamic(lf: &LazyFrame, w: &Windows) -> PolarsResult<DataFrame> {
    let (keys, aggs) = (expr_pointers(w.keys), [col("sold").sum()]);
    let aggs = expr_pointers(&aggs);
    let blocks = [w.every, w.period, w.offset].map(str_block);
    let plan = lazyframe_group_by_dynamic(
        lf,
        &w.index,
        keys.as_ptr(),
        keys.len(),
        aggs.as_ptr(),
        aggs.len(),
        blocks[0].as_ptr(),
        blocks[1].as_ptr(),
        blocks[2].as_ptr(),
        w.closed,
        w.label,
        w.start,
        w.bounds,
    );
    collected(plan)
}

fn rolled(
    lf: &LazyFrame,
    index: Expr,
    keys: &[Expr],
    period: &str,
    offset: Option<&str>,
    closed: u8,
) -> PolarsResult<DataFrame> {
    let (keys, aggs) = (expr_pointers(keys), [col("sold").sum()]);
    let aggs = expr_pointers(&aggs);
    let period = str_block(period);
    let offset = offset.map(str_block);
    let offset = offset.as_ref().map_or(ptr::null(), |block| block.as_ptr());
    let plan = lazyframe_rolling(
        lf,
        &index,
        keys.as_ptr(),
        keys.len(),
        aggs.as_ptr(),
        aggs.len(),
        period.as_ptr(),
        offset,
        closed,
    );
    collected(plan)
}

fn collected(plan: *mut LazyFrame) -> PolarsResult<DataFrame> {
    match take_box(plan) {
        Some(plan) => plan.collect(),
        None => polars_bail!(ComputeError: "{}", recorded_error().unwrap()),
    }
}

fn days(df: &DataFrame, name: &str) -> Vec<i32> {
    let days = df.column(name).unwrap().cast(&DataType::Date).unwrap();
    let days = days.cast(&DataType::Int32).unwrap();
    days.i32().unwrap().iter().flatten().collect()
}

fn sold(df: &DataFrame) -> Vec<i64> {
    let sold = df.column("sold").unwrap();
    sold.i64().unwrap().iter().flatten().collect()
}

#[test]
fn dynamic_groups_are_windows_a_step_apart() {
    let of = |w: Windows| {
        let df = dynamic(&sales(), &w).unwrap();
        (days(&df, "day"), sold(&df))
    };
    let months = vec![JANUARY, FEBRUARY, MARCH];
    assert_eq!(of(every("1mo")), (months, vec![3, 3, 4]));
    let wide = Windows {
        period: "3d",
        closed: 0,
        start: 1,
        ..every("2d")
    };
    let starts = vec![19752, 19754, 19756, 19780, 19782];
    assert_eq!(of(wide), (starts, vec![3, 3, 3, 4, 4]));
    let from_monday = Windows {
        start: 2,
        ..every("1w")
    };
    assert_eq!(of(from_monday), (vec![19751, 19779], vec![6, 4]));
    let late = Windows {
        offset: "1d",
        ..every("1mo")
    };
    assert_eq!(of(late), (vec![JANUARY + 1, FEBRUARY + 1], vec![3, 7]));
}

#[test]
fn a_dynamic_group_is_labelled_by_an_end_or_a_row() {
    let labels = |label| {
        let w = Windows {
            label,
            ..every("1mo")
        };
        days(&dynamic(&sales(), &w).unwrap(), "day")
    };
    assert_eq!(labels(0), [JANUARY, FEBRUARY, MARCH]);
    assert_eq!(labels(1), [FEBRUARY, MARCH, 19814]);
    assert_eq!(labels(2), [19752, 19756, 19783]);
}

#[test]
fn dynamic_groups_come_with_their_keys_and_bounds() {
    let shop = [col("shop")];
    let w = Windows {
        keys: &shop,
        bounds: 1,
        ..every("1mo")
    };
    let df = dynamic(&sales(), &w).unwrap();
    let names = ["shop", "_lower_boundary", "_upper_boundary", "day", "sold"];
    let columns: Vec<&str> =
        df.get_column_names().iter().map(|n| n.as_str()).collect();
    assert_eq!(columns, names);
    let order = SortMultipleOptions::default();
    let df = df.sort(["shop", "day"], order).unwrap();
    let starts = [JANUARY, FEBRUARY, MARCH, JANUARY];
    assert_eq!(days(&df, "_lower_boundary"), starts);
    assert_eq!(
        days(&df, "_upper_boundary"),
        [FEBRUARY, MARCH, 19814, FEBRUARY]
    );
    assert_eq!(sold(&df), [1, 3, 4, 2]);
}

#[test]
fn an_integer_or_a_computed_column_is_an_index() {
    let by_k = Windows {
        index: col("k"),
        ..every("3i")
    };
    let df = dynamic(&sales(), &by_k).unwrap();
    assert_eq!(
        i64_values(df["k"].as_materialized_series()),
        [0, 3, 9].map(Some)
    );
    assert_eq!(sold(&df), [3, 3, 4]);
    let next = (col("day").cast(DataType::Int32) + lit(1)).cast(DataType::Date);
    let by_next = Windows {
        index: next.clone(),
        ..every("1mo")
    };
    assert_eq!(sold(&dynamic(&sales(), &by_next).unwrap()), [1, 5, 4]);
    let df = rolled(&sales(), next, &[], "4d", None, RIGHT).unwrap();
    assert_eq!(days(&df, "day"), DAYS.map(|day| day + 1));
    assert_eq!(sold(&df), [1, 3, 5, 4]);
}

#[test]
fn a_rolling_group_is_each_rows_window() {
    let of = |offset, closed| {
        let day = col("day");
        sold(&rolled(&sales(), day, &[], "4d", offset, closed).unwrap())
    };
    assert_eq!(of(None, RIGHT), [1, 3, 5, 4]);
    assert_eq!(of(None, LEFT), [0, 1, 3, 0]);
    assert_eq!(of(Some("0d"), RIGHT), [5, 3, 0, 0]);
    assert_eq!(of(Some("-1d"), RIGHT), [3, 5, 3, 4]);
    let shop = [col("shop")];
    let df = rolled(&sales(), col("day"), &shop, "4d", None, RIGHT).unwrap();
    let order = SortMultipleOptions::default();
    assert_eq!(
        sold(&df.sort(["shop", "day"], order).unwrap()),
        [1, 3, 4, 2]
    );
}

fn refuses(result: PolarsResult<DataFrame>, want: &str) {
    let reason = result.unwrap_err().to_string();
    assert!(!reason.contains("panicked"), "{reason}");
    assert!(reason.contains(want), "{reason}");
}

#[test]
fn an_index_is_sorted_and_whole() {
    let shop = [col("shop")];
    let backwards = sales().reverse();
    let by_day = || col("day");
    let by_shop = || Windows {
        keys: &shop,
        ..every("1mo")
    };
    refuses(dynamic(&backwards, &every("1mo")), "is not sorted");
    refuses(dynamic(&backwards, &by_shop()), "data is not sorted");
    let days = rolled(&backwards, by_day(), &[], "4d", None, RIGHT);
    refuses(days, "is not sorted");
    let days = rolled(&backwards, by_day(), &shop, "4d", None, RIGHT);
    refuses(days, "data is not sorted");
    let holed = sales().with_column(col("day").shift(lit(1)));
    refuses(dynamic(&holed, &by_shop()), "null values");
    let days = rolled(&holed, by_day(), &shop, "4d", None, RIGHT);
    refuses(days, "null values");
}

#[test]
fn a_missing_index_is_an_error_and_no_panic() {
    for index in [col("nope"), col("nope") + lit(1)] {
        let w = Windows {
            index: index.clone(),
            ..every("1d")
        };
        refuses(dynamic(&sales(), &w), "nope");
        let rows = rolled(&sales(), index, &[], "1d", None, RIGHT);
        refuses(rows, "nope");
    }
}

#[test]
fn a_plan_knows_the_dtype_of_its_boundaries() {
    for index in ["day", "k"] {
        let every = if index == "day" { "1mo" } else { "3i" };
        let options = DynamicGroupOptions {
            every: Duration::parse(every),
            period: Duration::parse(every),
            offset: Duration::parse("0ns"),
            include_boundaries: true,
            ..Default::default()
        };
        let mut plan = sales()
            .group_by_dynamic(col(index), NO_KEYS, options)
            .agg([col("sold").sum()]);
        let planned = plan.collect_schema().unwrap();
        assert_eq!(&planned, plan.collect().unwrap().schema());
    }
}

#[test]
fn a_rolling_expression_runs_inside_windows_that_overlap_or_leave_gaps() {
    let span = Duration::parse("4d");
    let sum = col("sold").sum();
    let peak = [sum
        .rolling(col("day"), span, -span, ClosedWindow::Right)
        .max()];
    let windows = RollingGroupOptions {
        period: span,
        offset: -span,
        closed_window: ClosedWindow::Right,
        ..Default::default()
    };
    let overlapping = sales().rolling(col("day"), NO_KEYS, windows).agg(&peak);
    assert_eq!(sold(&overlapping.collect().unwrap()), [1, 3, 5, 4]);
    let gaps = DynamicGroupOptions {
        every: Duration::parse("2d"),
        period: Duration::parse("1d"),
        offset: Duration::parse("0ns"),
        ..Default::default()
    };
    let gapped = sales().group_by_dynamic(col("day"), NO_KEYS, gaps);
    assert_eq!(sold(&gapped.agg(&peak).collect().unwrap()), [1, 3]);
}

#[test]
fn window_groups_refuse_a_bad_argument() {
    let bad = |w: Windows, want: &str| refuses(dynamic(&sales(), &w), want);
    bad(every("often"), "expected leading integer");
    bad(
        Windows {
            closed: 4,
            ..every("1d")
        },
        "unknown closed code 4",
    );
    bad(
        Windows {
            label: 3,
            ..every("1d")
        },
        "unknown label code 3",
    );
    bad(
        Windows {
            start: 9,
            ..every("1d")
        },
        "unknown start code 9",
    );
    let days = rolled(&sales(), col("day"), &[], "1d", None, 4);
    refuses(days, "unknown closed code 4");
    let days = rolled(&sales(), col("day"), &[], "1d", Some("late"), RIGHT);
    refuses(days, "expected leading integer");
}

#[test]
fn window_groups_refuse_a_null_pointer() {
    let (lf, day) = (sales(), col("day"));
    let (no_plan, no_expr) = (ptr::null::<LazyFrame>(), ptr::null::<Expr>());
    let none = ptr::null::<*const Expr>();
    let day_block = str_block("1d");
    let span = day_block.as_ptr();
    let refused = |plan: *mut LazyFrame, want: &str| {
        assert!(plan.is_null(), "{want}");
        assert_eq!(recorded_error().as_deref(), Some(want));
    };
    let grouped = |lf, index, keys, n| {
        lazyframe_group_by_dynamic(
            lf, index, keys, n, none, 0, span, span, span, LEFT, 0, 0, 0,
        )
    };
    let rolling = |lf, index, keys, n| {
        lazyframe_rolling(lf, index, keys, n, none, 0, span, span, RIGHT)
    };
    let holed = [no_expr];
    refused(grouped(no_plan, &day, none, 0), "lazyframe is null");
    refused(grouped(&lf, no_expr, none, 0), "index is null");
    refused(
        grouped(&lf, &day, holed.as_ptr(), 1),
        "an expression is null",
    );
    refused(rolling(no_plan, &day, none, 0), "lazyframe is null");
    refused(rolling(&lf, no_expr, none, 0), "index is null");
    refused(
        rolling(&lf, &day, holed.as_ptr(), 1),
        "an expression is null",
    );
}

#[test]
fn a_window_a_little_longer_than_its_step_overlaps() {
    let daily = df! {
        "day" => (JANUARY..JANUARY + 60).collect::<Vec<_>>(),
        "sold" => (0..60i64).map(|i| i * 7 % 11).collect::<Vec<_>>(),
    }
    .unwrap()
    .lazy()
    .with_column(col("day").cast(DataType::Date));
    let days = Duration::parse("4d");
    let low = col("sold").min();
    let peak = low
        .rolling(col("day"), days, -days, ClosedWindow::Right)
        .max();
    let windows = DynamicGroupOptions {
        every: Duration::parse("4w"),
        period: Duration::parse("1mo"),
        offset: Duration::parse("0ns"),
        start_by: StartBy::DataPoint,
        ..Default::default()
    };
    let grouped = daily.group_by_dynamic(col("day"), NO_KEYS, windows);
    assert_eq!(sold(&grouped.agg([peak]).collect().unwrap()), [3, 9, 7]);
}
