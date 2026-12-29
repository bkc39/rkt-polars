use super::test_util::*;
use super::*;

/// Days since 1970: 30 and 31 January, 3 February and 1 March 2024.
const DAYS: [i32; 4] = [19752, 19753, 19756, 19783];
const DAY_US: i64 = 86_400_000_000;

fn dates(days: &[i32]) -> Series {
    let days = Series::new("day".into(), days);
    days.cast(&DataType::Date).unwrap()
}

fn datetimes(ticks: &[i64], unit: TimeUnit, zone: Option<&str>) -> Series {
    let zone = zone.map(|zone| time_zone_from_name(zone).unwrap());
    Series::new("at".into(), ticks)
        .cast(&DataType::Datetime(unit, zone))
        .unwrap()
}

fn frame(columns: Vec<Series>) -> DataFrame {
    let height = columns[0].len();
    let columns = columns.into_iter().map(Column::from).collect();
    DataFrame::new(height, columns).unwrap()
}

fn sales() -> DataFrame {
    frame(vec![
        dates(&DAYS),
        Series::new("shop".into(), ["a", "b", "a", "a"]),
        Series::new("sold".into(), [1i64, 2, 3, 4]),
        Series::new("k".into(), [1i64, 2, 4, 9]),
    ])
}

fn upsampled(
    df: &DataFrame,
    index: &str,
    every: &str,
    by: &[&str],
) -> PolarsResult<DataFrame> {
    let [index, every] = [index, every].map(str_block);
    let by = str_list_block(by);
    let out =
        dataframe_upsample(df, index.as_ptr(), every.as_ptr(), by.as_ptr(), 1);
    match take_box(out) {
        Some(out) => Ok(out),
        None => polars_bail!(ComputeError: "{}", recorded_error().unwrap()),
    }
}

fn ints(df: &DataFrame, name: &str) -> Vec<Option<i64>> {
    let column = df.column(name).unwrap().cast(&DataType::Int64).unwrap();
    i64_values(column.as_materialized_series())
}

fn names(df: &DataFrame) -> Vec<&str> {
    df.get_column_names().iter().map(|n| n.as_str()).collect()
}

#[track_caller]
fn assert_refuses(df: &DataFrame, index: &str, every: &str, cause: &str) {
    let refused = upsampled(df, index, every, &[]).unwrap_err().to_string();
    assert!(refused.contains(cause), "{refused}");
}

#[test]
fn upsample_adds_the_missing_points_of_the_grid() {
    let df = upsampled(&sales(), "day", "10d", &[]).unwrap();
    assert_eq!(df.column("day").unwrap().dtype(), &DataType::Date);
    assert_eq!(
        ints(&df, "day"),
        [19752, 19762, 19772, 19782].map(|day| Some(day as i64))
    );
    assert_eq!(ints(&df, "sold"), [Some(1), None, None, None]);
}

#[test]
fn an_integer_index_comes_first() {
    let df = upsampled(&sales(), "k", "3i", &[]).unwrap();
    assert_eq!(names(&df), ["k", "day", "shop", "sold"]);
    assert_eq!(ints(&df, "k"), [Some(1), Some(4), Some(7)]);
    assert_eq!(ints(&df, "sold"), [Some(1), Some(3), None]);
}

#[test]
fn each_group_has_its_own_grid() {
    let df = upsampled(&sales(), "day", "4d", &["shop"]).unwrap();
    assert_eq!(names(&df), ["day", "shop", "sold", "k"]);
    let (starts, sold) = (ints(&df, "day"), ints(&df, "sold"));
    assert_eq!(starts.len(), 9);
    assert_eq!(starts[..2], [Some(19752), Some(19756)]);
    assert_eq!(starts[8], Some(19753));
    assert_eq!(sold[..3], [Some(1), Some(3), None]);
    assert_eq!(sold[8], Some(2));
    assert_eq!(df.column("shop").unwrap().null_count(), 0);
}

#[test]
fn groups_far_apart_do_not_fill_the_gap_between() {
    let far = 10_000_000_000_000;
    let df = frame(vec![
        Series::new("k".into(), [0i64, 2, far, far + 1]),
        Series::new("shop".into(), ["a", "a", "b", "b"]),
    ]);
    let grid = upsampled(&df, "k", "1i", &["shop"]).unwrap();
    assert_eq!(ints(&grid, "k"), [0, 1, 2, far, far + 1].map(Some));
    assert_refuses(
        &df,
        "k",
        "1i",
        "`every` duration gives 10000000000002 rows",
    );
}

#[test]
fn a_calendar_day_crosses_a_clock_change() {
    let noon = 1_711_796_400_000_000;
    let last = noon + 2 * DAY_US - DAY_US / 24;
    let at = datetimes(
        &[noon, last],
        TimeUnit::Microseconds,
        Some("Europe/Brussels"),
    );
    let df = frame(vec![at, Series::new("v".into(), [1i64, 2])]);
    let v = |every| ints(&upsampled(&df, "at", every, &[]).unwrap(), "v");
    assert_eq!(v("1d"), [Some(1), None, Some(2)]);
    assert_eq!(v("24h"), [Some(1), None]);
}

#[test]
fn a_step_past_the_end_of_the_index_ends_the_grid() {
    let day_ns = DAY_US * 1000;
    let ends = [18262, 19783];
    let nanos = ends.map(|day| day * day_ns);
    let nanos = datetimes(&nanos, TimeUnit::Nanoseconds, None);
    let nanos = frame(vec![nanos]);
    for every in ["238y", "300y", "30501w"] {
        assert_eq!(upsampled(&nanos, "at", every, &[]).unwrap().height(), 1);
    }
    assert_refuses(&nanos, "at", "4294967296y", "is too large");
    let micros = ends.map(|day| day * DAY_US);
    let micros = datetimes(&micros, TimeUnit::Microseconds, None);
    let micros = frame(vec![micros]);
    assert_eq!(upsampled(&micros, "at", "300y", &[]).unwrap().height(), 1);
    assert_refuses(&micros, "at", "4294967296y", "is too large");
    assert_refuses(&nanos, "at", "1ns", "rows, more than a dataframe holds");
}

#[test]
fn an_index_with_no_grid_is_refused() {
    let sales = sales();
    let reversed = sales.reverse();
    assert_refuses(&reversed, "day", "1d", "'upsample' is not sorted");
    assert_refuses(&reversed, "day", "1us", "'upsample' is not sorted");
    let none = "cannot determine upsample boundaries";
    assert_refuses(&sales.head(Some(0)), "day", "1d", none);
    let empty = upsampled(&sales.head(Some(0)), "day", "1d", &["shop"]);
    assert!(empty.unwrap_err().to_string().contains(none));
    let nulls = Series::new("k".into(), [None::<i64>, None]);
    assert_refuses(&frame(vec![nulls]), "k", "1i", none);
    assert_refuses(&sales, "shop", "1d", "unsupported data type: str");
    assert_refuses(&sales, "nope", "1d", "nope");
    assert_refuses(&sales, "k", "1d", "`every` duration must be");
    assert_refuses(&sales, "day", "1i", "`every` duration may not be");
    assert_refuses(&sales, "day", "often", "expected leading integer");
    assert_refuses(&sales, "day", "1ns", "rounded down to zero");
    let large = Series::new("k".into(), [1u64, u64::MAX]);
    assert_refuses(&frame(vec![large]), "k", "1i", "conversion from `u64`");
    let times = Series::new("at".into(), [0i64, 1]);
    let times = times.cast(&DataType::Time).unwrap();
    assert_refuses(&frame(vec![times]), "at", "1h", "not allowed for index");
}

#[test]
fn a_missing_key_or_one_twice_is_refused() {
    let missing = upsampled(&sales(), "day", "1d", &["nope"]).unwrap_err();
    assert!(missing.to_string().contains("nope"));
    let twice = upsampled(&sales(), "day", "1d", &["shop", "shop"]);
    assert!(twice.unwrap_err().to_string().contains("shop"));
}

#[test]
fn rows_with_a_null_index_are_off_the_grid() {
    let df = frame(vec![
        Series::new("k".into(), [None, Some(1i64), Some(3)]),
        Series::new("v".into(), [0i64, 1, 2]),
    ]);
    let df = upsampled(&df, "k", "1i", &[]).unwrap();
    assert_eq!(ints(&df, "k"), [1, 2, 3].map(Some));
    assert_eq!(ints(&df, "v"), [Some(1), None, Some(2)]);
}
