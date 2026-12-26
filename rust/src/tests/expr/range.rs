use super::test_util::*;
use super::*;

const DAY: i64 = 86_400_000_000;

fn ranged(e: *mut Expr) -> Series {
    selected(Vec::new(), built(e))
}

fn day(y: i32, m: u32, d: u32) -> NaiveDate {
    NaiveDate::from_ymd_opt(y, m, d).unwrap()
}

fn midnight(y: i32, m: u32, d: u32) -> Expr {
    lit(day(y, m, d)).cast(DataType::Datetime(TimeUnit::Microseconds, None))
}

#[test]
fn int_range_counts_by_its_step_in_its_dtype() {
    let i64_text = str_block("int64");
    let count = |start: i64, end: i64, step| {
        let e = expr_int_range(&lit(start), &lit(end), step, i64_text.as_ptr());
        i64_values(&ranged(e))
    };
    assert_eq!(count(0, 3, 1), [Some(0), Some(1), Some(2)]);
    assert_eq!(count(1, 10, 3), [Some(1), Some(4), Some(7)]);
    assert_eq!(count(5, 0, -2), [Some(5), Some(3), Some(1)]);
    let u8_text = str_block("uint8");
    let e = expr_int_range(&lit(0i64), &lit(3i64), 1, u8_text.as_ptr());
    assert_eq!(ranged(e).dtype(), &DataType::UInt8);
}

#[test]
fn date_range_keeps_the_last_day_of_a_month() {
    let month = str_block("1mo");
    let dates = |closed| -> Vec<Option<i32>> {
        let e = expr_date_range(
            &lit(day(2024, 1, 31)),
            &lit(day(2024, 4, 30)),
            month.as_ptr(),
            closed,
        );
        let out = ranged(e);
        assert_eq!(out.dtype(), &DataType::Date);
        out.date().unwrap().physical().iter().collect()
    };
    let epoch = day(1970, 1, 1);
    let want: Vec<Option<i32>> = [(1, 31), (2, 29), (3, 31), (4, 30)]
        .map(|(m, d)| Some((day(2024, m, d) - epoch).num_days() as i32))
        .to_vec();
    assert_eq!(dates(0), want);
    assert_eq!(dates(1), want[..3]);
    assert_eq!(dates(2), want[1..]);
    assert_eq!(dates(3), want[1..3]);
}

#[test]
fn datetime_range_takes_a_unit_and_a_zone() {
    let one_day = str_block("1d");
    let paris = str_block("Europe/Paris");
    let ranged_in = |unit: CompatTimeUnit, zone: StrArg| {
        ranged(expr_datetime_range(
            &midnight(2024, 3, 30),
            &midnight(2024, 4, 1),
            one_day.as_ptr(),
            0,
            unit as i32,
            zone,
        ))
    };
    let gaps = |s: &Series| -> Vec<i64> {
        let instants: Vec<i64> =
            s.datetime().unwrap().physical().iter().flatten().collect();
        instants.windows(2).map(|w| w[1] - w[0]).collect()
    };
    let naive = ranged_in(CompatTimeUnit::None, ptr::null());
    assert_eq!(
        naive.dtype(),
        &DataType::Datetime(TimeUnit::Microseconds, None)
    );
    assert_eq!(gaps(&naive), [DAY, DAY]);
    let spring = ranged_in(CompatTimeUnit::None, paris.as_ptr());
    assert_eq!(gaps(&spring), [DAY, DAY / 24 * 23]);
    let coarse = ranged_in(CompatTimeUnit::Milliseconds, ptr::null());
    assert_eq!(gaps(&coarse), [DAY / 1000, DAY / 1000]);
}

#[test]
fn range_entries_report_what_they_refuse() {
    let x = lit(day(2024, 1, 1));
    let null: *const Expr = ptr::null();
    let blocks = ["int64", "1d", "1h", "nope", "Nope/X"].map(str_block);
    let [int64, one_day, hour, nope, nowhere] =
        blocks.each_ref().map(|b| b.as_ptr());
    let cases: [(&dyn Fn() -> *mut Expr, &str); 11] = [
        (&|| expr_int_range(null, &x, 1, int64), "start is null"),
        (&|| expr_int_range(&x, null, 1, int64), "end is null"),
        (
            &|| expr_int_range(&x, &x, 1, ptr::null()),
            "dtype text is null",
        ),
        (&|| expr_date_range(null, &x, one_day, 0), "start is null"),
        (&|| expr_date_range(&x, null, one_day, 0), "end is null"),
        (
            &|| expr_date_range(&x, &x, ptr::null(), 0),
            "the interval is null",
        ),
        (
            &|| expr_date_range(&x, &x, one_day, 4),
            "unknown closed code 4",
        ),
        (
            &|| expr_date_range(&x, &x, hour, 0),
            "must consist of full days",
        ),
        (
            &|| expr_date_range(&x, &x, nope, 0),
            "expected leading integer",
        ),
        (
            &|| expr_datetime_range(&x, &x, one_day, 0, 9, ptr::null()),
            "unknown time unit code 9",
        ),
        (
            &|| expr_datetime_range(&x, &x, one_day, 0, 0, nowhere),
            "Nope/X",
        ),
    ];
    for (build, want) in cases {
        set_last_error("stale");
        assert!(build().is_null(), "{want}");
        let reason = recorded_error().expect("a reason");
        assert!(reason.contains(want), "{reason}");
    }
}
