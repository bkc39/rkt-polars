use crate::prelude::*;
use crate::*;

const NS_PER_DAY: i128 = 86_400_000_000_000;

fn ns_per_tick(unit: TimeUnit) -> i128 {
    match unit {
        TimeUnit::Nanoseconds => 1,
        TimeUnit::Microseconds => 1_000,
        TimeUnit::Milliseconds => 1_000_000,
    }
}

/// The first and last tick of each group that has one.
fn spans(
    df: &DataFrame,
    by: &[&str],
    ticks: &Column,
) -> PolarsResult<Vec<(i64, i64)>> {
    let groups = if by.is_empty() {
        let all = vec![[0, df.height() as IdxSize]];
        GroupsType::new_slice(all, false, true).into_sliceable()
    } else {
        df.group_by(by.iter())?.into_groups()
    };
    // SAFETY: the groups are of the rows of `df`, which `ticks` is as long as.
    let ends = unsafe { [ticks.agg_min(&groups), ticks.agg_max(&groups)] };
    let (first, last) = (ends[0].i64()?, ends[1].i64()?);
    Ok(first
        .iter()
        .zip(last.iter())
        .filter_map(|(first, last)| first.zip(last))
        .collect())
}

/// Refuses the grids polars does not: a step past the end of an i64 wraps
/// around, and the allocation of too many rows aborts the process.
fn check_grid(
    df: &DataFrame,
    by: &[&str],
    index: &Column,
    every: &Duration,
) -> PolarsResult<()> {
    let micros = DataType::Datetime(TimeUnit::Microseconds, None);
    let (unit, zone, index) = match index.dtype() {
        DataType::Date => (TimeUnit::Microseconds, None, index.cast(&micros)?),
        DataType::Datetime(unit, zone) => (*unit, zone.as_ref(), index.clone()),
        _ => (TimeUnit::Nanoseconds, None, index.clone()),
    };
    let spans = spans(df, by, &index.strict_cast(&DataType::Int64)?)?;

    let days = i128::from(every.weeks()) * 7 + i128::from(every.days());
    let fixed = days * NS_PER_DAY + i128::from(every.nanoseconds());
    let month = 31 * NS_PER_DAY;
    let step = (fixed + i128::from(every.months()) * month) / ns_per_tick(unit);
    let past_end = |ticks: i128| !(0..=i128::from(i64::MAX)).contains(&ticks);
    let last = spans.iter().map(|(_, last)| *last).max().unwrap_or(0);
    polars_ensure!(
        !past_end(fixed)
            && (every.is_constant_duration(zone)
                || !past_end(step + i128::from(last.max(0)))),
        InvalidOperation: "`every` duration is too long for the index"
    );

    // Shorter than a tick: polars refuses that itself.
    if step == 0 {
        return Ok(());
    }
    let rows: i128 = spans
        .iter()
        .map(|(first, last)| i128::from(*last) - i128::from(*first))
        .map(|span| span / step + 1)
        .sum();
    polars_ensure!(
        rows < i128::from(IdxSize::MAX),
        InvalidOperation: "`every` duration gives {} rows, more than a dataframe holds", rows
    );
    Ok(())
}

/// The rows of `df` whose `index` is on a grid `every` apart, and a row of
/// nulls at each other point of it, within each group of `by`, if any.
#[no_mangle]
pub extern "C" fn dataframe_upsample(
    df: *const DataFrame,
    index: StrArg,
    every: StrArg,
    by: StrListArg,
    maintain_order: u8,
) -> *mut DataFrame {
    boxed_result(|| {
        let df = unsafe { deref_arg(df, "dataframe") }?;
        let name = unsafe { name_arg(index, "the index") }?;
        let every = unsafe { interval_arg(every) }?;
        let by = unsafe { str_list_arg(by) }?;
        let index = df.column(name)?;
        ensure_duration_matches_dtype(every, index.dtype(), "every")?;
        check_grid(df, &by, index, &every)?;
        if maintain_order != 0 {
            df.upsample_stable(by, name, every)
        } else {
            df.upsample(by, name, every)
        }
    })
}
