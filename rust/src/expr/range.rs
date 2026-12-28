use crate::prelude::*;
use crate::{
    boxed_result, compat_time_unit_from_code, deref_arg, dtype_text_arg,
    name_arg, time_zone_from_name, CompatTimeUnit, StrArg,
};
use polars::lazy::dsl::{date_range, datetime_range, int_range};

/// The ends a range keeps: code 0 is both, 1 left, 2 right, 3 neither.
pub(crate) fn closed_window(closed: u8) -> PolarsResult<ClosedWindow> {
    Ok(match closed {
        0 => ClosedWindow::Both,
        1 => ClosedWindow::Left,
        2 => ClosedWindow::Right,
        3 => ClosedWindow::None,
        n => polars_bail!(ComputeError: "unknown closed code {}", n),
    })
}

/// # Safety
/// As for `name_arg`.
pub(crate) unsafe fn interval_arg(interval: StrArg) -> PolarsResult<Duration> {
    Duration::try_parse(unsafe { name_arg(interval, "the interval") }?)
}

/// The integers from `start` up to `end`, `end` left out.
#[no_mangle]
pub extern "C" fn expr_int_range(
    start: *const Expr,
    end: *const Expr,
    step: i64,
    dtype: StrArg,
) -> *mut Expr {
    boxed_result(|| {
        let start = unsafe { deref_arg(start, "start") }?;
        let end = unsafe { deref_arg(end, "end") }?;
        let dtype = dtype_text_arg(dtype)?;
        Ok(int_range(start.clone(), end.clone(), step, dtype))
    })
}

#[no_mangle]
pub extern "C" fn expr_date_range(
    start: *const Expr,
    end: *const Expr,
    interval: StrArg,
    closed: u8,
) -> *mut Expr {
    boxed_result(|| {
        let start = unsafe { deref_arg(start, "start") }?;
        let end = unsafe { deref_arg(end, "end") }?;
        date_range(
            Some(start.clone()),
            Some(end.clone()),
            Some(unsafe { interval_arg(interval) }?),
            None,
            closed_window(closed)?,
        )
    })
}

/// `time_unit` 0 and a NULL `time_zone` take those of the bounds.
#[no_mangle]
pub extern "C" fn expr_datetime_range(
    start: *const Expr,
    end: *const Expr,
    interval: StrArg,
    closed: u8,
    time_unit: i32,
    time_zone: StrArg,
) -> *mut Expr {
    boxed_result(|| {
        let start = unsafe { deref_arg(start, "start") }?;
        let end = unsafe { deref_arg(end, "end") }?;
        let unit = compat_time_unit_from_code(time_unit);
        polars_ensure!(
            unit.is_some() || time_unit == CompatTimeUnit::None as i32,
            ComputeError: "unknown time unit code {}", time_unit
        );
        let zone = if time_zone.is_null() {
            None
        } else {
            let name = unsafe { name_arg(time_zone, "the time zone") }?;
            Some(time_zone_from_name(name)?)
        };
        datetime_range(
            Some(start.clone()),
            Some(end.clone()),
            Some(unsafe { interval_arg(interval) }?),
            None,
            closed_window(closed)?,
            unit,
            zone,
        )
    })
}
