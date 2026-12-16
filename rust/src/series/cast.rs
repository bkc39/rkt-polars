use crate::prelude::*;
use crate::*;

#[no_mangle]
pub extern "C" fn series_cast(
    s_ptr: *mut Series,
    target: CompatDType,
) -> *mut Series {
    clear_last_error();
    let Some(s) = (unsafe { s_ptr.as_ref() }) else {
        return ptr::null_mut();
    };
    let Some(dt) = polars_dtype_from_compat(&target) else {
        set_last_error("unsupported cast target");
        return ptr::null_mut();
    };
    guard_panic(|| record(s.cast(&dt)))
        .map_or(ptr::null_mut(), |out| Box::into_raw(Box::new(out)))
}

/// The dtype a `_str` block spells in `dtype_text.rs`'s grammar.
pub(crate) fn dtype_text_arg(target: StrArg) -> PolarsResult<DataType> {
    dtype_from_text(unsafe { name_arg(target, "dtype text") }?)
}

/// The series cast to the dtype `target` spells: strictly when an Enum is
/// anywhere in it, as a cast to an Enum is, and otherwise as `series_cast`.
#[no_mangle]
pub extern "C" fn series_cast_text(
    s_ptr: *const Series,
    target: StrArg,
) -> *mut Series {
    boxed_result(|| {
        let s = unsafe { deref_arg(s_ptr, "series") }?;
        let dtype = dtype_text_arg(target)?;
        if holds_enum(&dtype) {
            s.strict_cast(&dtype)
        } else {
            s.cast(&dtype)
        }
    })
}

#[no_mangle]
pub extern "C" fn series_std_v2(
    s_ptr: *const Series,
    ddof: u8,
) -> CompatOptF64 {
    with_series(s_ptr, CompatOptF64::FAILED, |s| {
        Ok(CompatOptF64::from_option(s.std(ddof)))
    })
}

#[no_mangle]
pub extern "C" fn series_var_v2(
    s_ptr: *const Series,
    ddof: u8,
) -> CompatOptF64 {
    with_series(s_ptr, CompatOptF64::FAILED, |s| {
        Ok(CompatOptF64::from_option(s.var(ddof)))
    })
}

#[no_mangle]
pub extern "C" fn series_quantile_v2(
    s_ptr: *const Series,
    quantile: f64,
    interpol: u8,
) -> CompatOptF64 {
    with_series(s_ptr, CompatOptF64::FAILED, |s| {
        let method = match interpol {
            0 => QuantileMethod::Nearest,
            1 => QuantileMethod::Linear,
            2 => QuantileMethod::Lower,
            3 => QuantileMethod::Higher,
            4 => QuantileMethod::Midpoint,
            n => {
                polars_bail!(ComputeError: "unknown quantile method code {}", n)
            }
        };
        let casted = s.cast(&DataType::Float64)?;
        Ok(CompatOptF64::from_option(
            casted.f64()?.quantile(quantile, method)?,
        ))
    })
}
