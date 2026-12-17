use crate::prelude::*;
use crate::{boxed_result, deref_arg};

pub const COPY_BAD_ARGUMENTS: i64 = -1;
pub const COPY_WRONG_DTYPE: i64 = -2;

fn row_range(s: &Series, start: usize, count: usize) -> Option<Series> {
    let end = start.checked_add(count)?;
    (end <= s.len()).then(|| s.slice(start as i64, count))
}

fn room_for(
    count: usize,
    dst: *const u8,
    dst_len: usize,
    valid: *const u8,
    valid_len: usize,
) -> bool {
    count <= dst_len
        && (count == 0 || !dst.is_null())
        && (valid.is_null() || count <= valid_len)
}

unsafe fn write_bits(
    bits: Option<impl IntoIterator<Item = bool>>,
    out: *mut u8,
    len: usize,
) {
    let out = std::slice::from_raw_parts_mut(out, len);
    match bits {
        Some(bits) => {
            for (slot, bit) in out.iter_mut().zip(bits) {
                *slot = bit as u8;
            }
        }
        None => out.fill(1),
    }
}

unsafe fn copy_physical<T: PolarsNumericType>(
    ca: &ChunkedArray<T>,
    dst: *mut T::Native,
    valid: *mut u8,
) -> i64 {
    let mut row = 0;
    for arr in ca.downcast_iter() {
        let values = arr.values().as_slice();
        ptr::copy_nonoverlapping(values.as_ptr(), dst.add(row), values.len());
        if !valid.is_null() {
            write_bits(arr.validity(), valid.add(row), values.len());
        }
        row += values.len();
    }
    ca.null_count() as i64
}

macro_rules! series_copy_physical {
    ($name:ident, $native:ident) => {
        #[no_mangle]
        pub extern "C" fn $name(
            s_ptr: *const Series,
            start: usize,
            count: usize,
            dst: *mut $native,
            dst_len: usize,
            valid: *mut u8,
            valid_len: usize,
        ) -> i64 {
            let Some(s) = (unsafe { s_ptr.as_ref() }) else {
                return COPY_BAD_ARGUMENTS;
            };
            let physical = s.to_physical_repr();
            if physical.$native().is_err() {
                return COPY_WRONG_DTYPE;
            }
            let Some(rows) = row_range(&physical, start, count) else {
                return COPY_BAD_ARGUMENTS;
            };
            if !room_for(count, dst as *const u8, dst_len, valid, valid_len) {
                return COPY_BAD_ARGUMENTS;
            }
            match rows.$native() {
                Ok(ca) if count > 0 => unsafe { copy_physical(ca, dst, valid) },
                _ => 0,
            }
        }
    };
}

series_copy_physical!(series_copy_i8, i8);
series_copy_physical!(series_copy_i16, i16);
series_copy_physical!(series_copy_i32, i32);
series_copy_physical!(series_copy_i64, i64);
series_copy_physical!(series_copy_u8, u8);
series_copy_physical!(series_copy_u16, u16);
series_copy_physical!(series_copy_u32, u32);
series_copy_physical!(series_copy_u64, u64);
series_copy_physical!(series_copy_f32, f32);
series_copy_physical!(series_copy_f64, f64);

#[no_mangle]
pub extern "C" fn series_copy_bool(
    s_ptr: *const Series,
    start: usize,
    count: usize,
    dst: *mut u8,
    dst_len: usize,
    valid: *mut u8,
    valid_len: usize,
) -> i64 {
    let Some(s) = (unsafe { s_ptr.as_ref() }) else {
        return COPY_BAD_ARGUMENTS;
    };
    if s.bool().is_err() {
        return COPY_WRONG_DTYPE;
    }
    let Some(rows) = row_range(s, start, count) else {
        return COPY_BAD_ARGUMENTS;
    };
    if !room_for(count, dst, dst_len, valid, valid_len) {
        return COPY_BAD_ARGUMENTS;
    }
    let Ok(ca) = rows.bool() else {
        return COPY_WRONG_DTYPE;
    };
    if count == 0 {
        return 0;
    }
    let mut row = 0;
    for arr in ca.downcast_iter() {
        unsafe {
            write_bits(Some(arr.values()), dst.add(row), arr.len());
            if !valid.is_null() {
                write_bits(arr.validity(), valid.add(row), arr.len());
            }
        }
        row += arr.len();
    }
    ca.null_count() as i64
}

fn byte_rows<T: PolarsDataType>(
    s_ptr: *const Series,
    start: usize,
    count: usize,
    typed: fn(&Series) -> PolarsResult<&ChunkedArray<T>>,
) -> Result<ChunkedArray<T>, i64> {
    let s = unsafe { s_ptr.as_ref() }.ok_or(COPY_BAD_ARGUMENTS)?;
    typed(s).map_err(|_| COPY_WRONG_DTYPE)?;
    let rows = row_range(s, start, count).ok_or(COPY_BAD_ARGUMENTS)?;
    typed(&rows).cloned().map_err(|_| COPY_WRONG_DTYPE)
}

fn byte_len<'a>(
    values: impl Iterator<Item = Option<&'a [u8]>>,
    limit: usize,
) -> i64 {
    values
        .flatten()
        .map(|bytes| bytes.len().min(limit))
        .sum::<usize>() as i64
}

#[allow(clippy::too_many_arguments)]
fn copy_bytes<'a, I: Iterator<Item = Option<&'a [u8]>>>(
    values: impl Fn() -> I,
    count: usize,
    null_count: usize,
    limit: usize,
    buf: *mut u8,
    buf_len: usize,
    offsets: *mut i64,
    offsets_len: usize,
    lens: *mut i64,
    lens_len: usize,
    valid: *mut u8,
    valid_len: usize,
) -> i64 {
    let total = byte_len(values(), limit) as usize;
    if offsets.is_null()
        || offsets_len <= count
        || total > buf_len
        || (buf.is_null() && total > 0)
        || !(lens.is_null() || count <= lens_len)
        || !(valid.is_null() || count <= valid_len)
    {
        return COPY_BAD_ARGUMENTS;
    }
    let offsets = unsafe { std::slice::from_raw_parts_mut(offsets, count + 1) };
    let mut end = 0;
    offsets[0] = 0;
    for (row, value) in values().enumerate() {
        if let Some(bytes) = value.filter(|bytes| !bytes.is_empty()) {
            let shown = bytes.len().min(limit);
            unsafe {
                ptr::copy_nonoverlapping(bytes.as_ptr(), buf.add(end), shown);
            }
            end += shown;
        }
        if !lens.is_null() {
            unsafe { *lens.add(row) = value.map_or(0, <[u8]>::len) as i64 };
        }
        if !valid.is_null() {
            unsafe { *valid.add(row) = value.is_some() as u8 };
        }
        offsets[row + 1] = end as i64;
    }
    null_count as i64
}

#[no_mangle]
pub extern "C" fn series_str_byte_len(
    s_ptr: *const Series,
    start: usize,
    count: usize,
) -> i64 {
    match byte_rows(s_ptr, start, count, Series::str) {
        Ok(ca) => byte_len(ca.iter().map(|v| v.map(str::as_bytes)), usize::MAX),
        Err(code) => code,
    }
}

#[no_mangle]
pub extern "C" fn series_copy_str(
    s_ptr: *const Series,
    start: usize,
    count: usize,
    buf: *mut u8,
    buf_len: usize,
    offsets: *mut i64,
    offsets_len: usize,
    valid: *mut u8,
    valid_len: usize,
) -> i64 {
    match byte_rows(s_ptr, start, count, Series::str) {
        Ok(ca) => copy_bytes(
            || ca.iter().map(|v| v.map(str::as_bytes)),
            count,
            ca.null_count(),
            usize::MAX,
            buf,
            buf_len,
            offsets,
            offsets_len,
            ptr::null_mut(),
            0,
            valid,
            valid_len,
        ),
        Err(code) => code,
    }
}

#[no_mangle]
pub extern "C" fn series_binary_byte_len(
    s_ptr: *const Series,
    start: usize,
    count: usize,
    max_value_len: usize,
) -> i64 {
    match byte_rows(s_ptr, start, count, Series::binary) {
        Ok(ca) => byte_len(ca.iter(), max_value_len),
        Err(code) => code,
    }
}

#[no_mangle]
pub extern "C" fn series_copy_binary(
    s_ptr: *const Series,
    start: usize,
    count: usize,
    max_value_len: usize,
    buf: *mut u8,
    buf_len: usize,
    offsets: *mut i64,
    offsets_len: usize,
    lens: *mut i64,
    lens_len: usize,
    valid: *mut u8,
    valid_len: usize,
) -> i64 {
    match byte_rows(s_ptr, start, count, Series::binary) {
        Ok(ca) => copy_bytes(
            || ca.iter(),
            count,
            ca.null_count(),
            max_value_len,
            buf,
            buf_len,
            offsets,
            offsets_len,
            lens,
            lens_len,
            valid,
            valid_len,
        ),
        Err(code) => code,
    }
}

#[no_mangle]
pub extern "C" fn series_copy_cat(
    s_ptr: *const Series,
    start: usize,
    count: usize,
    dst: *mut u32,
    dst_len: usize,
    valid: *mut u8,
    valid_len: usize,
) -> *mut Series {
    let Some(s) = (unsafe { s_ptr.as_ref() }) else {
        return ptr::null_mut();
    };
    let Ok(mapping) = s.dtype().cat_mapping() else {
        return ptr::null_mut();
    };
    let Some(rows) = row_range(s, start, count) else {
        return ptr::null_mut();
    };
    if !room_for(count, dst as *const u8, dst_len, valid, valid_len) {
        return ptr::null_mut();
    }
    let Ok(codes) = rows.to_physical_repr().cast(&DataType::UInt32) else {
        return ptr::null_mut();
    };
    let Ok(codes) = codes.u32() else {
        return ptr::null_mut();
    };
    let mut local = PlHashMap::<u32, u32>::new();
    let mut table = Vec::new();
    for (row, code) in codes.iter().enumerate() {
        let index = code.map_or(0, |code| {
            *local.entry(code).or_insert_with(|| {
                table.push(mapping.cat_to_str(code).unwrap_or_default());
                (table.len() - 1) as u32
            })
        });
        unsafe {
            *dst.add(row) = index;
            if !valid.is_null() {
                *valid.add(row) = code.is_some() as u8;
            }
        }
    }
    Box::into_raw(Box::new(Series::new(PlSmallStr::EMPTY, table)))
}

#[no_mangle]
pub extern "C" fn series_copy_decimal(
    s_ptr: *const Series,
    start: usize,
    count: usize,
    dst: *mut u64,
    dst_len: usize,
    valid: *mut u8,
    valid_len: usize,
) -> i64 {
    let Some(s) = (unsafe { s_ptr.as_ref() }) else {
        return COPY_BAD_ARGUMENTS;
    };
    if s.decimal().is_err() {
        return COPY_WRONG_DTYPE;
    }
    let Some(rows) = row_range(s, start, count) else {
        return COPY_BAD_ARGUMENTS;
    };
    let words = count.checked_mul(2).unwrap_or(usize::MAX);
    if !room_for(words, dst as *const u8, dst_len, ptr::null(), 0)
        || !(valid.is_null() || count <= valid_len)
    {
        return COPY_BAD_ARGUMENTS;
    }
    let Ok(ca) = rows.decimal() else {
        return COPY_WRONG_DTYPE;
    };
    for (row, value) in ca.physical().iter().enumerate() {
        let bits = value.unwrap_or(0) as u128;
        unsafe {
            *dst.add(2 * row) = bits as u64;
            *dst.add(2 * row + 1) = (bits >> 64) as u64;
            if !valid.is_null() {
                *valid.add(row) = value.is_some() as u8;
            }
        }
    }
    ca.null_count() as i64
}

struct Strided {
    dst: *mut f64,
    offset: usize,
    stride: usize,
    null_value: f64,
}

impl Strided {
    unsafe fn put(&self, row: usize, value: f64) {
        *self.dst.add(self.offset + row * self.stride) = value;
    }
}

fn to_f64<N: NumericNative>(v: N) -> f64 {
    v.as_()
}

unsafe fn copy_as_f64<T: PolarsNumericType>(
    ca: &ChunkedArray<T>,
    out: &Strided,
) {
    let mut row = 0;
    for arr in ca.downcast_iter() {
        let values = arr.values().as_slice();
        if out.stride == 1 {
            let dst = std::slice::from_raw_parts_mut(
                out.dst.add(out.offset + row),
                values.len(),
            );
            for (slot, v) in dst.iter_mut().zip(values) {
                *slot = to_f64(*v);
            }
        } else {
            for (k, v) in values.iter().enumerate() {
                out.put(row + k, to_f64(*v));
            }
        }
        if let Some(bits) = arr.validity().filter(|bits| bits.unset_bits() > 0)
        {
            for (k, ok) in bits.iter().enumerate() {
                if !ok {
                    out.put(row + k, out.null_value);
                }
            }
        }
        row += values.len();
    }
}

unsafe fn copy_bool_as_f64(ca: &BooleanChunked, out: &Strided) {
    for (row, value) in ca.iter().enumerate() {
        out.put(row, value.map_or(out.null_value, f64::from));
    }
}

unsafe fn copy_null_as_f64(len: usize, out: &Strided) {
    for row in 0..len {
        out.put(row, out.null_value);
    }
}

fn first_null(s: &Series) -> usize {
    if s.dtype() == &DataType::Null {
        return 0;
    }
    let mut row = 0;
    for arr in s.chunks() {
        let null = arr
            .validity()
            .and_then(|bits| bits.iter().position(|ok| !ok));
        if let Some(k) = null {
            return row + k;
        }
        row += arr.len();
    }
    row
}

fn f64_convertible(dtype: &DataType) -> bool {
    dtype.is_numeric() || matches!(dtype, DataType::Boolean | DataType::Null)
}

#[no_mangle]
pub extern "C" fn series_copy_as_f64(
    s_ptr: *const Series,
    dst: *mut f64,
    dst_len: usize,
    offset: usize,
    stride: usize,
    null_value: f64,
) -> i64 {
    let Some(s) = (unsafe { s_ptr.as_ref() }) else {
        return COPY_BAD_ARGUMENTS;
    };
    if !f64_convertible(s.dtype()) {
        return COPY_WRONG_DTYPE;
    }
    let n = s.len();
    if stride == 0 {
        return COPY_BAD_ARGUMENTS;
    }
    if n == 0 {
        return 0;
    }
    let last = (n - 1)
        .checked_mul(stride)
        .and_then(|span| span.checked_add(offset));
    if dst.is_null() || !matches!(last, Some(last) if last < dst_len) {
        return COPY_BAD_ARGUMENTS;
    }
    let out = Strided {
        dst,
        offset,
        stride,
        null_value,
    };
    let copied = unsafe {
        match s.dtype() {
            DataType::Int8 => s.i8().map(|ca| copy_as_f64(ca, &out)),
            DataType::Int16 => s.i16().map(|ca| copy_as_f64(ca, &out)),
            DataType::Int32 => s.i32().map(|ca| copy_as_f64(ca, &out)),
            DataType::Int64 => s.i64().map(|ca| copy_as_f64(ca, &out)),
            DataType::UInt8 => s.u8().map(|ca| copy_as_f64(ca, &out)),
            DataType::UInt16 => s.u16().map(|ca| copy_as_f64(ca, &out)),
            DataType::UInt32 => s.u32().map(|ca| copy_as_f64(ca, &out)),
            DataType::UInt64 => s.u64().map(|ca| copy_as_f64(ca, &out)),
            DataType::Float32 => s.f32().map(|ca| copy_as_f64(ca, &out)),
            DataType::Float64 => s.f64().map(|ca| copy_as_f64(ca, &out)),
            DataType::Boolean => s.bool().map(|ca| copy_bool_as_f64(ca, &out)),
            DataType::Null => {
                copy_null_as_f64(n, &out);
                Ok(())
            }
            _ => return COPY_WRONG_DTYPE,
        }
    };
    match copied {
        Ok(()) => first_null(s) as i64,
        Err(_) => COPY_WRONG_DTYPE,
    }
}

fn window(s: &Series, start: usize, count: usize) -> PolarsResult<Series> {
    row_range(s, start, count).ok_or_else(|| {
        polars_err!(
            ComputeError: "rows {}..{} out of range for a series of length {}",
            start,
            start as u128 + count as u128,
            s.len()
        )
    })
}

fn validity_room(
    count: usize,
    valid: *mut u8,
    valid_len: usize,
) -> PolarsResult<()> {
    polars_ensure!(
        valid.is_null() || count <= valid_len,
        ComputeError: "validity buffer holds {} of {} rows", valid_len, count
    );
    Ok(())
}

unsafe fn write_validity(rows: &Series, valid: *mut u8) {
    if valid.is_null() {
        return;
    }
    let mut row = 0;
    for arr in rows.chunks() {
        write_bits(arr.validity(), valid.add(row), arr.len());
        row += arr.len();
    }
}

/// `get_inner` reads a chunk's values whole, ignoring its offsets, so each
/// chunk's values are cut to its own span and its offsets rebased.
fn list_spans(ca: &ListChunked, offsets: &mut [i64]) -> Series {
    let ca = ca.propagate_nulls().unwrap_or_else(|| ca.clone());
    let mut values = Vec::with_capacity(ca.chunks().len());
    let mut row = 0;
    let mut total = 0;
    offsets[0] = 0;
    for arr in ca.downcast_iter() {
        let first = *arr.offsets().first();
        for (k, end) in arr.offsets().as_slice()[1..].iter().enumerate() {
            offsets[row + k + 1] = total + (end - first);
        }
        let len = *arr.offsets().last() - first;
        values.push(arr.values().sliced(first as usize, len as usize));
        total += len;
        row += arr.len();
    }
    unsafe {
        Series::from_chunks_and_dtype_unchecked(
            ca.name().clone(),
            values,
            ca.inner_dtype(),
        )
    }
}

fn array_spans(ca: &ArrayChunked, offsets: &mut [i64]) -> Series {
    let ca = ca.propagate_nulls().unwrap_or_else(|| ca.clone());
    let width = ca.width() as i64;
    for (row, slot) in offsets.iter_mut().enumerate() {
        *slot = row as i64 * width;
    }
    let values = ca.downcast_iter().map(|arr| arr.values().clone()).collect();
    unsafe {
        Series::from_chunks_and_dtype_unchecked(
            ca.name().clone(),
            values,
            ca.inner_dtype(),
        )
    }
}

/// Rows [start, start+count) of a List or Array series as count+1 offsets,
/// rebased to 0, into one inner series holding exactly those rows' elements;
/// an element under a null row is null.
#[no_mangle]
pub extern "C" fn series_copy_list(
    s_ptr: *const Series,
    start: usize,
    count: usize,
    offsets: *mut i64,
    offsets_len: usize,
    valid: *mut u8,
    valid_len: usize,
) -> *mut Series {
    boxed_result(|| {
        let s = unsafe { deref_arg(s_ptr, "series") }?;
        polars_ensure!(
            matches!(s.dtype(), DataType::List(_) | DataType::Array(_, _)),
            ComputeError: "expected a list or array series, got {}", s.dtype()
        );
        let rows = window(s, start, count)?;
        polars_ensure!(
            !offsets.is_null(),
            ComputeError: "offsets buffer is null"
        );
        polars_ensure!(
            count < offsets_len,
            ComputeError: "offsets buffer holds {} of {} entries",
            offsets_len,
            count + 1
        );
        validity_room(count, valid, valid_len)?;
        let offsets =
            unsafe { std::slice::from_raw_parts_mut(offsets, count + 1) };
        let inner = match rows.dtype() {
            DataType::List(_) => list_spans(rows.list()?, offsets),
            _ => array_spans(rows.array()?, offsets),
        };
        unsafe { write_validity(&rows, valid) };
        Ok(inner)
    })
}

/// polars' own struct null propagation keeps a later field's values under
/// a null row when that field's validity already covers every valid row, so
/// each field is masked by the row validity here.
fn fields_under(ca: &StructChunked) -> PolarsResult<DataFrame> {
    let columns = ca
        .struct_fields()
        .iter()
        .enumerate()
        .map(|(i, field)| {
            let chunks = ca
                .downcast_iter()
                .map(|arr| {
                    let values = &arr.values()[i];
                    match (values.validity(), arr.validity()) {
                        (_, None) => values.clone(),
                        (None, outer) => values.with_validity(outer.cloned()),
                        (Some(inner), Some(outer)) => {
                            values.with_validity(Some(inner & outer))
                        }
                    }
                })
                .collect();
            let field = unsafe {
                Series::from_chunks_and_dtype_unchecked(
                    field.name().clone(),
                    chunks,
                    field.dtype(),
                )
            };
            field.into_column()
        })
        .collect();
    DataFrame::new(ca.len(), columns)
}

/// Rows [start, start+count) of a Struct series as a frame of its fields,
/// one column per field in field order; a field value under a null row is
/// null.
#[no_mangle]
pub extern "C" fn series_copy_struct(
    s_ptr: *const Series,
    start: usize,
    count: usize,
    valid: *mut u8,
    valid_len: usize,
) -> *mut DataFrame {
    boxed_result(|| {
        let s = unsafe { deref_arg(s_ptr, "series") }?;
        polars_ensure!(
            matches!(s.dtype(), DataType::Struct(_)),
            ComputeError: "expected a struct series, got {}", s.dtype()
        );
        let rows = window(s, start, count)?;
        validity_room(count, valid, valid_len)?;
        let fields = fields_under(rows.struct_()?)?;
        unsafe { write_validity(&rows, valid) };
        Ok(fields)
    })
}
