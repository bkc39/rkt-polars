use crate::prelude::*;
use crate::{boxed_result, deref_arg, slice_or_empty};
use polars_arrow::array::{FixedSizeListArray, ListArray};
use polars_arrow::bitmap::Bitmap;
use polars_arrow::offset::OffsetsBuffer;

/// The physical values of `s` as one chunk.
fn one_chunk(s: &Series) -> ArrayRef {
    s.rechunk().chunks()[0].clone()
}

/// The first `rows` bytes at `valid` as a validity, `None` when `valid` is
/// NULL or no byte is 0.
///
/// # Safety
/// A non-NULL `valid` points to `valid_len` initialised bytes.
unsafe fn validity_arg(
    valid: *const u8,
    valid_len: usize,
    rows: usize,
) -> PolarsResult<Option<Bitmap>> {
    polars_ensure!(
        valid.is_null() || rows <= valid_len,
        ComputeError: "validity buffer holds {} of {} rows", valid_len, rows
    );
    if valid.is_null() {
        return Ok(None);
    }
    let bits: Bitmap = std::slice::from_raw_parts(valid, rows)
        .iter()
        .map(|byte| *byte != 0)
        .collect();
    Ok((bits.unset_bits() > 0).then_some(bits))
}

fn check_offsets(offsets: &[i64], len: usize) -> PolarsResult<()> {
    polars_ensure!(
        offsets[0] == 0,
        ComputeError: "offsets start at {}, not 0", offsets[0]
    );
    if let Some((row, pair)) = offsets
        .windows(2)
        .enumerate()
        .find(|(_, pair)| pair[1] < pair[0])
    {
        polars_bail!(
            ComputeError: "offsets fall from {} to {} after row {}",
            pair[0],
            pair[1],
            row
        );
    }
    let last = offsets[offsets.len() - 1];
    polars_ensure!(
        usize::try_from(last) == Ok(len),
        ComputeError: "offsets end at {}, but the inner series has {} values",
        last,
        len
    );
    Ok(())
}

/// A List series of `offsets_len - 1` rows, named "": row i holds
/// inner[offsets[i]..offsets[i+1]], and is null where `valid` (NULL when no
/// row is null) holds 0. Offsets start at 0, never fall, and end at
/// inner.len(). The dtype is List(inner.dtype()), logical inner dtypes kept.
/// `inner` is borrowed: the result shares its buffers (rechunked to one
/// chunk first).
#[no_mangle]
pub extern "C" fn series_new_list(
    inner: *const Series,
    offsets: *const i64,
    offsets_len: usize,
    valid: *const u8,
    valid_len: usize,
) -> *mut Series {
    boxed_result(|| {
        let inner = unsafe { deref_arg(inner, "series") }?;
        let offsets = match unsafe { slice_or_empty(offsets, offsets_len) } {
            Some(offsets) if !offsets.is_empty() => offsets,
            _ => polars_bail!(ComputeError: "offsets buffer is empty"),
        };
        check_offsets(offsets, inner.len())?;
        let validity =
            unsafe { validity_arg(valid, valid_len, offsets.len() - 1) }?;
        let values = one_chunk(inner);
        let offsets: OffsetsBuffer<i64> = offsets.to_vec().try_into()?;
        let arr = ListArray::<i64>::try_new(
            ListArray::<i64>::default_datatype(values.dtype().clone()),
            offsets,
            values,
            validity,
        )?;
        Ok(unsafe {
            Series::from_chunks_and_dtype_unchecked(
                PlSmallStr::EMPTY,
                vec![Box::new(arr) as ArrayRef],
                &DataType::List(Box::new(inner.dtype().clone())),
            )
        })
    })
}

/// An Array series of `rows` rows of `width`, named "": row i holds
/// inner[i*width..(i+1)*width], null where `valid` holds 0 (its slots stay
/// in `inner`). inner.len() == rows * width, so width 0 takes an empty
/// inner and any `rows`. Dtype Array(inner.dtype(), width). Borrows `inner`.
#[no_mangle]
pub extern "C" fn series_new_array(
    inner: *const Series,
    width: usize,
    rows: usize,
    valid: *const u8,
    valid_len: usize,
) -> *mut Series {
    boxed_result(|| {
        let inner = unsafe { deref_arg(inner, "series") }?;
        let Some(need) = rows.checked_mul(width) else {
            polars_bail!(
                ComputeError: "{} rows of width {} overflow", rows, width
            );
        };
        polars_ensure!(
            need == inner.len(),
            ComputeError: "{} rows of width {} need {} values, \
                but the inner series has {}",
            rows,
            width,
            need,
            inner.len()
        );
        let validity = unsafe { validity_arg(valid, valid_len, rows) }?;
        let values = one_chunk(inner);
        let arr = FixedSizeListArray::try_new(
            FixedSizeListArray::default_datatype(values.dtype().clone(), width),
            rows,
            values,
            validity,
        )?;
        Ok(unsafe {
            Series::from_chunks_and_dtype_unchecked(
                PlSmallStr::EMPTY,
                vec![Box::new(arr) as ArrayRef],
                &DataType::Array(Box::new(inner.dtype().clone()), width),
            )
        })
    })
}

/// A Struct series of `rows` rows, named "", whose fields are the given
/// series in order, each named by its own name and each exactly `rows`
/// long (no broadcast of a length-1 field). Null where `valid` holds 0;
/// polars' null propagation then nulls the fields under a null row. Zero
/// fields (`fields` may be NULL when `fields_len` is 0) gives a 0-field
/// struct of `rows` rows. Borrows every field.
#[no_mangle]
pub extern "C" fn series_new_struct(
    fields: *const *const Series,
    fields_len: usize,
    rows: usize,
    valid: *const u8,
    valid_len: usize,
) -> *mut Series {
    boxed_result(|| {
        let fields = unsafe { slice_or_empty(fields, fields_len) }.ok_or_else(
            || polars_err!(ComputeError: "fields buffer is null"),
        )?;
        let fields = fields
            .iter()
            .enumerate()
            .map(|(i, &field)| unsafe {
                deref_arg(field, &format!("field {}", i))
            })
            .collect::<PolarsResult<Vec<&Series>>>()?;
        let mut names = PlHashSet::with_capacity(fields.len());
        for field in &fields {
            polars_ensure!(
                field.len() == rows,
                ComputeError: "field \"{}\" has {} rows, not {}",
                field.name(),
                field.len(),
                rows
            );
            polars_ensure!(
                names.insert(field.name()),
                duplicate_field = field.name()
            );
        }
        let validity = unsafe { validity_arg(valid, valid_len, rows) }?;
        let ca = StructChunked::from_series(
            PlSmallStr::EMPTY,
            rows,
            fields.iter().copied(),
        )?;
        Ok(ca
            .rechunk()
            .into_owned()
            .with_outer_validity(validity)
            .into_series())
    })
}
