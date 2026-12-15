//! A dtype as text, in the grammar `polars/private/dtype-text.rkt` prints
//! and reads: the canonical datum's Racket syntax, enum categories written
//! as strings, one space between items.

use crate::prelude::*;

pub(crate) const MAX_DTYPE_TEXT_DEPTH: usize = 256;

/// Total over DataType; never panics.
pub(crate) fn dtype_to_text(dtype: &DataType) -> String {
    unimplemented!("dtype_to_text {dtype:?}")
}

/// Whether any leaf is an Enum.
pub(crate) fn holds_enum(dtype: &DataType) -> bool {
    unimplemented!("holds_enum {dtype:?}")
}

/// The dtype `text` spells; the inverse of `dtype_to_text` but on `unknown`.
pub(crate) fn dtype_from_text(text: &str) -> PolarsResult<DataType> {
    unimplemented!("dtype_from_text {text}")
}
