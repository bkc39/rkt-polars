mod csv;
mod dtype;
mod dtype_text;
mod json;
mod ndjson;
mod optionals;
mod parquet;
mod shape;
mod temporal;

pub use self::csv::{CompatCsvOptions, CompatCsvWriteOptions};
#[cfg(test)]
pub(crate) use self::dtype::compat_time_unit_from_polars;
pub(crate) use self::dtype::{
    compat_dtype_from_polars, polars_dtype_from_compat,
};
pub use self::dtype::{CompatDType, CompatDTypeTag, CompatTimeUnit};
#[cfg(test)]
pub(crate) use self::dtype_text::MAX_DTYPE_TEXT_DEPTH;
pub(crate) use self::dtype_text::{dtype_from_text, dtype_to_text, holds_enum};
pub use self::json::CompatJsonOptions;
pub use self::ndjson::CompatNdjsonOptions;
pub use self::optionals::{
    CompatOptBool, CompatOptF32, CompatOptF64, CompatOptI16, CompatOptI32,
    CompatOptI64, CompatOptI8, CompatOptU16, CompatOptU32, CompatOptU64,
    CompatOptU8,
};
pub use self::parquet::{CompatParquetReadOptions, CompatParquetWriteOptions};
pub use self::shape::Shape;
pub use self::temporal::{CompatOptYMD, YMD, YMDHMS};
