use crate::prelude::*;
use crate::{
    clear_last_error, collect_frame, decode_parquet_names, parquet_scan_with,
    record, select_names, write_frame, ColumnSelection, ColumnsArg,
    CompatParquetReadOptions, CompatParquetWriteOptions, PathRules, StrArg,
    StrListArg, IO_BAD_OPTIONS,
};
use polars::polars_utils::compression::{BrotliLevel, GzipLevel, ZstdLevel};

fn select_columns(
    mut lf: LazyFrame,
    selection: Option<ColumnSelection>,
) -> PolarsResult<LazyFrame> {
    let Some(selection) = selection else {
        return Ok(lf);
    };
    let schema = lf.collect_schema()?;
    let names = selection
        .positions(&schema)?
        .into_iter()
        .map(|at| schema.get_at_index(at).unwrap().0.clone());
    Ok(select_names(lf, names))
}

#[no_mangle]
#[allow(clippy::too_many_arguments)]
pub extern "C" fn dataframe_read_parquet_with_options_v2(
    path: *const c_char,
    options: CompatParquetReadOptions,
    row_index_name: StrArg,
    include_file_paths: StrArg,
    columns_kind: u8,
    column_names: StrListArg,
    column_indices: *const i64,
    columns_len: usize,
) -> *mut DataFrame {
    collect_frame(
        path,
        PathRules {
            glob: options.glob,
            directory: true,
        },
        |path| {
            let names =
                decode_parquet_names(row_index_name, include_file_paths)?;
            let columns = ColumnsArg {
                kind: columns_kind,
                names: column_names,
                indices: column_indices,
                len: columns_len,
            };
            let selection = columns.decode()?;
            select_columns(parquet_scan_with(path, &options, names)?, selection)
        },
    )
}

fn level<T>(
    options: &CompatParquetWriteOptions,
    codec: &str,
    make: impl FnOnce(i32) -> PolarsResult<T>,
) -> PolarsResult<Option<T>> {
    let level = options.compression_level;
    options
        .has_compression_level
        .then(|| {
            make(level).map_err(|err| {
                polars_err!(
                    ComputeError: "compression level {} is out of range for {}: {}",
                    level, codec, err
                )
            })
        })
        .transpose()
}

pub(crate) fn parquet_compression(
    options: &CompatParquetWriteOptions,
) -> PolarsResult<ParquetCompression> {
    Ok(match options.compression {
        0 => ParquetCompression::Uncompressed,
        1 => ParquetCompression::Snappy,
        2 => ParquetCompression::Gzip(level(options, "gzip", |l| {
            GzipLevel::try_new(u8::try_from(l).unwrap_or(u8::MAX))
        })?),
        3 => ParquetCompression::Brotli(level(options, "brotli", |l| {
            BrotliLevel::try_new(u32::try_from(l).unwrap_or(u32::MAX))
        })?),
        4 => ParquetCompression::Lz4Raw,
        5 => ParquetCompression::Zstd(level(
            options,
            "zstd",
            ZstdLevel::try_new,
        )?),
        code => polars_bail!(ComputeError: "unknown compression {}", code),
    })
}

pub(crate) fn parquet_write_options(
    options: &CompatParquetWriteOptions,
) -> PolarsResult<ParquetWriteOptions> {
    let bit = |n: u8| options.statistics & (1 << n) != 0;
    Ok(ParquetWriteOptions {
        compression: parquet_compression(options)?,
        statistics: StatisticsOptions {
            min_value: bit(0),
            max_value: bit(1),
            distinct_count: bit(2),
            null_count: bit(3),
            ..StatisticsOptions::empty()
        },
        row_group_size: options
            .has_row_group_size
            .then_some(options.row_group_size)
            .filter(|&rows| rows > 0),
        data_page_size: options
            .has_data_page_size
            .then_some(options.data_page_size),
        ..Default::default()
    })
}

fn write_parquet(
    file: &mut std::fs::File,
    df: &mut DataFrame,
    options: &ParquetWriteOptions,
) -> PolarsResult<()> {
    let writer = options.to_writer(file);
    let Some(rows) = options.row_group_size else {
        return writer.finish(df).map(|_| ());
    };
    let mut batched = writer.batched(df.schema())?;
    for offset in (0..df.height()).step_by(rows) {
        let mut group = df.slice(offset as i64, rows);
        group.rechunk_mut_par();
        batched.write_batch(&group)?;
    }
    batched.finish().map(|_| ())
}

#[no_mangle]
pub extern "C" fn dataframe_write_parquet_with_options(
    df_ptr: *mut DataFrame,
    path: *const c_char,
    options: CompatParquetWriteOptions,
) -> i32 {
    clear_last_error();
    let Some(write_options) = record(parquet_write_options(&options)) else {
        return IO_BAD_OPTIONS;
    };
    write_frame(df_ptr, path, |file, df| {
        write_parquet(file, df, &write_options)
    })
}
