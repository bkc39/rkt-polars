use crate::prelude::*;
use crate::{str_list_arg, StrListArg};

const COLUMNS_ALL: u8 = 0;
const COLUMNS_BY_NAME: u8 = 1;
const COLUMNS_BY_INDEX: u8 = 2;

/// A reader's `#:columns`, as `columns->arguments` in
/// `polars/private/io-contracts.rkt` splits it.
#[derive(Clone, Copy)]
pub(crate) struct ColumnsArg {
    pub(crate) kind: u8,
    pub(crate) names: StrListArg,
    pub(crate) indices: *const i64,
    pub(crate) len: usize,
}

#[derive(Clone)]
pub(crate) enum ColumnSelection {
    Names(Vec<PlSmallStr>),
    Indices(Vec<i64>),
}

impl ColumnsArg {
    /// `None` selects every column.
    pub(crate) fn decode(self) -> PolarsResult<Option<ColumnSelection>> {
        let ColumnsArg {
            kind,
            names,
            indices,
            len,
        } = self;
        let names = unsafe { str_list_arg(names) }?;
        polars_ensure!(
            kind == COLUMNS_BY_NAME || names.is_empty(),
            ComputeError: "column names are given with column selection {}",
            kind
        );
        Ok(match kind {
            COLUMNS_ALL => None,
            COLUMNS_BY_NAME => {
                polars_ensure!(
                    names.len() == len,
                    ComputeError: "{} column names are given for {} columns",
                    names.len(),
                    len
                );
                Some(ColumnSelection::Names(
                    names.into_iter().map(PlSmallStr::from).collect(),
                ))
            }
            COLUMNS_BY_INDEX if len == 0 => {
                Some(ColumnSelection::Indices(Vec::new()))
            }
            COLUMNS_BY_INDEX => {
                polars_ensure!(
                    !indices.is_null(),
                    ComputeError: "column indices are null"
                );
                let indices =
                    unsafe { std::slice::from_raw_parts(indices, len) };
                Some(ColumnSelection::Indices(indices.to_vec()))
            }
            _ => polars_bail!(
                ComputeError: "unknown column selection {}", kind
            ),
        })
    }
}

fn position(index: i64, width: usize) -> PolarsResult<usize> {
    let from_start = if index < 0 {
        index + width as i64
    } else {
        index
    };
    usize::try_from(from_start)
        .ok()
        .filter(|&at| at < width)
        .ok_or_else(|| {
            polars_err!(
                ComputeError: "column index {} is out of range for {} columns",
                index,
                width
            )
        })
}

impl ColumnSelection {
    pub(crate) fn is_empty(&self) -> bool {
        match self {
            ColumnSelection::Names(names) => names.is_empty(),
            ColumnSelection::Indices(indices) => indices.is_empty(),
        }
    }

    /// The selected positions in `schema`, in the order asked for.
    pub(crate) fn positions(
        &self,
        schema: &Schema,
    ) -> PolarsResult<Vec<usize>> {
        let positions: Vec<usize> = match self {
            ColumnSelection::Names(names) => {
                let missing: Vec<String> = names
                    .iter()
                    .filter(|name| !schema.contains(name))
                    .map(|name| format!("{:?}", name.as_str()))
                    .collect();
                polars_ensure!(
                    missing.is_empty(),
                    ComputeError: "columns not in the file: {}",
                    missing.join(", ")
                );
                names
                    .iter()
                    .filter_map(|name| schema.index_of(name))
                    .collect()
            }
            ColumnSelection::Indices(indices) => indices
                .iter()
                .map(|&index| position(index, schema.len()))
                .collect::<PolarsResult<_>>()?,
        };
        let mut seen = vec![false; schema.len()];
        for &at in &positions {
            polars_ensure!(
                !std::mem::replace(&mut seen[at], true),
                ComputeError: "column {:?} is selected more than once",
                schema.get_at_index(at).unwrap().0.as_str()
            );
        }
        Ok(positions)
    }
}

/// Unlike `col`, `Expr::Column` never reads a name as `*` or a regex.
pub(crate) fn select_names(
    lf: LazyFrame,
    names: impl IntoIterator<Item = PlSmallStr>,
) -> LazyFrame {
    lf.select(names.into_iter().map(Expr::Column).collect::<Vec<_>>())
}
