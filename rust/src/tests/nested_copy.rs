use super::test_util::*;
use super::*;

type Row = (bool, Vec<Option<i64>>);

fn some(values: &[i64]) -> Vec<Option<i64>> {
    values.iter().copied().map(Some).collect()
}

fn ints(values: &[Option<i64>]) -> Series {
    Series::new(PlSmallStr::EMPTY, values.to_vec())
}

fn validity(rows: &[Row]) -> Vec<bool> {
    rows.iter().map(|(valid, _)| *valid).collect()
}

/// `chunk` with `rows` as its own validity and its children untouched, so a
/// null row may hold non-null elements or field values.
fn masked(chunk: &ArrayRef, rows: &[bool]) -> ArrayRef {
    let bits = BooleanChunked::from_slice(PlSmallStr::EMPTY, rows);
    let bits = bits.downcast_iter().next().unwrap().values().clone();
    chunk.with_validity(Some(bits))
}

fn clean_list(rows: &[Row]) -> Series {
    let lists: Vec<Series> = rows.iter().map(|(_, xs)| ints(xs)).collect();
    Series::new("xs".into(), lists)
}

fn list_chunk(rows: &[Row]) -> ArrayRef {
    masked(&clean_list(rows).chunks()[0], &validity(rows))
}

fn int_list() -> DataType {
    DataType::List(Box::new(DataType::Int64))
}

fn int_array(width: usize) -> DataType {
    DataType::Array(Box::new(DataType::Int64), width)
}

fn list_series(chunks: Vec<ArrayRef>) -> Series {
    unsafe {
        ListChunked::from_chunks_and_dtype("xs".into(), chunks, int_list())
    }
    .into_series()
}

fn array_series(chunks: Vec<ArrayRef>, width: usize) -> Series {
    unsafe {
        ArrayChunked::from_chunks_and_dtype(
            "xs".into(),
            chunks,
            int_array(width),
        )
    }
    .into_series()
}

fn propagated(rows: &[Row]) -> Vec<Row> {
    rows.iter()
        .map(|(valid, xs)| match *valid {
            true => (true, xs.clone()),
            false => (false, vec![None; xs.len()]),
        })
        .collect()
}

fn list_rows_a() -> Vec<Row> {
    vec![
        (true, some(&[1, 2])),
        (true, some(&[3])),
        (false, some(&[4, 5])),
        (true, some(&[6])),
    ]
}

fn list_rows_b() -> Vec<Row> {
    vec![
        (true, vec![]),
        (true, vec![Some(7), None]),
        (false, vec![]),
        (true, some(&[9])),
        (false, some(&[10, 11])),
    ]
}

fn dirty_list() -> (Series, Vec<Row>) {
    let (a, b) = (list_rows_a(), list_rows_b());
    let s = list_series(vec![list_chunk(&a), list_chunk(&b)]);
    let rows: Vec<Row> = a.into_iter().chain(b).collect();
    (s, propagated(&rows))
}

struct Spans {
    offsets: Vec<i64>,
    valid: Vec<u8>,
    inner: Series,
}

fn copy_list(p: *const Series, start: usize, count: usize) -> Spans {
    let mut offsets = vec![-7; count + 1];
    let mut valid = vec![9; count];
    let inner = series_copy_list(
        p,
        start,
        count,
        offsets.as_mut_ptr(),
        offsets.len(),
        valid.as_mut_ptr(),
        valid.len(),
    );
    let inner = take_box(inner).unwrap_or_else(|| {
        panic!("rows {start}+{count}: {:?}", recorded_error())
    });
    Spans {
        offsets,
        valid,
        inner,
    }
}

fn decoded(spans: &Spans) -> Vec<Row> {
    let values: Vec<Option<i64>> = spans.inner.i64().unwrap().iter().collect();
    assert_eq!(spans.offsets[0], 0);
    assert_eq!(*spans.offsets.last().unwrap() as usize, values.len());
    assert!(spans.valid.iter().all(|v| *v <= 1), "{:?}", spans.valid);
    spans
        .offsets
        .windows(2)
        .zip(&spans.valid)
        .map(|(span, valid)| {
            (
                *valid == 1,
                values[span[0] as usize..span[1] as usize].to_vec(),
            )
        })
        .collect()
}

fn check_every_window(s: Series, expected: &[Row]) {
    let n = s.len();
    assert_eq!(n, expected.len());
    let p = boxed(s);
    for start in 0..=n {
        for count in 0..=n - start {
            let got = decoded(&copy_list(p, start, count));
            assert_eq!(got, expected[start..start + count].to_vec());
        }
    }
    take_box(p);
}

#[test]
fn a_dirty_list_keeps_elements_under_its_null_rows() {
    let (s, _) = dirty_list();
    assert_eq!(s.n_chunks(), 2);
    assert_eq!(s.null_count(), 3);
    assert_eq!(s.list().unwrap().get_inner().null_count(), 1);
}

#[test]
fn every_window_of_a_two_chunk_list_cuts_and_rebases_its_spans() {
    let (s, rows) = dirty_list();
    check_every_window(s.clone(), &rows);
    for (offset, len) in [(1, 4), (1, 7), (5, 4), (3, 2)] {
        let window = s.slice(offset as i64, len);
        check_every_window(window, &rows[offset..offset + len]);
    }
}

#[test]
fn an_empty_window_writes_one_offset_and_an_empty_inner() {
    let (s, _) = dirty_list();
    let p = boxed(s);
    for start in [0, 4, 9] {
        let spans = copy_list(p, start, 0);
        assert_eq!(spans.offsets, vec![0i64]);
        assert!(spans.valid.is_empty());
        assert_eq!(spans.inner.len(), 0);
        assert_eq!(spans.inner.dtype(), &DataType::Int64);
    }
    take_box(p);
}

#[test]
fn a_null_validity_buffer_is_not_written() {
    let (s, rows) = dirty_list();
    let p = boxed(s);
    let mut offsets = vec![-7; 4];
    let inner =
        series_copy_list(p, 1, 3, offsets.as_mut_ptr(), 4, ptr::null_mut(), 0);
    let inner = take_box(inner).expect("a copy without validity");
    assert_eq!(offsets, vec![0i64, 1, 3, 4]);
    let values: Vec<Option<i64>> = inner.i64().unwrap().iter().collect();
    let expected: Vec<Option<i64>> =
        rows[1..4].iter().flat_map(|(_, xs)| xs.clone()).collect();
    assert_eq!(values, expected);
    take_box(p);
}

fn array_rows(width: usize, k: i64) -> Vec<Row> {
    (0..3)
        .map(|row| {
            let first = k + 10 * row as i64;
            let mut xs =
                some(&(first..first + width as i64).collect::<Vec<_>>());
            if row == 2 && width > 0 {
                xs[0] = None;
            }
            (row != 1, xs)
        })
        .collect()
}

fn array_chunk(rows: &[Row], width: usize) -> ArrayRef {
    let clean = match width {
        0 => Series::full_null("xs".into(), rows.len(), &int_array(0)),
        _ => clean_list(rows).cast(&int_array(width)).unwrap(),
    };
    masked(&clean.chunks()[0], &validity(rows))
}

#[test]
fn every_window_of_a_two_chunk_array_spans_its_width() {
    for width in [0, 1, 2, 3] {
        let (a, b) = (array_rows(width, 0), array_rows(width, 100));
        let s = array_series(
            vec![array_chunk(&a, width), array_chunk(&b, width)],
            width,
        );
        assert_eq!(s.n_chunks(), 2);
        assert_eq!(s.null_count(), 2);
        let rows: Vec<Row> = a.into_iter().chain(b).collect();
        let rows = propagated(&rows);
        check_every_window(s.clone(), &rows);
        check_every_window(s.slice(1, 4), &rows[1..5]);
    }
}

#[test]
fn an_array_window_writes_offsets_at_multiples_of_its_width() {
    let rows = array_rows(3, 0);
    let p = boxed(array_series(vec![array_chunk(&rows, 3)], 3));
    let spans = copy_list(p, 1, 2);
    assert_eq!(spans.offsets, vec![0i64, 3, 6]);
    assert_eq!(spans.valid, vec![0u8, 1]);
    take_box(p);
}

type FieldRow = (bool, Option<i64>, Option<&'static str>);

fn struct_dtype() -> DataType {
    DataType::Struct(vec![
        Field::new("a".into(), DataType::Int64),
        Field::new("b".into(), DataType::String),
    ])
}

fn struct_chunk(rows: &[FieldRow]) -> ArrayRef {
    let a = Series::new(
        "a".into(),
        rows.iter().map(|(_, a, _)| *a).collect::<Vec<_>>(),
    );
    let b = Series::new(
        "b".into(),
        rows.iter().map(|(_, _, b)| *b).collect::<Vec<_>>(),
    );
    let clean =
        StructChunked::from_series("rec".into(), rows.len(), [a, b].iter())
            .unwrap();
    let valid: Vec<bool> = rows.iter().map(|(valid, _, _)| *valid).collect();
    masked(&clean.chunks()[0], &valid)
}

fn struct_series(chunks: Vec<ArrayRef>, dtype: DataType) -> Series {
    unsafe { StructChunked::from_chunks_and_dtype("rec".into(), chunks, dtype) }
        .into_series()
}

fn dirty_struct() -> (Series, Vec<FieldRow>) {
    let a: Vec<FieldRow> = vec![
        (true, Some(1), Some("p")),
        (false, Some(2), Some("q")),
        (true, None, Some("r")),
    ];
    let b: Vec<FieldRow> =
        vec![(true, Some(4), None), (false, Some(5), Some("s"))];
    let s =
        struct_series(vec![struct_chunk(&a), struct_chunk(&b)], struct_dtype());
    let rows = a
        .into_iter()
        .chain(b)
        .map(|row| match row {
            (false, _, _) => (false, None, None),
            row => row,
        })
        .collect();
    (s, rows)
}

fn copy_struct(
    p: *const Series,
    start: usize,
    count: usize,
) -> (DataFrame, Vec<u8>) {
    let mut valid = vec![9; count];
    let df =
        series_copy_struct(p, start, count, valid.as_mut_ptr(), valid.len());
    let df = take_box(df).unwrap_or_else(|| {
        panic!("rows {start}+{count}: {:?}", recorded_error())
    });
    assert_eq!(df.height(), count);
    (df, valid)
}

fn field(df: &DataFrame, name: &str) -> Series {
    df.column(name).unwrap().as_materialized_series().clone()
}

fn check_struct_windows(s: Series, expected: &[FieldRow]) {
    let n = s.len();
    let p = boxed(s);
    for start in 0..=n {
        for count in 0..=n - start {
            let (df, valid) = copy_struct(p, start, count);
            let names: Vec<&str> =
                df.get_column_names().iter().map(|n| n.as_str()).collect();
            assert_eq!(names, ["a", "b"]);
            let (a, b) = (field(&df, "a"), field(&df, "b"));
            let got: Vec<(bool, Option<i64>, Option<&str>)> = (0..count)
                .map(|k| {
                    assert!(valid[k] <= 1);
                    let a = a.i64().unwrap().get(k);
                    (valid[k] == 1, a, b.str().unwrap().get(k))
                })
                .collect();
            assert_eq!(got, expected[start..start + count].to_vec());
        }
    }
    take_box(p);
}

#[test]
fn a_dirty_struct_keeps_field_values_under_its_null_rows() {
    let (s, _) = dirty_struct();
    assert_eq!(s.n_chunks(), 2);
    assert_eq!(s.null_count(), 2);
    let fields = s.struct_().unwrap().fields_as_series();
    assert_eq!(fields[0].null_count(), 1);
    assert_eq!(fields[1].null_count(), 1);
}

#[test]
fn every_window_of_a_two_chunk_struct_nulls_fields_under_null_rows() {
    let (s, rows) = dirty_struct();
    check_struct_windows(s.clone(), &rows);
    check_struct_windows(s.slice(1, 3), &rows[1..4]);
}

#[test]
fn a_struct_without_fields_keeps_the_window_height() {
    let clean = StructChunked::from_series(
        "e".into(),
        3,
        std::iter::empty::<&Series>(),
    )
    .unwrap();
    let chunk = masked(&clean.chunks()[0], &[true, false, true]);
    let p = boxed(struct_series(vec![chunk], DataType::Struct(vec![])));
    for (start, count, expected) in
        [(0, 3, vec![1u8, 0, 1]), (1, 2, vec![0, 1]), (3, 0, vec![])]
    {
        let (df, valid) = copy_struct(p, start, count);
        assert_eq!(df.width(), 0);
        assert_eq!(valid, expected);
    }
    take_box(p);
}

/// `[[{k: [1, 2]}], [{k: []}, {k: [3]}], []]` with the middle row null and
/// its elements left valid underneath.
fn dirty_deep() -> Series {
    let k = Series::new(
        "k".into(),
        vec![ints(&some(&[1, 2])), ints(&[]), ints(&some(&[3]))],
    );
    let elements = StructChunked::from_series("".into(), 3, [k].iter())
        .unwrap()
        .into_series();
    let clean = Series::new(
        "deep".into(),
        vec![
            elements.slice(0, 1),
            elements.slice(1, 2),
            elements.slice(3, 0),
        ],
    );
    let chunk = masked(&clean.chunks()[0], &[true, false, true]);
    unsafe {
        ListChunked::from_chunks_and_dtype(
            "deep".into(),
            vec![chunk],
            clean.dtype().clone(),
        )
    }
    .into_series()
}

#[test]
fn a_list_of_struct_of_list_nulls_every_level_under_a_null_row() {
    let s = dirty_deep();
    let under = s.list().unwrap().get_inner();
    assert_eq!(under.null_count(), 0);
    let p = boxed(s);
    let outer = copy_list(p, 0, 3);
    assert_eq!(outer.offsets, vec![0i64, 1, 3, 3]);
    assert_eq!(outer.valid, vec![1u8, 0, 1]);
    let elements = boxed(outer.inner);
    let (df, valid) = copy_struct(elements, 0, 3);
    assert_eq!(valid, vec![1u8, 0, 0]);
    let k = boxed(field(&df, "k"));
    let rows = decoded(&copy_list(k, 0, 3));
    assert_eq!(
        rows,
        vec![(true, some(&[1, 2])), (false, vec![]), (false, vec![None])]
    );
    let window = copy_list(p, 1, 2);
    assert_eq!(window.offsets, vec![0i64, 2, 2]);
    assert_eq!(window.valid, vec![0u8, 1]);
    assert_eq!(window.inner.null_count(), 2);
    for q in [k, elements, p] {
        take_box(q);
    }
}

fn cell_text(p: *const Series, index: usize) -> String {
    let text = series_cell_text(p, index);
    assert!(!text.is_null(), "{index}: {:?}", recorded_error());
    take_str(text)
}

#[test]
fn a_cell_reads_as_polars_displays_its_value() {
    let five = clean_list(&[(true, some(&[1, 2, 3, 4, 5]))]);
    let empty = StructChunked::from_series(
        "e".into(),
        2,
        std::iter::empty::<&Series>(),
    )
    .unwrap()
    .into_series();
    let corpus = [
        dirty_list().0,
        dirty_list().0.slice(1, 7),
        array_series(vec![array_chunk(&array_rows(2, 0), 2)], 2),
        array_series(vec![array_chunk(&array_rows(0, 0), 0)], 0),
        dirty_struct().0,
        dirty_deep(),
        five.clone(),
        empty.clone(),
        ints(&[Some(1), None]),
    ];
    for s in corpus {
        let p = boxed(s.clone());
        for i in 0..s.len() {
            let expected = format!("{}", s.get(i).unwrap());
            assert_eq!(cell_text(p, i), expected, "{}[{i}]", s.dtype());
        }
        take_box(p);
    }
    let pinned = [
        (five, 0, "[1, 2, … 5]"),
        (dirty_list().0, 0, "[1, 2]"),
        (dirty_list().0, 2, "null"),
        (dirty_list().0, 4, "[]"),
        (dirty_struct().0, 0, "{1,\"p\"}"),
        (dirty_deep(), 0, "[{[1, 2]}]"),
        (empty, 0, "{}"),
    ];
    for (s, i, text) in pinned {
        let p = boxed(s);
        assert_eq!(cell_text(p, i), text);
        take_box(p);
    }
}

fn refused<T>(out: *mut T, reason: &str) {
    assert!(out.is_null(), "expected a refusal: {reason}");
    assert_eq!(recorded_error().as_deref(), Some(reason));
}

#[test]
fn every_refusal_records_its_reason_and_writes_nothing() {
    let (list, _) = dirty_list();
    let (rec, _) = dirty_struct();
    let flat = ints(&[Some(1)]);
    let reasons = [
        format!("expected a list or array series, got {}", flat.dtype()),
        format!("expected a struct series, got {}", list.dtype()),
        "rows 8..10 out of range for a series of length 9".to_string(),
        format!(
            "rows {}..{} out of range for a series of length 9",
            usize::MAX,
            usize::MAX as u128 + 2
        ),
    ];
    let (list, rec, flat) = (boxed(list), boxed(rec), boxed(flat));
    let (l, r, f) = (
        list as *const Series,
        rec as *const Series,
        flat as *const Series,
    );
    let mut offsets = vec![-7i64; 4];
    let mut valid = vec![9u8; 3];
    let (o, v) = (offsets.as_mut_ptr(), valid.as_mut_ptr());
    let null_offsets: *mut i64 = ptr::null_mut();
    let list_cases = [
        (ptr::null(), 0, 1, o, 2, v, 1, "series is null".to_string()),
        (f, 0, 1, o, 2, v, 1, reasons[0].clone()),
        (l, 8, 2, o, 3, v, 2, reasons[2].clone()),
        (l, usize::MAX, 2, o, 3, v, 2, reasons[3].clone()),
        (
            l,
            0,
            2,
            null_offsets,
            4,
            v,
            2,
            "offsets buffer is null".to_string(),
        ),
        (
            l,
            0,
            3,
            o,
            3,
            v,
            3,
            "offsets buffer holds 3 of 4 entries".to_string(),
        ),
        (
            l,
            0,
            3,
            o,
            4,
            v,
            1,
            "validity buffer holds 1 of 3 rows".to_string(),
        ),
    ];
    for (s, start, count, case_o, o_len, case_v, v_len, reason) in list_cases {
        refused(
            series_copy_list(s, start, count, case_o, o_len, case_v, v_len),
            &reason,
        );
        assert_eq!(offsets, vec![-7i64; 4], "{reason}");
        assert_eq!(valid, vec![9u8; 3], "{reason}");
        take_box(series_copy_list(l, 0, 1, o, 2, v, 1));
        assert_eq!(recorded_error(), None);
        offsets.fill(-7);
        valid.fill(9);
    }
    let struct_cases = [
        (ptr::null(), 0, 1, v, 1, "series is null".to_string()),
        (l, 0, 1, v, 1, reasons[1].clone()),
        (
            r,
            4,
            2,
            v,
            2,
            "rows 4..6 out of range for a series of length 5".to_string(),
        ),
        (
            r,
            0,
            3,
            v,
            2,
            "validity buffer holds 2 of 3 rows".to_string(),
        ),
    ];
    for (s, start, count, case_v, v_len, reason) in struct_cases {
        refused(series_copy_struct(s, start, count, case_v, v_len), &reason);
        assert_eq!(valid, vec![9u8; 3], "{reason}");
        take_box(series_copy_struct(r, 0, 1, v, 1));
        assert_eq!(recorded_error(), None);
        valid.fill(9);
    }
    assert!(series_cell_text(ptr::null(), 0).is_null());
    assert_eq!(recorded_error().as_deref(), Some("series is null"));
    assert!(series_cell_text(l, 9).is_null());
    assert_eq!(
        recorded_error().as_deref(),
        Some("index 9 out of range for a series of length 9")
    );
    take_str(series_cell_text(l, 8));
    assert_eq!(recorded_error(), None);
    for p in [list, rec, flat] {
        take_box(p);
    }
}

fn clean_frame() -> (DataFrame, Vec<Row>) {
    let rows: Vec<Row> = vec![
        (true, some(&[1, 2])),
        (true, vec![]),
        (true, vec![Some(3), None]),
        (true, some(&[4])),
    ];
    let lists: Vec<Option<Series>> = [
        Some(ints(&rows[0].1)),
        None,
        Some(ints(&rows[2].1)),
        Some(ints(&rows[3].1)),
    ]
    .into();
    let xs = Series::new("xs".into(), lists);
    let mut rows = rows;
    rows[1] = (false, vec![]);
    (DataFrame::new(4, vec![xs.into()]).unwrap(), rows)
}

#[test]
fn parquet_row_groups_read_back_as_chunks() {
    let (df, rows) = clean_frame();
    let dir = scratch_dir();
    let path = dir.path().join("lists.parquet");
    let file = cstr(path.to_str().unwrap());
    let options = CompatParquetWriteOptions {
        has_row_group_size: true,
        row_group_size: 2,
        ..Default::default()
    };
    let df = boxed(df);
    assert_eq!(
        dataframe_write_parquet_with_options(df, file.as_ptr(), options),
        0,
        "{:?}",
        recorded_error()
    );
    take_box(df);
    let read = dataframe_read_parquet_with_options_v2(
        file.as_ptr(),
        CompatParquetReadOptions::default(),
        ptr::null(),
        ptr::null(),
        0,
        ptr::null(),
        ptr::null(),
        0,
    );
    let read =
        take_box(read).unwrap_or_else(|| panic!("{:?}", recorded_error()));
    let xs = field(&read, "xs");
    assert_eq!(xs.n_chunks(), 2);
    check_every_window(xs, &rows);
}

#[test]
fn vstack_appends_a_chunk() {
    let (df, rows) = clean_frame();
    let df = boxed(df);
    let stacked = take_box(dataframe_vstack(df, df))
        .unwrap_or_else(|| panic!("{:?}", recorded_error()));
    take_box(df);
    let xs = field(&stacked, "xs");
    assert_eq!(xs.n_chunks(), 2);
    let twice: Vec<Row> = rows.iter().chain(&rows).cloned().collect();
    check_every_window(xs, &twice);
}
