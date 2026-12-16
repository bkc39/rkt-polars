use super::test_util::*;
use super::*;

fn ints(values: &[Option<i64>]) -> Series {
    Series::new(PlSmallStr::EMPTY, values.to_vec())
}

fn int_list(values: &[i64]) -> Series {
    ints(&values.iter().copied().map(Some).collect::<Vec<_>>())
}

/// `s` (one chunk) as two chunks, cut before row `at`.
fn two_chunks(s: &Series, at: usize) -> Series {
    let head = s.slice(0, at);
    let tail = s.slice(at as i64, s.len() - at);
    let chunks = vec![head.chunks()[0].clone(), tail.chunks()[0].clone()];
    let out = unsafe {
        Series::from_chunks_and_dtype_unchecked(
            s.name().clone(),
            chunks,
            s.dtype(),
        )
    };
    assert_eq!(out.n_chunks(), 2);
    out
}

fn valid_arg(valid: Option<&[u8]>) -> (*const u8, usize) {
    valid.map_or((ptr::null(), 0), |v| (v.as_ptr(), v.len()))
}

fn built(p: *mut Series) -> Series {
    take_box(p).unwrap_or_else(|| panic!("refused: {:?}", recorded_error()))
}

fn new_list(inner: &Series, offsets: &[i64], valid: Option<&[u8]>) -> Series {
    let (v, v_len) = valid_arg(valid);
    built(series_new_list(
        inner,
        offsets.as_ptr(),
        offsets.len(),
        v,
        v_len,
    ))
}

fn new_array(
    inner: &Series,
    width: usize,
    rows: usize,
    valid: Option<&[u8]>,
) -> Series {
    let (v, v_len) = valid_arg(valid);
    built(series_new_array(inner, width, rows, v, v_len))
}

fn new_struct(fields: &[&Series], rows: usize, valid: Option<&[u8]>) -> Series {
    let ptrs: Vec<*const Series> =
        fields.iter().map(|f| *f as *const Series).collect();
    let (v, v_len) = valid_arg(valid);
    built(series_new_struct(ptrs.as_ptr(), ptrs.len(), rows, v, v_len))
}

/// Row `i` of a List or Array series, `None` when null.
fn row(s: &Series, i: usize) -> Option<Series> {
    match s.get(i).unwrap() {
        AnyValue::Null => None,
        AnyValue::List(cells) | AnyValue::Array(cells, _) => Some(cells),
        other => panic!("row {i}: {other:?}"),
    }
}

type Rows = Vec<Option<Vec<Option<i64>>>>;

fn int_rows(s: &Series) -> Rows {
    (0..s.len())
        .map(|i| row(s, i).map(|r| r.i64().unwrap().into_iter().collect()))
        .collect()
}

fn assert_same(got: &Series, want: &Series, what: &str) {
    assert_eq!(got.dtype(), want.dtype(), "{what}");
    assert!(got.equals_missing(want), "{what}: {got:?} != {want:?}");
}

struct Spans {
    offsets: Vec<i64>,
    valid: Vec<u8>,
    inner: Series,
}

fn copy_list(s: &Series) -> Spans {
    let n = s.len();
    let mut offsets = vec![-7; n + 1];
    let mut valid = vec![9; n];
    let inner = built(series_copy_list(
        s,
        0,
        n,
        offsets.as_mut_ptr(),
        offsets.len(),
        valid.as_mut_ptr(),
        valid.len(),
    ));
    Spans {
        offsets,
        valid,
        inner,
    }
}

fn copy_struct(s: &Series) -> (DataFrame, Vec<u8>) {
    let n = s.len();
    let mut valid = vec![9; n];
    let df = series_copy_struct(s, 0, n, valid.as_mut_ptr(), valid.len());
    let df = take_box(df)
        .unwrap_or_else(|| panic!("refused: {:?}", recorded_error()));
    (df, valid)
}

fn field(df: &DataFrame, name: &str) -> Series {
    df.column(name).unwrap().as_materialized_series().clone()
}

fn list_of(dtype: &DataType) -> DataType {
    DataType::List(Box::new(dtype.clone()))
}

#[test]
fn a_list_over_a_two_chunk_inner_reads_its_rows_and_copies_back() {
    let inner = two_chunks(&int_list(&[1, 2, 3]), 1);
    let out = new_list(&inner, &[0, 2, 2, 3], Some(&[1, 0, 1]));
    assert_eq!(out.name().as_str(), "");
    assert_eq!(out.dtype(), &list_of(&DataType::Int64));
    let want: Rows =
        vec![Some(vec![Some(1), Some(2)]), None, Some(vec![Some(3)])];
    assert_eq!(int_rows(&out), want);
    let spans = copy_list(&out);
    assert_eq!(spans.offsets, [0, 2, 2, 3]);
    assert_eq!(spans.valid, [1, 0, 1]);
    assert_same(&spans.inner, &inner, "inner");
}

fn logical_inners() -> Vec<Series> {
    let strs = Series::new(PlSmallStr::EMPTY, &[Some("b"), None, Some("a")]);
    let times = ints(&[Some(1), None, Some(3)]);
    let levels = FrozenCategories::new(["a", "b"]).unwrap();
    let pairs = Series::new(
        PlSmallStr::EMPTY,
        vec![int_list(&[1, 2]), int_list(&[3, 4]), int_list(&[5, 6])],
    );
    let fields = [
        times.clone().with_name("a".into()),
        strs.clone().with_name("b".into()),
    ];
    vec![
        times
            .cast(&DataType::Datetime(TimeUnit::Milliseconds, None))
            .unwrap(),
        times
            .cast(&DataType::Duration(TimeUnit::Microseconds))
            .unwrap(),
        strs.cast(&DataType::from_categories(Categories::global()))
            .unwrap(),
        strs.strict_cast(&DataType::from_frozen_categories(levels))
            .unwrap(),
        Series::new(
            PlSmallStr::EMPTY,
            vec![Some(int_list(&[1])), None, Some(int_list(&[]))],
        ),
        pairs
            .cast(&DataType::Array(Box::new(DataType::Int64), 2))
            .unwrap(),
        StructChunked::from_series(PlSmallStr::EMPTY, 3, fields.iter())
            .unwrap()
            .into_series(),
        Series::full_null(PlSmallStr::EMPTY, 3, &DataType::Null),
    ]
}

#[test]
fn a_list_keeps_each_logical_inner_dtype() {
    for inner in logical_inners() {
        let what = inner.dtype().to_string();
        let out = new_list(&inner, &[0, 2, 2, 3], Some(&[1, 0, 1]));
        assert_eq!(out.dtype(), &list_of(inner.dtype()), "{what}");
        assert_same(&row(&out, 0).unwrap(), &inner.slice(0, 2), &what);
        assert!(row(&out, 1).is_none(), "{what}");
        assert_same(&row(&out, 2).unwrap(), &inner.slice(2, 1), &what);
        let spans = copy_list(&out);
        assert_eq!(spans.offsets, [0, 2, 2, 3], "{what}");
        assert_eq!(spans.valid, [1, 0, 1], "{what}");
        assert_same(&spans.inner, &inner, &what);
    }
}

#[test]
fn empty_lists_and_an_empty_list_series() {
    let empty = int_list(&[]);
    let none = new_list(&empty, &[0], None);
    assert_eq!(none.len(), 0);
    assert_eq!(none.dtype(), &list_of(&DataType::Int64));
    let blanks = new_list(&empty, &[0, 0, 0], Some(&[1, 1]));
    assert_eq!(blanks.null_count(), 0);
    let want: Rows = vec![Some(vec![]), Some(vec![])];
    assert_eq!(int_rows(&blanks), want);
    let spans = copy_list(&blanks);
    assert_eq!(spans.offsets, [0, 0, 0]);
    assert_eq!(spans.valid, [1, 1]);
    assert_same(&spans.inner, &empty, "inner");
}

#[test]
fn nulls_at_every_level_copy_back_with_elements_under_null_rows_null() {
    let inner = ints(&[Some(1), None, Some(3), Some(4)]);
    let out = new_list(&inner, &[0, 2, 3, 4], Some(&[1, 0, 1]));
    let want: Rows = vec![Some(vec![Some(1), None]), None, Some(vec![Some(4)])];
    assert_eq!(int_rows(&out), want);
    let spans = copy_list(&out);
    assert_eq!(spans.valid, [1, 0, 1]);
    assert_same(
        &spans.inner,
        &ints(&[Some(1), None, None, Some(4)]),
        "inner",
    );

    let lists = Series::new(
        PlSmallStr::EMPTY,
        vec![Some(ints(&[Some(1), None])), None, Some(int_list(&[]))],
    );
    let deep = new_list(&lists, &[0, 1, 3], Some(&[0, 1]));
    assert_eq!(deep.dtype(), &list_of(&list_of(&DataType::Int64)));
    assert!(row(&deep, 0).is_none());
    assert_same(&row(&deep, 1).unwrap(), &lists.slice(1, 2), "row 1");
    let spans = copy_list(&deep);
    assert_eq!(spans.offsets, [0, 1, 3]);
    assert_eq!(spans.valid, [0, 1]);
    let under: Vec<Option<Series>> = vec![None, None, Some(int_list(&[]))];
    assert_same(
        &spans.inner,
        &Series::new(PlSmallStr::EMPTY, under),
        "inner",
    );
}

#[test]
fn an_array_over_a_two_chunk_inner_reads_its_rows_and_copies_back() {
    let inner = two_chunks(&int_list(&[1, 2, 3, 4, 5, 6]), 3);
    let out = new_array(&inner, 2, 3, Some(&[1, 0, 1]));
    assert_eq!(out.name().as_str(), "");
    assert_eq!(out.dtype(), &DataType::Array(Box::new(DataType::Int64), 2));
    let want: Rows = vec![
        Some(vec![Some(1), Some(2)]),
        None,
        Some(vec![Some(5), Some(6)]),
    ];
    assert_eq!(int_rows(&out), want);
    assert_same(&out.array().unwrap().get_inner(), &inner.rechunk(), "slots");
    let spans = copy_list(&out);
    assert_eq!(spans.offsets, [0, 2, 4, 6]);
    assert_eq!(spans.valid, [1, 0, 1]);
    assert_same(
        &spans.inner,
        &ints(&[Some(1), Some(2), None, None, Some(5), Some(6)]),
        "inner",
    );
}

#[test]
fn an_array_of_width_0_keeps_its_rows() {
    let empty = int_list(&[]);
    let out = new_array(&empty, 0, 3, Some(&[1, 0, 1]));
    assert_eq!(out.len(), 3);
    assert_eq!(out.null_count(), 1);
    assert_eq!(out.dtype(), &DataType::Array(Box::new(DataType::Int64), 0));
    let want: Rows = vec![Some(vec![]), None, Some(vec![])];
    assert_eq!(int_rows(&out), want);
    let spans = copy_list(&out);
    assert_eq!(spans.offsets, [0, 0, 0, 0]);
    assert_eq!(spans.valid, [1, 0, 1]);
    assert_same(&spans.inner, &empty, "inner");
    let none = new_array(&empty, 0, 0, None);
    assert_eq!(none.len(), 0);
    assert_eq!(none.dtype(), out.dtype());
}

#[test]
fn a_struct_nulls_its_fields_under_a_null_row_and_copies_back() {
    let a =
        two_chunks(&ints(&[Some(1), None, Some(3)]), 1).with_name("a".into());
    let b = Series::new("b".into(), &[Some("p"), Some("q"), None]);
    let out = new_struct(&[&a, &b], 3, Some(&[1, 0, 1]));
    assert_eq!(out.name().as_str(), "");
    assert_eq!(
        out.dtype(),
        &DataType::Struct(vec![
            Field::new("a".into(), DataType::Int64),
            Field::new("b".into(), DataType::String),
        ])
    );
    assert_eq!(out.null_count(), 1);
    assert!(matches!(out.get(1).unwrap(), AnyValue::Null));
    let (df, valid) = copy_struct(&out);
    assert_eq!(valid, [1, 0, 1]);
    let names: Vec<&str> =
        df.get_column_names().iter().map(|n| n.as_str()).collect();
    assert_eq!(names, ["a", "b"]);
    assert_same(&field(&df, "a"), &ints(&[Some(1), None, Some(3)]), "a");
    assert_same(
        &field(&df, "b"),
        &Series::new(PlSmallStr::EMPTY, &[Some("p"), None, None]),
        "b",
    );
    let clean = new_struct(&[&a, &b], 3, None);
    let (df, valid) = copy_struct(&clean);
    assert_eq!(valid, [1, 1, 1]);
    assert_same(&field(&df, "a"), &a, "a");
    assert_same(&field(&df, "b"), &b, "b");
}

#[test]
fn a_struct_without_fields_has_the_rows_given() {
    let none = built(series_new_struct(ptr::null(), 0, 3, ptr::null(), 0));
    assert_eq!(none.len(), 3);
    assert_eq!(none.null_count(), 0);
    assert_eq!(none.dtype(), &DataType::Struct(vec![]));
    let some = new_struct(&[], 3, Some(&[1, 0, 1]));
    assert_eq!(some.len(), 3);
    assert_eq!(some.null_count(), 1);
    let (df, valid) = copy_struct(&some);
    assert_eq!((df.width(), df.height()), (0, 3));
    assert_eq!(valid, [1, 0, 1]);
}

type Case<'a> = (String, Box<dyn Fn() -> *mut Series + 'a>);

fn case<'a>(
    reason: impl Into<String>,
    call: impl Fn() -> *mut Series + 'a,
) -> Case<'a> {
    (reason.into(), Box::new(call))
}

/// Each case returns NULL with its reason, and the next success clears it.
fn every_case_refused(cases: Vec<Case<'_>>, success: impl Fn() -> *mut Series) {
    for (reason, call) in cases {
        let out = call();
        assert!(out.is_null(), "expected a refusal: {reason}");
        assert_eq!(recorded_error().as_deref(), Some(reason.as_str()));
        built(success());
        assert_eq!(recorded_error(), None, "after {reason}");
    }
}

#[test]
fn every_list_refusal_records_its_reason() {
    let three = int_list(&[1, 2, 3]);
    let s: *const Series = &three;
    let flags = [1u8, 1, 1];
    let f = flags.as_ptr();
    let start_1 = [1i64, 2, 3];
    let start_neg = [-1i64, 0, 3];
    let start_1_falls = [1i64, 0, 3];
    let falls = [0i64, 2, 1, 3];
    let short = [0i64, 2, 2];
    let long = [0i64, 1, 4];
    let good = [0i64, 1, 2, 3];
    let null_offsets: *const i64 = ptr::null();
    let cases = vec![
        case("series is null", || {
            series_new_list(ptr::null(), good.as_ptr(), 4, f, 3)
        }),
        case("offsets buffer is empty", || {
            series_new_list(s, null_offsets, 4, f, 3)
        }),
        case("offsets buffer is empty", || {
            series_new_list(s, good.as_ptr(), 0, f, 3)
        }),
        case("offsets start at 1, not 0", || {
            series_new_list(s, start_1.as_ptr(), 3, f, 3)
        }),
        case("offsets start at -1, not 0", || {
            series_new_list(s, start_neg.as_ptr(), 3, f, 3)
        }),
        case("offsets start at 1, not 0", || {
            series_new_list(s, start_1_falls.as_ptr(), 3, f, 3)
        }),
        case("offsets fall from 2 to 1 after row 1", || {
            series_new_list(s, falls.as_ptr(), 4, f, 3)
        }),
        case(
            "offsets end at 2, but the inner series has 3 values",
            || series_new_list(s, short.as_ptr(), 3, f, 3),
        ),
        case(
            "offsets end at 4, but the inner series has 3 values",
            || series_new_list(s, long.as_ptr(), 3, f, 3),
        ),
        case("validity buffer holds 2 of 3 rows", || {
            series_new_list(s, good.as_ptr(), 4, f, 2)
        }),
    ];
    every_case_refused(cases, || series_new_list(s, good.as_ptr(), 4, f, 3));
}

#[test]
fn every_array_refusal_records_its_reason() {
    let three = int_list(&[1, 2, 3]);
    let s: *const Series = &three;
    let flags = [1u8, 0, 1];
    let f = flags.as_ptr();
    let cases = vec![
        case("series is null", || {
            series_new_array(ptr::null(), 1, 3, f, 3)
        }),
        case(format!("{} rows of width 2 overflow", usize::MAX), || {
            series_new_array(s, 2, usize::MAX, f, 3)
        }),
        case(
            "2 rows of width 2 need 4 values, but the inner series has 3",
            || series_new_array(s, 2, 2, f, 3),
        ),
        case(
            "5 rows of width 0 need 0 values, but the inner series has 3",
            || series_new_array(s, 0, 5, f, 3),
        ),
        case("validity buffer holds 1 of 3 rows", || {
            series_new_array(s, 1, 3, f, 1)
        }),
    ];
    every_case_refused(cases, || series_new_array(s, 1, 3, f, 3));
}

#[test]
fn every_struct_refusal_records_its_reason() {
    let a = int_list(&[1, 2, 3]).with_name("a".into());
    let c = int_list(&[1]).with_name("c".into());
    let (a_ptr, c_ptr): (*const Series, *const Series) = (&a, &c);
    let one_null = [a_ptr, ptr::null()];
    let broadcast = [a_ptr, c_ptr];
    let twice = [a_ptr, a_ptr];
    let fine = [a_ptr];
    let null_fields: *const *const Series = ptr::null();
    let flags = [1u8, 0, 1];
    let f = flags.as_ptr();
    let cases = vec![
        case("fields buffer is null", || {
            series_new_struct(null_fields, 1, 3, f, 3)
        }),
        case("field 1 is null", || {
            series_new_struct(one_null.as_ptr(), 2, 3, f, 3)
        }),
        case("field \"c\" has 1 rows, not 3", || {
            series_new_struct(broadcast.as_ptr(), 2, 3, f, 3)
        }),
        case("duplicate: multiple fields with name 'a' found", || {
            series_new_struct(twice.as_ptr(), 2, 3, f, 3)
        }),
        case("validity buffer holds 2 of 3 rows", || {
            series_new_struct(fine.as_ptr(), 1, 3, f, 2)
        }),
    ];
    every_case_refused(cases, || series_new_struct(fine.as_ptr(), 1, 3, f, 3));
}
