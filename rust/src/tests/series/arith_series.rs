use super::test_util::*;
use super::*;

#[test]
fn arith_series_add_i32() {
    let a = make_i32("a", &[1, 2, 3]);
    let b = make_i32("b", &[10, 20, 30]);
    let sum = series_add(a, b);
    let s0 = series_ref_i32(sum, 0);
    assert_eq!(s0.valid, 1);
    assert_eq!(s0.value, 11);
    assert_eq!(series_ref_i32(sum, 2).value, 33);
    series_drop(sum);
    series_drop(a);
    series_drop(b);
}

#[test]
fn arith_series_sub_f64() {
    let a = make_f64("a", &[5.0, 7.0]);
    let b = make_f64("b", &[1.5, 2.5]);
    let diff = series_sub(a, b);
    assert_eq!(series_ref_f64(diff, 0).value, 3.5);
    assert_eq!(series_ref_f64(diff, 1).value, 4.5);
    series_drop(diff);
    series_drop(a);
    series_drop(b);
}

#[test]
fn arith_series_div_f64_keeps_fractions() {
    let a = make_f64("a", &[1.0, 3.0]);
    let b = make_f64("b", &[4.0, 4.0]);
    let q = series_div(a, b);
    assert_eq!(series_ref_f64(q, 0).value, 0.25);
    assert_eq!(series_ref_f64(q, 1).value, 0.75);
    series_drop(q);
    series_drop(a);
    series_drop(b);
}

#[test]
fn arith_series_null_input_returns_null() {
    let a = make_i32("a", &[1]);
    assert!(series_add(ptr::null_mut(), a).is_null());
    assert!(series_add(a, ptr::null_mut()).is_null());
    series_drop(a);
}

#[test]
fn series_ops_record_why_they_refuse() {
    let ints = make_i32("i", &[1, 2]);
    let strs = make_str("s", &["a", "b"]);
    let long = make_i32("l", &[1, 2, 3]);
    assert!(series_sub(ints, strs).is_null());
    let reason = recorded_error().expect("a reason");
    assert!(reason.contains("str"), "{}", reason);
    assert!(series_add(ints, long).is_null());
    let reason = recorded_error().expect("a reason");
    assert!(reason.contains("different lengths"), "{}", reason);
    assert!(series_lt(ints, long).is_null());
    let reason = recorded_error().expect("a reason");
    assert!(reason.contains("different length"), "{}", reason);
    let ok = series_eq(ints, ints);
    assert!(!ok.is_null());
    assert_eq!(recorded_error(), None);
    for s in [ok, ints, strs, long] {
        series_drop(s);
    }
}

fn opt_int_lists(name: &str, rows: &[Option<&[Option<i64>]>]) -> Series {
    let rows: Vec<Option<Series>> = rows
        .iter()
        .map(|row| row.map(|cells| Series::new(PlSmallStr::EMPTY, cells)))
        .collect();
    Series::new(name.into(), rows)
}

fn pairs(name: &str, rows: &[Option<&[i64]>]) -> Series {
    int_lists(name, rows)
        .cast(&DataType::Array(Box::new(DataType::Int64), 2))
        .unwrap()
}

type SeriesOp = extern "C" fn(*mut Series, *mut Series) -> *mut Series;

/// `op` of `a` and `b` through the entry point, or the reason it recorded.
fn series_op(op: SeriesOp, a: &Series, b: &Series) -> Result<Series, String> {
    let (a, b) = (boxed(a.clone()), boxed(b.clone()));
    let out = take_box(op(a, b)).ok_or_else(|| recorded_error().unwrap());
    take_box(a);
    take_box(b);
    out
}

fn assert_series(got: Series, want: Series) {
    assert_eq!(got.name(), want.name());
    assert_eq!(got.dtype(), want.dtype());
    assert!(got.equals_missing(&want), "{got:?} != {want:?}");
}

#[test]
fn arith_series_adds_lists_elementwise() {
    let a = opt_int_lists(
        "a",
        &[
            Some(&[Some(1), Some(2)]),
            Some(&[Some(3)]),
            None,
            Some(&[None, Some(4)]),
        ],
    );
    let b = opt_int_lists(
        "b",
        &[
            Some(&[Some(10), Some(20)]),
            Some(&[Some(30)]),
            Some(&[Some(1)]),
            Some(&[Some(5), Some(6)]),
        ],
    );
    let want = opt_int_lists(
        "a",
        &[
            Some(&[Some(11), Some(22)]),
            Some(&[Some(33)]),
            None,
            Some(&[None, Some(10)]),
        ],
    );
    assert_series(series_op(series_add, &a, &b).unwrap(), want);
}

#[test]
fn arith_series_adds_arrays_elementwise() {
    let a = pairs("a", &[Some(&[1, 2]), Some(&[3, 4]), None]);
    let b = pairs("b", &[Some(&[10, 20]), Some(&[30, 40]), Some(&[1, 2])]);
    let want = pairs("a", &[Some(&[11, 22]), Some(&[33, 44]), None]);
    assert_series(series_op(series_add, &a, &b).unwrap(), want);
}

#[test]
fn arith_series_broadcasts_list_over_int() {
    let lists = int_lists("l", &[Some(&[1, 2]), Some(&[3]), None]);
    let ints = Series::new("i".into(), [10i64, 20, 30]);
    let want = |name| int_lists(name, &[Some(&[11, 12]), Some(&[23]), None]);
    assert_series(series_op(series_add, &lists, &ints).unwrap(), want("l"));
    assert_series(series_op(series_add, &ints, &lists).unwrap(), want("i"));
}

#[test]
fn series_ops_refuse_list_beside_array() {
    let lists = int_lists("l", &[Some(&[1, 2])]);
    let arrays = pairs("a", &[Some(&[1, 2])]);
    let reason = series_op(series_add, &lists, &arrays).unwrap_err();
    assert!(reason.contains("not supported for dtypes"), "{}", reason);
}

#[test]
fn series_ops_refuse_differing_inner_lengths() {
    let a = int_lists("a", &[Some(&[1, 2])]);
    let b = int_lists("b", &[Some(&[1])]);
    let reason = series_op(series_add, &a, &b).unwrap_err();
    assert!(reason.contains("list lengths differed"), "{}", reason);
}

#[test]
fn series_ops_no_longer_need_a_feature() {
    let lists = int_lists("l", &[Some(&[1, 2]), Some(&[3])]);
    let arrays = pairs("a", &[Some(&[1, 2]), Some(&[3, 4])]);
    let ints = Series::new("i".into(), [2i64, 3]);
    let ops: [SeriesOp; 5] =
        [series_add, series_sub, series_mul, series_div, series_mod];
    for op in ops {
        for (a, b) in [(&lists, &lists), (&arrays, &arrays), (&lists, &ints)] {
            if let Err(reason) = series_op(op, a, b) {
                panic!("{} op {}: {}", a.dtype(), b.dtype(), reason);
            }
        }
        let reason = series_op(op, &lists, &arrays).unwrap_err();
        assert!(!reason.contains("activate"), "{}", reason);
    }
}
