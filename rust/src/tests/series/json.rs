use super::test_util::*;
use super::*;

fn strings(rows: &[Option<&str>]) -> Series {
    Series::new("j".into(), rows)
}

fn inferred(rows: &[Option<&str>], limit: Option<usize>) -> Option<Series> {
    let s = strings(rows);
    take_box(series_str_json_decode(
        &s,
        limit.is_some() as u8,
        limit.unwrap_or(0),
    ))
}

#[test]
fn json_decode_infers_a_dtype_and_keeps_the_name() {
    let got = inferred(
        &[Some(r#"{"a":1}"#), None, Some(r#"{"a":null}"#)],
        Some(100),
    )
    .unwrap();
    assert_eq!(got.name().as_str(), "j");
    let a = Field::new("a".into(), DataType::Int64);
    assert_eq!(got.dtype(), &DataType::Struct(vec![a]));
    assert_eq!(got.null_count(), 1);
}

#[test]
fn json_decode_infers_from_as_many_rows_as_it_is_given() {
    let rows = [Some("1"), Some("2.5")];
    let all = inferred(&rows, None).unwrap();
    assert_eq!(all.dtype(), &DataType::Float64);
    let one = inferred(&rows, Some(1)).unwrap();
    assert_eq!(i64_values(&one), [Some(1), Some(2)]);
}

#[test]
fn json_decode_reports_what_it_refuses() {
    set_last_error("stale");
    assert!(inferred(&[Some("1")], Some(0)).is_none());
    assert_eq!(
        recorded_error().as_deref(),
        Some("infer schema length must be positive")
    );
    set_last_error("stale");
    assert!(series_str_json_decode(ptr::null(), 0, 0).is_null());
    assert_eq!(recorded_error().as_deref(), Some("series is null"));
    let ints = Series::new("j".into(), [1i64]);
    set_last_error("stale");
    assert!(series_str_json_decode(&ints, 0, 0).is_null());
    assert_ne!(recorded_error().as_deref(), Some("stale"));
}
