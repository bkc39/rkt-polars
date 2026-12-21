use super::test_util::*;
use super::*;

#[test]
fn to_string_col_prints_plan() {
    let x = column("x");
    assert_eq!(take_str(expr_to_string_v2(x)), "col(\"x\")");
    expr_drop(x);
}

#[test]
fn to_string_binary_prints_bracketed_tree() {
    let a = column("a");
    let b = column("b");
    let sum = expr_add(a, b);
    assert_eq!(
        take_str(expr_to_string_v2(sum)),
        "[(col(\"a\")) + (col(\"b\"))]"
    );
    expr_drop(sum);
    expr_drop(b);
    expr_drop(a);
}

#[test]
fn to_string_alias_prints_alias_suffix() {
    let a = column("a");
    let b = aliased(a, "b");
    assert_eq!(take_str(expr_to_string_v2(b)), "col(\"a\").alias(\"b\")");
    expr_drop(b);
    expr_drop(a);
}

#[test]
fn to_string_int_literal_prints_value() {
    let v = column("v");
    let ten = expr_lit_i32(10);
    let scaled = expr_mul(v, ten);
    assert_eq!(
        take_str(expr_to_string_v2(scaled)),
        "[(col(\"v\")) * (dyn int: 10)]"
    );
    expr_drop(scaled);
    expr_drop(ten);
    expr_drop(v);
}

#[test]
fn to_string_null_expr_returns_null() {
    assert!(expr_to_string_v2(ptr::null()).is_null());
}

#[test]
fn drop_count_increments_per_drop() {
    let before = expr_drop_count();
    let x = column("x");
    let y = column("y");
    expr_drop(x);
    expr_drop(y);
    expr_drop(ptr::null_mut());
    assert!(expr_drop_count() >= before + 2);
}

fn null_literal() -> Expr {
    let e = expr_lit_null();
    assert!(!e.is_null());
    let out = unsafe { (*e).clone() };
    expr_drop(e);
    out
}

#[test]
fn null_literal_is_a_null_of_dtype_null() {
    let out = DataFrame::empty()
        .lazy()
        .select([null_literal()])
        .collect()
        .unwrap();
    let v = out.column("literal").unwrap();
    assert_eq!(v.dtype(), &DataType::Null);
    assert_eq!((v.len(), v.null_count()), (1, 1));
}

#[test]
fn null_literal_broadcasts_and_compares_to_null() {
    let x = Column::new("x".into(), [Some(1i64), None, Some(3)]);
    let out = DataFrame::new_infer_height(vec![x])
        .unwrap()
        .lazy()
        .select([
            null_literal().alias("n"),
            col("x").eq(null_literal()).alias("eq"),
            col("x").eq_missing(null_literal()).alias("eq_missing"),
            (col("x") + null_literal()).alias("plus"),
        ])
        .collect()
        .unwrap();
    let n = out.column("n").unwrap();
    assert_eq!(
        (n.dtype(), n.len(), n.null_count()),
        (&DataType::Null, 3, 3)
    );
    let eq = out.column("eq").unwrap();
    assert_eq!((eq.dtype(), eq.null_count()), (&DataType::Boolean, 3));
    let missing: Vec<Option<bool>> = out
        .column("eq_missing")
        .unwrap()
        .bool()
        .unwrap()
        .iter()
        .collect();
    assert_eq!(missing, vec![Some(false), Some(true), Some(false)]);
    let plus = out.column("plus").unwrap();
    assert_eq!((plus.dtype(), plus.null_count()), (&DataType::Int64, 3));
}

fn u64_literal(v: u64) -> Expr {
    let e = expr_lit_u64(v);
    assert!(!e.is_null());
    let out = unsafe { (*e).clone() };
    expr_drop(e);
    out
}

#[test]
fn u64_literal_reaches_past_i64_and_compares_with_a_uint64_column() {
    let u = Column::new("u".into(), [u64::MAX, 1 << 63, 1]);
    let out = DataFrame::new_infer_height(vec![u])
        .unwrap()
        .lazy()
        .select([
            u64_literal(u64::MAX).alias("l"),
            col("u").eq(u64_literal(u64::MAX)).alias("eq"),
            col("u").gt_eq(u64_literal(1 << 63)).alias("ge"),
        ])
        .collect()
        .unwrap();
    let l = out.column("l").unwrap();
    assert_eq!(l.dtype(), &DataType::UInt64);
    assert_eq!(l.u64().unwrap().get(0), Some(u64::MAX));
    let bools = |name: &str| -> Vec<Option<bool>> {
        let c = out.column(name).unwrap();
        assert_eq!(c.dtype(), &DataType::Boolean);
        c.bool().unwrap().iter().collect()
    };
    assert_eq!(bools("eq"), vec![Some(true), Some(false), Some(false)]);
    assert_eq!(bools("ge"), vec![Some(true), Some(true), Some(false)]);
}

fn scalar_literal(s: Series) -> Result<Expr, String> {
    let s = boxed(s);
    let e = expr_lit_scalar(s);
    take_box(s);
    take_box(e).ok_or_else(|| recorded_error().unwrap())
}

/// `literal` selected beside a frame column `x` of `height` rows.
fn beside_a_column(literal: Expr, height: i64) -> Series {
    let x = Series::new("x".into(), (0..height).collect::<Vec<i64>>());
    let df = plan_of(vec![x])
        .select([col("x"), literal])
        .collect()
        .unwrap();
    df.column("literal")
        .unwrap()
        .as_materialized_series()
        .clone()
}

#[test]
fn lit_scalar_builds_a_broadcasting_list_literal() {
    let literal = scalar_literal(int_lists("v", &[Some(&[1, 2])])).unwrap();
    let out = beside_a_column(literal, 3);
    let row: Option<&[i64]> = Some(&[1, 2]);
    let want = int_lists("literal", &[row, row, row]);
    assert_eq!(out.name(), want.name());
    assert_eq!(out.dtype(), want.dtype());
    assert!(out.equals_missing(&want), "{out:?} != {want:?}");
}

#[test]
fn lit_scalar_refuses_two_rows_with_a_reason() {
    let reason =
        scalar_literal(int_lists("v", &[Some(&[1]), Some(&[2])])).unwrap_err();
    assert!(
        reason.contains("takes a one-row series, got 2 rows"),
        "{}",
        reason
    );
}

#[test]
fn lit_scalar_refuses_null_pointer_with_a_reason() {
    assert!(expr_lit_scalar(ptr::null()).is_null());
    assert_eq!(recorded_error().as_deref(), Some("series is null"));
}

#[test]
fn lit_scalar_takes_a_struct_row() {
    let fields = [
        Series::new("p".into(), [1i64]),
        Series::new("q".into(), ["a"]),
    ];
    let row = StructChunked::from_series("s".into(), 1, fields.iter())
        .unwrap()
        .into_series();
    let out = beside_a_column(scalar_literal(row.clone()).unwrap(), 2);
    let want = row.new_from_index(0, 2).with_name("literal".into());
    assert_eq!(out.dtype(), want.dtype());
    assert!(out.equals_missing(&want), "{out:?} != {want:?}");
}
