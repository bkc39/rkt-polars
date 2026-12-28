use super::test_util::*;
use super::*;

fn sales() -> Vec<Series> {
    vec![
        Series::new("store".into(), ["a", "b", "a", "b"]),
        Series::new("day".into(), [Some(2i64), Some(2), Some(1), None]),
        Series::new("n".into(), [10i64, 20, 30, 40]),
    ]
}

fn over(
    e: Expr,
    partitions: &[Expr],
    order_by: &[Expr],
    descending: u8,
    nulls_last: u8,
    mapping: &str,
) -> *mut Expr {
    let (parts, order) = (expr_pointers(partitions), expr_pointers(order_by));
    expr_over_with_options(
        &e,
        parts.as_ptr(),
        parts.len(),
        order.as_ptr(),
        order.len(),
        descending,
        nulls_last,
        str_block(mapping).as_ptr(),
    )
}

fn sums(partitions: &[Expr], descending: u8, nulls_last: u8) -> Vec<i64> {
    let sum = col("n").cum_sum(false);
    let order = [col("day")];
    let e = over(
        sum,
        partitions,
        &order,
        descending,
        nulls_last,
        "group-to-rows",
    );
    let out = selected(sales(), built(e));
    out.i64().unwrap().into_no_null_iter().collect()
}

#[test]
fn a_window_runs_in_the_order_given() {
    let store = [col("store")];
    assert_eq!(sums(&store, 0, 0), [40, 60, 30, 40]);
    assert_eq!(sums(&store, 0, 1), [40, 20, 30, 60]);
    assert_eq!(sums(&store, 1, 1), [10, 20, 40, 60]);
}

#[test]
fn an_order_alone_makes_one_window() {
    let order = [col("n")];
    let e = over(col("n").cum_sum(false), &[], &order, 1, 0, "group-to-rows");
    let out = selected(sales(), built(e));
    let values: Vec<i64> = out.i64().unwrap().into_no_null_iter().collect();
    assert_eq!(values, [100, 90, 70, 40]);
}

#[test]
fn a_mapping_joins_or_explodes_the_groups() {
    let store = [col("store")];
    let joined = built(over(col("n"), &store, &[], 0, 0, "join"));
    let out = selected(sales(), joined);
    assert_eq!(out.dtype(), &DataType::List(Box::new(DataType::Int64)));
    let first = out.list().unwrap().get_as_series(0).unwrap();
    assert_eq!(first.i64().unwrap().to_vec(), [Some(10), Some(30)]);
    let exploded = built(over(col("n"), &store, &[], 0, 0, "explode"));
    let out = selected(sales(), exploded);
    let values: Vec<i64> = out.i64().unwrap().into_no_null_iter().collect();
    assert_eq!(values, [10, 30, 20, 40]);
}

#[test]
fn a_window_needs_keys_or_an_order_and_a_known_mapping() {
    let reason = |e: *mut Expr| {
        assert!(e.is_null());
        recorded_error().unwrap()
    };
    let none = reason(over(col("n"), &[], &[], 0, 0, "join"));
    assert!(none.contains("`partition_by` and `order_by`"), "{none}");
    let store = [col("store")];
    assert_eq!(
        reason(over(col("n"), &store, &[], 0, 0, "zip")),
        "no window mapping zip"
    );
}
