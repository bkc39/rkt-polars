use super::test_util::*;
use super::*;

fn frame() -> Vec<Series> {
    let point = [("Xa", 1i64), ("Yb", 2)]
        .map(|(name, v)| Series::new(name.into(), [v]));
    vec![
        Series::new("Wide".into(), [1.5f64]),
        Series::new("high".into(), [2.5f64]),
        StructChunked::from_series("At".into(), 1, point.iter())
            .unwrap()
            .into_series(),
    ]
}

fn collected(e: *mut Expr) -> PolarsResult<DataFrame> {
    plan_of(frame()).select([built(e)]).collect()
}

fn names(e: *mut Expr) -> Vec<String> {
    let df = collected(e).unwrap();
    df.get_column_names()
        .iter()
        .map(|n| n.to_string())
        .collect()
}

fn floats() -> Expr {
    DataTypeSelector::Float.as_selector().as_expr()
}

extern "C" fn reversed(_id: u64, name: StrOut) -> u8 {
    let name: String = take_str(name).chars().rev().collect();
    name_map_reply(str_block(&name).as_ptr())
}

extern "C" fn failing(_id: u64, name: StrOut) -> u8 {
    str_block_drop(name);
    0
}

extern "C" fn silent(_id: u64, name: StrOut) -> u8 {
    str_block_drop(name);
    1
}

#[test]
fn each_rule_renames_every_column() {
    let [a, b] = ["in_", "_cm"].map(str_block);
    let e = floats();
    assert_eq!(
        names(expr_name_prefix(&e, a.as_ptr())),
        ["in_Wide", "in_high"]
    );
    assert_eq!(
        names(expr_name_suffix(&e, b.as_ptr())),
        ["Wide_cm", "high_cm"]
    );
    assert_eq!(names(expr_name_to_lowercase(&e)), ["wide", "high"]);
    assert_eq!(names(expr_name_to_uppercase(&e)), ["WIDE", "HIGH"]);
}

#[test]
fn replace_reads_a_pattern_unless_literal() {
    let e = floats();
    let replaced = |pattern: &str, value: &str, literal| {
        let (pattern, value) = (str_block(pattern), str_block(value));
        names(expr_name_replace(
            &e,
            pattern.as_ptr(),
            value.as_ptr(),
            literal,
        ))
    };
    assert_eq!(replaced("^(.)i", "${1}o", 0), ["Wode", "hogh"]);
    assert_eq!(replaced("i", "I", 1), ["WIde", "hIgh"]);
    assert_eq!(replaced("^(.)i", "x", 1), ["Wide", "high"]);
}

#[test]
fn a_procedure_names_each_column() {
    let e = floats();
    let mapped = expr_name_map(&e, name_map_next_id(), reversed);
    assert_eq!(names(mapped), ["ediW", "hgih"]);
}

#[test]
fn a_procedure_names_each_struct_field() {
    let mapped = expr_name_map_fields(&col("At"), name_map_next_id(), reversed);
    let df = collected(mapped).unwrap();
    let fields = df
        .column("At")
        .unwrap()
        .struct_()
        .unwrap()
        .fields_as_series();
    let fields: Vec<&str> = fields.iter().map(|f| f.name().as_str()).collect();
    assert_eq!(fields, ["aX", "bY"]);
}

#[test]
fn a_procedure_that_fails_or_is_silent_fails_the_query() {
    for callback in [failing as NameCallback, silent] {
        let id = name_map_next_id();
        let reason = collected(expr_name_map(&floats(), id, callback))
            .unwrap_err()
            .to_string();
        let want = format!("renaming procedure #{id} failed");
        assert!(reason.contains(&want), "{reason}");
    }
}

#[test]
fn a_procedure_runs_on_its_own_thread_alone() {
    let mapped = built(expr_name_map(&floats(), name_map_next_id(), reversed));
    let plan = plan_of(frame()).select([mapped]);
    let elsewhere = plan.clone();
    let reason = std::thread::spawn(move || {
        elsewhere.collect().map_err(|e| e.to_string())
    })
    .join()
    .unwrap()
    .unwrap_err();
    assert!(reason.contains("off the thread that made it"), "{reason}");
    plan.clone().collect().unwrap();
    std::thread::spawn(move || plan.collect().map(|_| ()).unwrap())
        .join()
        .unwrap();
}

#[test]
fn a_dropped_procedure_is_reported_once() {
    let id = name_map_next_id();
    let mapped = expr_name_map(&floats(), id, reversed);
    let held = built(mapped);
    let copy = held.clone();
    let dropped = || {
        std::iter::from_fn(|| Some(name_map_take_dropped()))
            .take_while(|&id| id != 0)
            .collect::<Vec<u64>>()
    };
    drop(held);
    assert!(!dropped().contains(&id));
    drop(copy);
    assert!(dropped().contains(&id));
    assert!(!dropped().contains(&id));
}

#[test]
fn a_null_expression_is_refused_and_its_procedure_dropped() {
    let text = str_block("x");
    for e in [
        expr_name_prefix(ptr::null(), text.as_ptr()),
        expr_name_suffix(ptr::null(), text.as_ptr()),
        expr_name_replace(ptr::null(), text.as_ptr(), text.as_ptr(), 0),
        expr_name_to_lowercase(ptr::null()),
        expr_name_to_uppercase(ptr::null()),
        expr_name_map(ptr::null(), name_map_next_id(), reversed),
        expr_name_map_fields(ptr::null(), name_map_next_id(), reversed),
    ] {
        assert!(e.is_null());
        assert_eq!(recorded_error().as_deref(), Some("expr is null"));
    }
    assert!(expr_name_prefix(&floats(), ptr::null()).is_null());
    assert_eq!(recorded_error().as_deref(), Some("the prefix is null"));
}
