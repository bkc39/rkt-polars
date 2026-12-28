use super::test_util::*;
use super::*;

fn new_id() -> u64 {
    (name_map_next_owner() << 32) | 1
}

/// The ids of an inner map and the one around it.
fn nested_ids() -> [u64; 2] {
    let inner = new_id();
    [inner, inner + 1]
}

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

fn reversed(name: &str) -> String {
    name.chars().rev().collect()
}

fn wanted(id: u64) -> Vec<String> {
    take_strs(name_map_take_wanted(id))
}

fn answer(id: u64, names: &[String]) {
    for name in names {
        let (old, new) = (str_block(name), str_block(&reversed(name)));
        assert_eq!(name_map_answer(id, old.as_ptr(), new.as_ptr()), 1);
    }
}

fn mapped(
    e: Expr,
    map: extern "C" fn(*const Expr, u64) -> *mut Expr,
) -> (u64, LazyFrame) {
    let id = new_id();
    (id, plan_of(frame()).select([built(map(&e, id))]))
}

fn schema_names(plan: &LazyFrame) -> PolarsResult<Vec<String>> {
    let df = plan.clone().collect()?;
    Ok(df
        .get_column_names()
        .iter()
        .map(|n| n.to_string())
        .collect())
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
fn a_map_fails_a_query_until_it_has_its_answers() {
    let (id, plan) = mapped(floats(), expr_name_map);
    for name in ["Wide", "high"] {
        let reason = schema_names(&plan).unwrap_err().to_string();
        let want = format!("name map #{id} has no answer for \"{name}\"");
        assert!(reason.contains(&want), "{reason}");
        let names = wanted(id);
        assert_eq!(names, [name]);
        assert!(wanted(id).is_empty());
        answer(id, &names);
    }
    assert_eq!(schema_names(&plan).unwrap(), ["ediW", "hgih"]);
}

#[test]
fn a_probe_wants_every_name_and_leaves_the_plan_alone() {
    let (id, plan) = mapped(floats(), expr_name_map);
    assert!(schema_names(&plan).is_err());
    assert_eq!(lazyframe_probe_names(&plan, id), 1);
    let names = wanted(id);
    assert_eq!(names, ["Wide", "high"]);
    assert!(schema_names(&plan).is_err());
    answer(id, &names);
    assert_eq!(schema_names(&plan).unwrap(), ["ediW", "hgih"]);
}

#[test]
fn a_probe_wants_no_name_it_made_up() {
    let id = new_id();
    let e = built(expr_name_map(&floats(), id));
    let twice = plan_of(frame()).select([e.clone()]).select([e]);
    assert_eq!(lazyframe_probe_names(&twice, id), 1);
    let names = wanted(id);
    assert_eq!(names, ["Wide", "high"]);
    answer(id, &names);
    assert!(schema_names(&twice).is_err());
    let names = wanted(id);
    assert_eq!(names, ["ediW"]);
    answer(id, &names);
    assert_eq!(lazyframe_probe_names(&twice, id), 1);
    answer(id, &wanted(id));
    assert_eq!(schema_names(&twice).unwrap(), ["Wide", "high"]);
}

#[test]
fn a_probe_ends_at_the_first_stage_to_make_up_a_name() {
    let id = new_id();
    let e = built(expr_name_map(&floats(), id));
    let [pattern, value] = ["^.", "x"].map(str_block);
    let cut = built(expr_name_replace(
        &floats(),
        pattern.as_ptr(),
        value.as_ptr(),
        0,
    ));
    let again = plan_of(frame()).select([e.clone()]).select([cut]);
    let both = again.clone().select([e.clone()]);
    for names in [["Wide", "high"], ["xdiW", "xgih"]] {
        assert_eq!(lazyframe_probe_names(&both, id), 1);
        assert_eq!(wanted(id), names);
        answer(id, &names.map(String::from));
    }
    assert_eq!(schema_names(&both).unwrap(), ["Widx", "higx"]);

    let side = |id| {
        let e = built(expr_name_map(&floats(), id));
        plan_of(frame()).select([e])
    };
    let [left, right] = [new_id(), new_id()];
    let sides = concat_lf_horizontal(
        [again, side(left), side(right)],
        HConcatOptions::default(),
    )
    .unwrap();
    for id in [left, right] {
        assert_eq!(lazyframe_probe_names(&sides, id), 1);
        let names = wanted(id);
        assert_eq!(names, ["Wide", "high"]);
        answer(id, &names);
    }
}

#[test]
fn a_probe_wants_no_name_an_inner_map_made_up() {
    let [inner, outer] = nested_ids();
    let e = built(expr_name_map(&floats(), inner));
    let [pattern, value] = ["[^a-zA-Z]", ""].map(str_block);
    let cleaned =
        built(expr_name_replace(&e, pattern.as_ptr(), value.as_ptr(), 0));
    let plan = plan_of(frame()).select([built(expr_name_map(&cleaned, outer))]);
    answer(inner, &["Wide".into()]);
    assert_eq!(lazyframe_probe_names(&plan, outer), 1);
    assert_eq!(wanted(outer), ["ediW"]);
    assert_eq!(lazyframe_probe_names(&plan, inner), 1);
    assert_eq!(wanted(inner), ["high"]);
    assert!(wanted(outer).is_empty());
}

#[test]
fn a_probe_asks_one_map_and_no_other() {
    let [inner, outer] = nested_ids();
    let e = built(expr_name_map(&floats(), inner));
    let both = plan_of(frame()).select([
        built(expr_name_map(&e, outer)),
        built(expr_name_map(&col("At"), outer)),
    ]);
    assert_eq!(lazyframe_probe_names(&both, inner), 1);
    assert!(wanted(outer).is_empty());
    let names = wanted(inner);
    assert_eq!(names, ["Wide", "high"]);
    answer(inner, &names);
    assert_eq!(lazyframe_probe_names(&both, outer), 1);
    let names = wanted(outer);
    assert_eq!(names, ["ediW", "hgih", "At"]);
    answer(outer, &names);
    assert_eq!(schema_names(&both).unwrap(), ["Wide", "high", "tA"]);
}

#[test]
fn a_probe_that_fails_says_why_and_ends() {
    let (id, plan) = mapped(floats(), expr_name_map);
    let later = plan.select([col("zz")]);
    assert_eq!(lazyframe_probe_names(&later, id), 1);
    assert_eq!(wanted(id), ["Wide", "high"]);
    let missing = plan_of(frame())
        .select([built(expr_name_map(&floats(), id)), col("zz")]);
    assert_eq!(lazyframe_probe_names(&missing, id), 0);
    let reason = recorded_error().unwrap();
    assert!(reason.contains("zz"), "{reason}");
    assert_eq!(wanted(id), ["Wide", "high"]);
    assert!(schema_names(&missing).is_err());
    assert_eq!(lazyframe_probe_names(ptr::null(), id), 0);
    assert_eq!(recorded_error().as_deref(), Some("lazyframe is null"));
}

#[test]
fn a_map_names_each_struct_field() {
    let (id, plan) = mapped(col("At"), expr_name_map_fields);
    assert_eq!(lazyframe_probe_names(&plan, id), 1);
    answer(id, &wanted(id));
    let df = plan.collect().unwrap();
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
fn the_first_answer_serves_every_thread() {
    let (id, plan) = mapped(floats(), expr_name_map);
    answer(id, &["Wide", "high"].map(String::from));
    let kept = plan.clone();
    let names = std::thread::spawn(move || schema_names(&plan).unwrap())
        .join()
        .unwrap();
    assert_eq!(names, ["ediW", "hgih"]);
    let [old, new] = ["Wide", "late"].map(str_block);
    assert_eq!(name_map_answer(id, old.as_ptr(), new.as_ptr()), 1);
    assert_eq!(schema_names(&kept).unwrap(), ["ediW", "hgih"]);
    assert!(wanted(id).is_empty());
    let text = str_block("x");
    assert_eq!(name_map_answer(id, text.as_ptr(), ptr::null()), 0);
    assert_eq!(recorded_error().as_deref(), Some("the new name is null"));
}

#[test]
fn a_name_that_holds_nul_is_asked_for() {
    let id = new_id();
    let e = built(expr_name_map(&all().as_expr(), id));
    let plan = plan_of(vec![Series::new("a\0b".into(), [1i64])]).select([e]);
    assert!(schema_names(&plan).is_err());
    assert_eq!(lazyframe_probe_names(&plan, id), 1);
    let names = wanted(id);
    assert_eq!(names, ["a\0b"]);
    answer(id, &names);
    assert_eq!(schema_names(&plan).unwrap(), ["b\0a"]);
}

#[test]
fn a_dropped_map_is_reported_once() {
    let id = new_id();
    let held = built(expr_name_map(&floats(), id));
    let copy = held.clone();
    let mut seen = Vec::new();
    let mut dropped = || {
        seen.extend(
            std::iter::from_fn(|| Some(name_map_take_dropped(id >> 32)))
                .take_while(|&id| id != 0),
        );
        seen.iter().filter(|&&other| other == id).count()
    };
    drop(held);
    assert_eq!(dropped(), 0);
    drop(copy);
    assert_eq!(name_map_take_dropped(name_map_next_owner()), 0);
    assert_eq!(dropped(), 1);
    assert_eq!(dropped(), 1);
}

#[test]
fn a_null_expression_is_refused() {
    let text = str_block("x");
    for e in [
        expr_name_prefix(ptr::null(), text.as_ptr()),
        expr_name_suffix(ptr::null(), text.as_ptr()),
        expr_name_replace(ptr::null(), text.as_ptr(), text.as_ptr(), 0),
        expr_name_to_lowercase(ptr::null()),
        expr_name_to_uppercase(ptr::null()),
        expr_name_map(ptr::null(), new_id()),
        expr_name_map_fields(ptr::null(), new_id()),
    ] {
        assert!(e.is_null());
        assert_eq!(recorded_error().as_deref(), Some("expr is null"));
    }
    assert!(expr_name_prefix(&floats(), ptr::null()).is_null());
    assert_eq!(recorded_error().as_deref(), Some("the prefix is null"));
}

#[test]
fn a_name_is_taken_with_its_renamings() {
    let named =
        |like: Expr| names(expr_named_as(&(lit(1.0) / like.clone()), &like));
    assert_eq!(named(col("Wide")), ["Wide"]);
    assert_eq!(named(col("Wide").alias("z")), ["z"]);
    assert_eq!(named(floats()), ["Wide", "high"]);
    assert_eq!(named(floats().name().prefix("in_")), ["in_Wide", "in_high"]);
    assert_eq!(
        named(floats().name().prefix("in_").name().suffix("_cm") * lit(2.0)),
        ["in_Wide_cm", "in_high_cm"]
    );
    assert_eq!(
        named(
            floats()
                .name()
                .to_uppercase()
                .sum()
                .over([col("high")])
                .unwrap()
        ),
        ["WIDE", "HIGH"]
    );
    let row = col("Wide").cast(DataType::Int32);
    let step = Duration::parse("1i");
    let sums = floats().name().to_uppercase().sum();
    assert_eq!(
        named(sums.rolling(row, step, -step, ClosedWindow::Right)),
        ["WIDE", "HIGH"]
    );
    assert_eq!(named(col("Wide").alias("z").name().keep()), ["Wide"]);
    assert_eq!(named(lit(2.0)), ["literal"]);
}
