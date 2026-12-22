use super::test_util::*;
use super::*;

struct XorShift(u64);

impl XorShift {
    fn next(&mut self) -> u64 {
        let mut x = self.0;
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        self.0 = x;
        x
    }

    fn below(&mut self, n: usize) -> usize {
        (self.next() % n as u64) as usize
    }
}

const NAMES: &[&str] = &[
    "a",
    "b",
    "first name",
    "\"",
    "\\",
    "\0",
    "\r\n",
    "λ",
    "😀",
    "",
];

const UNITS: [TimeUnit; 3] = [
    TimeUnit::Nanoseconds,
    TimeUnit::Microseconds,
    TimeUnit::Milliseconds,
];

fn zone(name: &str) -> TimeZone {
    TimeZone::opt_try_new(Some(name)).unwrap().unwrap()
}

fn enum_of(categories: &[&str]) -> DataType {
    DataType::from_frozen_categories(
        FrozenCategories::new(categories.iter().copied()).unwrap(),
    )
}

fn leaves() -> Vec<DataType> {
    let mut leaves = vec![
        DataType::Boolean,
        DataType::Int8,
        DataType::Int16,
        DataType::Int32,
        DataType::Int64,
        DataType::UInt8,
        DataType::UInt16,
        DataType::UInt32,
        DataType::UInt64,
        DataType::Float32,
        DataType::Float64,
        DataType::String,
        DataType::Binary,
        DataType::BinaryOffset,
        DataType::Date,
        DataType::Time,
        DataType::Null,
        DataType::from_categories(Categories::global()),
        DataType::Decimal(10, 2),
        DataType::Decimal(38, 0),
        enum_of(&["a", "b"]),
        enum_of(&[]),
        enum_of(&["\"", "\\", "\0", "x y"]),
    ];
    for unit in UNITS {
        leaves.push(DataType::Duration(unit));
        leaves.push(DataType::Datetime(unit, None));
        leaves.push(DataType::Datetime(unit, Some(zone("UTC"))));
        leaves.push(DataType::Datetime(unit, Some(zone("Europe/London"))));
    }
    leaves
}

fn random_dtype(
    rng: &mut XorShift,
    leaves: &[DataType],
    depth: usize,
) -> DataType {
    if depth == 0 || rng.below(3) == 0 {
        return leaves[rng.below(leaves.len())].clone();
    }
    match rng.below(3) {
        0 => DataType::List(Box::new(random_dtype(rng, leaves, depth - 1))),
        1 => DataType::Array(
            Box::new(random_dtype(rng, leaves, depth - 1)),
            rng.below(5),
        ),
        _ => {
            let mut names: Vec<&str> = NAMES.to_vec();
            let count = rng.below(4);
            let fields = (0..count)
                .map(|_| {
                    let name = names.remove(rng.below(names.len()));
                    Field::new(
                        name.into(),
                        random_dtype(rng, leaves, depth - 1),
                    )
                })
                .collect();
            DataType::Struct(fields)
        }
    }
}

#[test]
fn every_generated_dtype_round_trips_through_text() {
    let leaves = leaves();
    let mut rng = XorShift(408);
    for _ in 0..2000 {
        let depth = rng.below(5);
        let dtype = random_dtype(&mut rng, &leaves, depth);
        let text = dtype_to_text(&dtype);
        let back = dtype_from_text(&text)
            .unwrap_or_else(|err| panic!("{text:?}: {err}"));
        assert_eq!(back, dtype, "{text:?}");
        assert_eq!(dtype_to_text(&back), text);
    }
}

const TEXTS: &[&str] = &[
    "int64",
    "binary-offset",
    "categorical",
    "(list int64)",
    "(array (array int64 3) 2)",
    "(array int64 0)",
    "(struct)",
    "(struct (\"a\" int64) (\"first name\" (list string)))",
    "(struct (\"\" null) (\"\0\" boolean) (\"x\r\ny\" date) (\"\\\"\\\\\" time))",
    "(struct (\"λ😀\" (datetime microseconds \"Europe/London\")))",
    "(list (datetime nanoseconds #f))",
    "(list (duration milliseconds))",
    "(list (decimal 10 2))",
    "(list (enum))",
    "(list (enum \"a\" \"b c\" \"\\\"\" \"\0\"))",
    "(list (struct (\"k\" (list int32))))",
];

#[test]
fn every_literal_text_reads_and_prints_back() {
    for text in TEXTS {
        let dtype = dtype_from_text(text)
            .unwrap_or_else(|err| panic!("{text:?}: {err}"));
        assert_eq!(dtype_to_text(&dtype), *text);
    }
}

#[test]
fn a_dtype_the_grammar_lacks_prints_as_unknown() {
    for dtype in [
        DataType::Int128,
        DataType::UInt128,
        DataType::Float16,
        DataType::Unknown(UnknownKind::Any),
    ] {
        assert_eq!(dtype_to_text(&dtype), "unknown");
    }
    assert_eq!(
        dtype_to_text(&DataType::List(Box::new(DataType::Int128))),
        "(list unknown)"
    );
    let err = dtype_from_text("unknown").unwrap_err().to_string();
    assert_eq!(err, "unknown is not a dtype to cast to");
    assert!(dtype_from_text("(list unknown)").is_err());
}

#[test]
fn a_zone_is_canonical_inside_nesting() {
    let dtype =
        dtype_from_text("(list (datetime microseconds \"+01:00\"))").unwrap();
    assert_eq!(
        dtype_to_text(&dtype),
        "(list (datetime microseconds \"Etc/GMT-1\"))"
    );
}

#[test]
fn holds_enum_looks_at_every_leaf() {
    for (text, expected) in [
        ("(enum \"a\")", true),
        ("(list (enum \"a\"))", true),
        ("(array (list (enum)) 2)", true),
        (
            "(struct (\"a\" int64) (\"b\" (struct (\"c\" (enum \"x\")))))",
            true,
        ),
        ("(list categorical)", false),
        ("(struct (\"a\" int64))", false),
        ("string", false),
    ] {
        assert_eq!(
            holds_enum(&dtype_from_text(text).unwrap()),
            expected,
            "{text}"
        );
    }
}

const MALFORMED: &[&str] = &[
    "",
    "(list int64",
    "(list  int64)",
    "(list int64) ",
    "(list i64)",
    "(array int64 -1)",
    "(array int64 01)",
    "(array int64 99999999999999999999999)",
    "(struct (a int64))",
    "(enum a)",
    "(datetime microseconds zoned)",
    "(datetime weeks #f)",
    "(struct (\"a",
    "(struct (\"a\\n\" int64))",
    "(decimal 0 0)",
    "(decimal 10 11)",
];

fn null_series() -> *mut Series {
    boxed(Series::new_null("n".into(), 2))
}

fn refused_cast(s: *const Series, text: StrArg) -> String {
    let out = series_cast_text(s, text);
    assert!(out.is_null());
    recorded_error().expect("a recorded reason")
}

fn cast_text(s: *const Series, text: &str) -> *mut Series {
    let block = str_block(text);
    let out = series_cast_text(s, block.as_ptr());
    assert!(!out.is_null(), "{text}: {:?}", recorded_error());
    out
}

fn nested_lists(depth: usize) -> String {
    format!("{}int64{}", "(list ".repeat(depth), ")".repeat(depth))
}

#[test]
fn series_cast_text_records_every_refusal() {
    let s = null_series();
    let cases: Vec<(String, String)> = MALFORMED
        .iter()
        .map(|text| (text.to_string(), "malformed dtype text at byte ".into()))
        .chain([
            (
                "(struct (\"a\" int64) (\"a\" string))".into(),
                "duplicate struct field name \"a\"".into(),
            ),
            ("unknown".into(), "unknown is not a dtype to cast to".into()),
            (
                nested_lists(MAX_DTYPE_TEXT_DEPTH + 1),
                "dtype text nests deeper than 256 levels".into(),
            ),
            (
                "(list (datetime microseconds \"Nope/Zone\"))".into(),
                "Nope/Zone".into(),
            ),
            ("(enum \"a\" \"a\")".into(), "duplicate".into()),
        ])
        .collect();
    for (text, reason) in &cases {
        let got = refused_cast(s, str_block(text).as_ptr());
        assert!(got.contains(reason.as_str()), "{text:?}: {got}");
        series_drop(cast_text(s, "(list int64)"));
        assert_eq!(recorded_error(), None);
    }
    assert_eq!(refused_cast(s, ptr::null()), "dtype text is null");
    let out = series_cast_text(ptr::null(), str_block("int64").as_ptr());
    assert!(out.is_null());
    assert_eq!(recorded_error().as_deref(), Some("series is null"));
    series_drop(s);
}

#[test]
fn series_cast_text_accepts_the_deepest_nesting() {
    let s = null_series();
    let out = cast_text(s, &nested_lists(MAX_DTYPE_TEXT_DEPTH));
    assert_eq!(
        take_str(series_dtype_text(out)),
        nested_lists(MAX_DTYPE_TEXT_DEPTH)
    );
    series_drop(out);
    series_drop(s);
}

#[test]
fn series_dtype_text_names_the_cast_dtype() {
    assert!(series_dtype_text(ptr::null()).is_null());
    let s = null_series();
    for text in TEXTS {
        let out = cast_text(s, text);
        assert_eq!(take_str(series_dtype_text(out)), *text);
        assert_eq!(series_null_count(out), 2);
        series_drop(out);
    }
    series_drop(s);
}

#[test]
fn a_target_holding_an_enum_casts_strictly() {
    let strings = Series::new("s".into(), &["a", "z"])
        .cast(&DataType::List(Box::new(DataType::String)))
        .unwrap();
    let s = boxed(strings);
    let refused = str_block("(list (enum \"a\" \"b\"))");
    assert!(series_cast_text(s, refused.as_ptr()).is_null());
    assert!(recorded_error().is_some());
    series_drop(cast_text(s, "(list (enum \"a\" \"b\" \"z\"))"));
    let ints = cast_text(s, "(list int64)");
    assert_eq!(unsafe { &*ints }.null_count(), 0);
    let inner = unsafe { &*ints }.list().unwrap().get_as_series(0).unwrap();
    assert_eq!(inner.null_count(), 1);
    series_drop(ints);
    series_drop(s);
}

/// Casts `values` to each dtype text in turn, and prints the last column.
fn cast_chain(values: Series, texts: &[&str]) -> String {
    let mut s = boxed(values);
    for text in texts {
        let next = cast_text(s, text);
        assert_eq!(take_str(series_dtype_text(next)), *text);
        series_drop(s);
        s = next;
    }
    let shown = unsafe { &*s }
        .iter()
        .map(|v| v.to_string())
        .collect::<Vec<_>>()
        .join(" ");
    series_drop(s);
    shown
}

/// Upstream casts the leaves of these to the physical type and relabels them.
#[test]
fn a_cast_that_changes_the_container_casts_the_leaves() {
    let ints = || Series::new("s".into(), &[1i64, 2]);
    let texts = || Series::new("s".into(), &["1.5", "x"]);
    let cases: [(Series, &[&str], &[&str]); 5] = [
        (
            ints(),
            &["(list int64)", "(array (decimal 5 1) 1)"],
            &[
                "(list int64)",
                "(list (decimal 5 1))",
                "(array (decimal 5 1) 1)",
            ],
        ),
        (
            ints(),
            &["(list int64)", "(array int64 1)", "(list (decimal 5 1))"],
            &["(list int64)", "(list (decimal 5 1))"],
        ),
        (
            texts(),
            &["(list string)", "(array (decimal 5 1) 1)"],
            &[
                "(list string)",
                "(list (decimal 5 1))",
                "(array (decimal 5 1) 1)",
            ],
        ),
        (
            ints(),
            &["(list (decimal 5 1))"],
            &["(list int64)", "(list (decimal 5 1))"],
        ),
        (ints(), &["(list date)"], &["(list int64)", "(list date)"]),
    ];
    for (values, direct, by_list) in cases {
        assert_eq!(
            cast_chain(values.clone(), direct),
            cast_chain(values, by_list),
            "{direct:?}"
        );
    }
}

/// Upstream's strict check reads the elements an Array keeps below a null row
/// as failures.
#[test]
fn a_strict_cast_of_nested_arrays_keeps_a_null_row() {
    let list = |inner| DataType::List(Box::new(inner));
    let pair = |inner| DataType::Array(Box::new(inner), 2);
    let row = Series::new("".into(), &[1i64, 2]).implode().unwrap();
    let mut rows = row.clone().into_series();
    rows.append(&row.into_series()).unwrap();
    let ints = DataType::Int64;
    let floats = DataType::Float64;
    let sources = [
        list(list(ints.clone())),
        list(pair(ints.clone())),
        pair(list(ints.clone())),
        pair(pair(ints)),
    ];
    let targets = [
        list(list(floats.clone())),
        list(pair(floats.clone())),
        pair(list(floats.clone())),
        pair(pair(floats)),
    ];
    for cells in [[Some(rows.clone()), None], [None, Some(rows)]] {
        let nested = Series::new("s".into(), &cells);
        for source in &sources {
            let from = nested.strict_cast(source).unwrap();
            for target in &targets {
                let out = from.strict_cast(target);
                let out = out.unwrap_or_else(|e| {
                    panic!("{source:?} to {target:?}: {e}")
                });
                assert_eq!(out.dtype(), target);
                assert_eq!(out.null_count(), 1);
                let shown = out.strict_cast(&targets[0]).unwrap();
                let want = nested.strict_cast(&targets[0]).unwrap();
                assert!(shown.equals_missing(&want), "{source:?}");
            }
        }
    }
}

#[test]
fn a_strict_cast_reports_a_value_that_does_not_fit_beside_a_null_row() {
    let shapes = |leaf: DataType| {
        let list = |inner| DataType::List(Box::new(inner));
        let pair = |inner| DataType::Array(Box::new(inner), 2);
        [
            list(list(leaf.clone())),
            list(pair(leaf.clone())),
            pair(list(leaf.clone())),
            pair(pair(leaf)),
        ]
    };
    let row = |values: [i64; 2]| {
        Series::new("".into(), &values)
            .implode()
            .unwrap()
            .into_series()
    };
    let mut rows = row([1, 2]);
    rows.append(&row([3, 300])).unwrap();
    for cells in [[Some(rows.clone()), None], [None, Some(rows)]] {
        let nested = Series::new("s".into(), &cells);
        for source in shapes(DataType::Int64) {
            let from = nested.strict_cast(&source).unwrap();
            for target in shapes(DataType::Int8) {
                let failed = from.strict_cast(&target).unwrap_err().to_string();
                assert!(
                    failed.contains("failed"),
                    "{source:?} to {target:?}: {failed}"
                );
            }
        }
    }
    let texts = Series::new("s".into(), &["1", "x"]);
    for leaf in [DataType::Int64, DataType::Decimal(5, 1)] {
        let target = DataType::List(Box::new(leaf));
        assert!(texts.strict_cast(&target).is_err(), "{target:?}");
    }
}

#[test]
fn a_flat_column_cast_to_a_list_keeps_only_its_own_null_rows() {
    let texts = Series::new("s".into(), &[Some("1.5"), None, Some("x")]);
    for leaf in [DataType::Float64, DataType::Decimal(5, 1), DataType::Date] {
        let out = texts.cast(&DataType::List(Box::new(leaf.clone()))).unwrap();
        let out = out.list().unwrap();
        assert_eq!(out.inner_dtype(), &leaf);
        let rows: Vec<Option<usize>> = (0..3)
            .map(|i| out.get_as_series(i).map(|row| row.len()))
            .collect();
        assert_eq!(rows, [Some(1), None, Some(1)], "{leaf:?}");
        assert_eq!(out.get_as_series(2).unwrap().null_count(), 1, "{leaf:?}");
    }
}

fn null_frame() -> DataFrame {
    DataFrame::new_infer_height(vec![Series::new_null("n".into(), 2).into()])
        .unwrap()
}

#[test]
fn expr_cast_text_casts_and_records_refusals() {
    let e = boxed(col("n"));
    let block = str_block("(struct (\"a\" (list int64)))");
    let cast = expr_cast_text(e, block.as_ptr());
    assert!(!cast.is_null(), "{:?}", recorded_error());
    let out = null_frame()
        .lazy()
        .select([unsafe { &*cast }.clone()])
        .collect()
        .unwrap();
    assert_eq!(
        dtype_to_text(out.columns()[0].dtype()),
        "(struct (\"a\" (list int64)))"
    );
    expr_drop(cast);
    for text in MALFORMED {
        assert!(expr_cast_text(e, str_block(text).as_ptr()).is_null());
        let reason = recorded_error().expect("a recorded reason");
        assert!(
            reason.starts_with("malformed dtype text at byte "),
            "{reason}"
        );
    }
    assert!(expr_cast_text(e, ptr::null()).is_null());
    assert_eq!(recorded_error().as_deref(), Some("dtype text is null"));
    assert!(expr_cast_text(ptr::null(), block.as_ptr()).is_null());
    assert_eq!(recorded_error().as_deref(), Some("expression is null"));
    expr_drop(e);
}

#[test]
fn expr_dtype_col_text_selects_by_nested_dtype() {
    let block = str_block("(list int64)");
    let selector = expr_dtype_col_text(block.as_ptr());
    assert!(!selector.is_null(), "{:?}", recorded_error());
    let df = DataFrame::new_infer_height(vec![
        Series::new_null("n".into(), 1).into(),
        Series::new_null("l".into(), 1)
            .cast(&DataType::List(Box::new(DataType::Int64)))
            .unwrap()
            .into(),
    ])
    .unwrap();
    let out = df
        .lazy()
        .select([unsafe { &*selector }.clone()])
        .collect()
        .unwrap();
    let names: Vec<&str> = out
        .get_column_names()
        .iter()
        .map(|name| name.as_str())
        .collect();
    assert_eq!(names, vec!["l"]);
    expr_drop(selector);
    for text in MALFORMED {
        assert!(expr_dtype_col_text(str_block(text).as_ptr()).is_null());
        assert!(recorded_error().is_some(), "{text:?}");
    }
    assert!(expr_dtype_col_text(ptr::null()).is_null());
    assert_eq!(recorded_error().as_deref(), Some("dtype text is null"));
}
