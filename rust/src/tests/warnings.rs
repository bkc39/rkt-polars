use super::test_util::*;
use super::*;
use polars_core::error::polars_warn;

#[test]
fn a_warning_waits_once_until_it_is_taken() {
    let waiting = warnings_keep();
    polars_warn!("the test's {}", "warning");
    polars_warn!(Deprecation, "the test's warning");
    assert_eq!(unsafe { *waiting }, 1);
    let ours = |texts: Vec<String>| {
        texts
            .iter()
            .filter(|text| *text == "the test's warning")
            .count()
    };
    assert_eq!(ours(take_strs(warnings_take())), 1);
    assert_eq!(ours(take_strs(warnings_take())), 0);
}
