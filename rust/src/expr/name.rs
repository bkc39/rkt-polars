//! Renaming an expression's output, by a rule Polars knows or by a caller's
//! procedure.

use crate::prelude::*;
use crate::{
    boxed_result, deref_arg, name_arg, scalar_result, str_list_out, StrArg,
    StrListOut,
};
use std::cell::Cell;
use std::collections::BTreeMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};

#[no_mangle]
pub extern "C" fn expr_name_prefix(
    e: *const Expr,
    prefix: StrArg,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let prefix = unsafe { name_arg(prefix, "the prefix") }?;
        Ok(e.clone().name().prefix(prefix))
    })
}

#[no_mangle]
pub extern "C" fn expr_name_suffix(
    e: *const Expr,
    suffix: StrArg,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let suffix = unsafe { name_arg(suffix, "the suffix") }?;
        Ok(e.clone().name().suffix(suffix))
    })
}

#[no_mangle]
pub extern "C" fn expr_name_to_lowercase(e: *const Expr) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().name().to_lowercase())
    })
}

#[no_mangle]
pub extern "C" fn expr_name_to_uppercase(e: *const Expr) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().name().to_uppercase())
    })
}

#[no_mangle]
pub extern "C" fn expr_name_replace(
    e: *const Expr,
    pattern: StrArg,
    value: StrArg,
    literal: u8,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let pattern = unsafe { name_arg(pattern, "the pattern") }?;
        let value = unsafe { name_arg(value, "the replacement") }?;
        Ok(e.clone().name().replace(pattern, value, literal != 0))
    })
}

/// What a caller's procedure has answered, and the names it is yet to be
/// asked. The procedure itself never runs inside Polars: a query that meets a
/// name without an answer fails, the caller answers and runs it again.
#[derive(Default)]
struct Answers {
    given: BTreeMap<PlSmallStr, PlSmallStr>,
    wanted: Vec<PlSmallStr>,
}

static LAST_ID: AtomicU64 = AtomicU64::new(0);
static LIVE: Mutex<BTreeMap<u64, Answers>> = Mutex::new(BTreeMap::new());
static DROPPED: Mutex<Vec<u64>> = Mutex::new(Vec::new());

thread_local! {
    /// The map `lazyframe_probe_names` asks every name of, or 0.
    static PROBED: Cell<u64> = const { Cell::new(0) };
}

/// In every name a probe makes up; no answer is wanted for one.
const PLACEHOLDER: char = '\u{0}';

fn locked<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex.lock().unwrap_or_else(PoisonError::into_inner)
}

struct NameMap {
    id: u64,
}

impl NameMap {
    fn new(id: u64) -> Self {
        locked(&LIVE).insert(id, Answers::default());
        NameMap { id }
    }

    fn call(&self, name: PlSmallStr) -> PolarsResult<PlSmallStr> {
        let mut live = locked(&LIVE);
        let answers = live.entry(self.id).or_default();
        if let Some(answer) = answers.given.get(&name) {
            return Ok(answer.clone());
        }
        let made_up = name.contains(PLACEHOLDER);
        if !made_up && !answers.wanted.contains(&name) {
            answers.wanted.push(name.clone());
        }
        polars_ensure!(
            PROBED.get() == self.id,
            ComputeError: "name map #{} has no answer for {:?}", self.id, name.as_str()
        );
        Ok(format!("{PLACEHOLDER}{name}").into())
    }

    fn into_plan(self) -> PlanCallback<PlSmallStr, PlSmallStr> {
        PlanCallback::new(move |name| self.call(name))
    }
}

impl Drop for NameMap {
    fn drop(&mut self) {
        locked(&LIVE).remove(&self.id);
        locked(&DROPPED).push(self.id);
    }
}

/// An id for the next map, never given twice in a process.
#[no_mangle]
pub extern "C" fn name_map_next_id() -> u64 {
    scalar_result(0, || Ok(LAST_ID.fetch_add(1, Ordering::Relaxed) + 1))
}

/// The id of a map no expression holds any more, or 0 if none is left to
/// report.
#[no_mangle]
pub extern "C" fn name_map_take_dropped() -> u64 {
    scalar_result(0, || Ok(locked(&DROPPED).pop().unwrap_or(0)))
}

/// The names the map `id` lacked an answer for since the last call.
#[no_mangle]
pub extern "C" fn name_map_take_wanted(id: u64) -> StrListOut {
    scalar_result(ptr::null_mut(), || {
        let wanted = locked(&LIVE)
            .get_mut(&id)
            .map(|answers| std::mem::take(&mut answers.wanted))
            .unwrap_or_default();
        Ok(str_list_out(wanted))
    })
}

/// Has the map `id` name `name` `answer` from now on; 1, or 0 with a reason.
#[no_mangle]
pub extern "C" fn name_map_answer(id: u64, name: StrArg, answer: StrArg) -> u8 {
    scalar_result(0, || {
        let name = unsafe { name_arg(name, "the name") }?;
        let answer = unsafe { name_arg(answer, "the new name") }?;
        if let Some(answers) = locked(&LIVE).get_mut(&id) {
            answers.given.insert(name.into(), answer.into());
        }
        Ok(1)
    })
}

struct Probe;

impl Drop for Probe {
    fn drop(&mut self) {
        PROBED.set(0);
    }
}

/// Resolves the plan's schema so that the map `id` wants every name it will
/// be asked at once, not only the first; 1, or 0 with a reason. The plan is
/// a new `LazyFrame`, as clones share the resolved plan a collect reuses.
#[no_mangle]
pub extern "C" fn lazyframe_probe_names(lf: *const LazyFrame, id: u64) -> u8 {
    scalar_result(0, || {
        let lf = unsafe { deref_arg(lf, "lazyframe") }?;
        let mut fresh = LazyFrame::from(lf.logical_plan.clone());
        PROBED.set(id);
        let _probe = Probe;
        fresh.collect_schema()?;
        Ok(1)
    })
}

/// `e` named by the map `id`, new to this call.
#[no_mangle]
pub extern "C" fn expr_name_map(e: *const Expr, id: u64) -> *mut Expr {
    boxed_result(|| {
        let map = NameMap::new(id);
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().name().map(map.into_plan()))
    })
}

/// As `expr_name_map`, for the names of a struct's fields.
#[no_mangle]
pub extern "C" fn expr_name_map_fields(e: *const Expr, id: u64) -> *mut Expr {
    boxed_result(|| {
        let map = NameMap::new(id);
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().name().map_fields(map.into_plan()))
    })
}

/// `e` with the output name of `like`, the renamings in it included: the
/// walk is `expr_output_name`'s, which fails where `like` is many columns.
fn named_as(e: Expr, like: &Expr) -> Expr {
    for part in like {
        match part {
            Expr::RenameAlias { expr, function } => {
                return Expr::RenameAlias {
                    expr: Arc::new(named_as(e, expr)),
                    function: function.clone(),
                }
            }
            Expr::Over { function, .. } => return named_as(e, function),
            Expr::Column(_)
            | Expr::Alias(..)
            | Expr::KeepName(_)
            | Expr::Literal(_)
            | Expr::Len
            | Expr::Selector(_) => break,
            _ => {}
        }
    }
    match like.clone().meta().output_name() {
        Ok(name) => e.alias(name),
        Err(_) => e.name().keep(),
    }
}

/// `e` named as `like` would be: for an operation whose first operand is not
/// the one that names it.
#[no_mangle]
pub extern "C" fn expr_named_as(
    e: *const Expr,
    like: *const Expr,
) -> *mut Expr {
    boxed_result(|| {
        let e = unsafe { deref_arg(e, "expr") }?;
        let like = unsafe { deref_arg(like, "expr") }?;
        Ok(named_as(e.clone(), like))
    })
}
