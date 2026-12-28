//! Renaming an expression's output, by a rule Polars knows or by a caller's
//! procedure.

use crate::prelude::*;
use crate::{
    boxed_result, deref_arg, name_arg, scalar_result, str_out, StrArg, StrOut,
};
use std::cell::RefCell;
use std::collections::HashMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Mutex, PoisonError};
use std::thread::{self, ThreadId};

macro_rules! renaming {
    ($name:ident, $method:ident $(, $arg:ident: $what:literal)*) => {
        #[no_mangle]
        pub extern "C" fn $name(
            e: *const Expr,
            $($arg: StrArg,)*
        ) -> *mut Expr {
            boxed_result(|| {
                let e = unsafe { deref_arg(e, "expr") }?;
                $(let $arg = unsafe { name_arg($arg, $what) }?;)*
                Ok(e.clone().name().$method($($arg),*))
            })
        }
    };
}

renaming!(expr_name_prefix, prefix, text: "the prefix");
renaming!(expr_name_suffix, suffix, text: "the suffix");
renaming!(expr_name_to_lowercase, to_lowercase);
renaming!(expr_name_to_uppercase, to_uppercase);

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

/// Given a procedure's id and a name it owns, calls `name_map_reply` with
/// the new name and returns 1, or returns 0. It must not unwind.
pub type NameCallback = extern "C" fn(u64, StrOut) -> u8;

thread_local! {
    static REPLY: RefCell<Option<PlSmallStr>> = const { RefCell::new(None) };
}

static LAST_ID: AtomicU64 = AtomicU64::new(0);
static DROPPED: Mutex<Vec<u64>> = Mutex::new(Vec::new());

/// A caller's procedure. Racket code may run only on the thread that called
/// into Rust, and Polars renames struct fields again on its workers, so the
/// procedure runs on the thread that made it alone and each answer is kept.
struct NameMap {
    id: u64,
    callback: NameCallback,
    thread: ThreadId,
    answers: Mutex<HashMap<PlSmallStr, PlSmallStr>>,
}

impl NameMap {
    fn new(id: u64, callback: NameCallback) -> Self {
        NameMap {
            id,
            callback,
            thread: thread::current().id(),
            answers: Mutex::default(),
        }
    }

    fn answers(
        &self,
    ) -> std::sync::MutexGuard<'_, HashMap<PlSmallStr, PlSmallStr>> {
        self.answers.lock().unwrap_or_else(PoisonError::into_inner)
    }

    fn call(&self, name: PlSmallStr) -> PolarsResult<PlSmallStr> {
        if let Some(answer) = self.answers().get(&name) {
            return Ok(answer.clone());
        }
        polars_ensure!(
            thread::current().id() == self.thread,
            ComputeError: "a renaming procedure ran off the thread that made it"
        );
        REPLY.take();
        let replied = (self.callback)(self.id, str_out(&name)) != 0;
        let answer = REPLY.take().filter(|_| replied).ok_or_else(|| {
            polars_err!(
                ComputeError: "renaming procedure #{} failed", self.id
            )
        })?;
        self.answers().insert(name, answer.clone());
        Ok(answer)
    }

    fn into_plan(self) -> PlanCallback<PlSmallStr, PlSmallStr> {
        PlanCallback::new(move |name| self.call(name))
    }
}

impl Drop for NameMap {
    fn drop(&mut self) {
        DROPPED
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .push(self.id);
    }
}

/// An id for the next procedure, never given twice in a process.
#[no_mangle]
pub extern "C" fn name_map_next_id() -> u64 {
    LAST_ID.fetch_add(1, Ordering::Relaxed) + 1
}

/// The id of a procedure no expression holds any more, or 0 if none is left
/// to report.
#[no_mangle]
pub extern "C" fn name_map_take_dropped() -> u64 {
    scalar_result(0, || {
        Ok(DROPPED
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .pop()
            .unwrap_or(0))
    })
}

/// The new name, from within a `NameCallback`; 1, or 0 if it is no string.
#[no_mangle]
pub extern "C" fn name_map_reply(name: StrArg) -> u8 {
    scalar_result(0, || {
        let name = unsafe { name_arg(name, "the new name") }?;
        REPLY.set(Some(name.into()));
        Ok(1)
    })
}

/// `e` named by the procedure `id`, which `callback` runs.
#[no_mangle]
pub extern "C" fn expr_name_map(
    e: *const Expr,
    id: u64,
    callback: NameCallback,
) -> *mut Expr {
    boxed_result(|| {
        let map = NameMap::new(id, callback);
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().name().map(map.into_plan()))
    })
}

/// As `expr_name_map`, for the names of a struct's fields.
#[no_mangle]
pub extern "C" fn expr_name_map_fields(
    e: *const Expr,
    id: u64,
    callback: NameCallback,
) -> *mut Expr {
    boxed_result(|| {
        let map = NameMap::new(id, callback);
        let e = unsafe { deref_arg(e, "expr") }?;
        Ok(e.clone().name().map_fields(map.into_plan()))
    })
}
