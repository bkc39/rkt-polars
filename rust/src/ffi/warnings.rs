//! What polars warns of, which it would print to stderr itself.  Racket reads
//! `WAITING` after each call, and takes the warnings when it is not 0.

use polars_core::error::{set_warning_function, PolarsWarning};
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::{Mutex, MutexGuard, PoisonError};

use super::strings::{str_list_out, StrListOut};

static WARNINGS: Mutex<Vec<String>> = Mutex::new(Vec::new());
static WAITING: AtomicU32 = AtomicU32::new(0);

fn warnings() -> MutexGuard<'static, Vec<String>> {
    WARNINGS.lock().unwrap_or_else(PoisonError::into_inner)
}

/// Polars warns once for each chunk or thread; one copy of a text is kept.
fn keep(text: &str, _: PolarsWarning) {
    let mut warnings = warnings();
    if !warnings.iter().any(|kept| kept == text) {
        warnings.push(text.to_string());
        WAITING.store(1, Ordering::Release);
    }
}

/// Keeps polars' warnings from now on, and gives the address of `WAITING`.
#[no_mangle]
pub extern "C" fn warnings_keep() -> *const u32 {
    set_warning_function(keep);
    WAITING.as_ptr()
}

/// The warnings kept since the last call.
#[no_mangle]
pub extern "C" fn warnings_take() -> StrListOut {
    let mut warnings = warnings();
    WAITING.store(0, Ordering::Release);
    str_list_out(std::mem::take(&mut *warnings))
}
