//! The keys that a join shares between its tables for the strings that R holds
//! in an encoding other than ASCII and UTF-8 (`Access::shared_text_keys()`):
//! the address of the `CHARSXP` of the same text marked as UTF-8, which R's
//! cache of strings holds once for each text, so that such a string's key is
//! the key of its text in every vector.
//!
//! R makes that `CHARSXP` (`Rf_mkCharLenCE()`) where no vector holds it. A
//! collection would free a string that nothing references and could give its
//! address to another text, whose key would then equal it. The scope of a join
//! ([`scope()`]) holds every `CHARSXP` it makes in character vectors that R
//! preserves until the scope ends, and a map from each string to its key, so
//! that each string is translated once in a call.
//!
//! spec: R8/joins#keys

use std::cell::RefCell;

use extendr_api::SEXP;
use extendr_ffi::{
    R_PreserveObject, R_ReleaseObject, R_xlen_t, Rf_allocVector, Rf_mkCharLenCE, SET_STRING_ELT,
    SEXPTYPE, cetype_t,
};
use rtemis_r8::table::keys::KeyMap;

/// The strings that one character vector of the scope holds.
const CHUNK: usize = 4096;

/// The keys of a scope: each string's key, and the vectors that hold the
/// strings that the scope made.
#[derive(Default)]
pub(crate) struct Keys {
    of: KeyMap<usize, usize>,
    kept: Vec<SEXP>,
    fill: usize,
    /// The character vectors whose keys `Access::text_keys()` wrote as their
    /// shared keys.
    shared: Vec<usize>,
}

impl Keys {
    /// Whether the scope has made the key of a string: a table of the call
    /// holds a string in an encoding other than ASCII and UTF-8, and the
    /// strings of the other table that equal it are likely of that encoding,
    /// whose keys that `Access::text_keys()` writes unchecked would match
    /// none.
    pub(crate) fn made_any(&self) -> bool {
        !self.of.is_empty()
    }

    /// Notes that `Access::text_keys()` wrote the shared keys of the
    /// character vector `x`.
    pub(crate) fn note_shared(&mut self, x: SEXP) {
        if !self.shared.contains(&(x as usize)) {
            self.shared.push(x as usize);
        }
    }

    /// Whether `Access::text_keys()` wrote the shared keys of the character
    /// vector `x`.
    pub(crate) fn wrote_shared(&self, x: SEXP) -> bool {
        self.shared.contains(&(x as usize))
    }

    /// The key of `c`, a string of R in an encoding other than ASCII and
    /// UTF-8: the address of the `CHARSXP` of its text marked as UTF-8, made
    /// and kept where the scope has none. `None` for a string whose bytes are
    /// no text, which a join then reads by its text.
    pub(crate) fn key(&mut self, c: SEXP) -> Option<usize> {
        if let Some(&k) = self.of.get(&(c as usize)) {
            return Some(k);
        }
        let text = crate::utf8::text(c).ok()?;
        let len = i32::try_from(text.len()).ok()?;
        // The vector that will hold the string is allocated first, so that no
        // allocation falls between the string's creation and its store.
        if self.kept.is_empty() || self.fill == CHUNK {
            let v = unsafe { Rf_allocVector(SEXPTYPE::STRSXP, CHUNK as R_xlen_t) };
            unsafe { R_PreserveObject(v) };
            self.kept.push(v);
            self.fill = 0;
        }
        let made = unsafe { Rf_mkCharLenCE(text.as_ptr().cast(), len, cetype_t::CE_UTF8) };
        let last = *self.kept.last()?;
        unsafe { SET_STRING_ELT(last, self.fill as R_xlen_t, made) };
        self.fill += 1;
        let k = made as usize;
        self.of.insert(c as usize, k);
        Some(k)
    }
}

impl Drop for Keys {
    fn drop(&mut self) {
        for &v in &self.kept {
            unsafe { R_ReleaseObject(v) };
        }
    }
}

thread_local! {
    /// The keys of the open scope, on R's thread.
    static OPEN: RefCell<Option<Keys>> = const { RefCell::new(None) };
}

/// The scope of one join: its keys live until the scope is dropped.
pub(crate) struct Scope(());

/// Opens the scope of a join, in place of any scope that an earlier call left
/// open.
pub(crate) fn scope() -> Scope {
    let earlier = OPEN.with(|o| o.replace(Some(Keys::default())));
    drop(earlier);
    Scope(())
}

impl Drop for Scope {
    fn drop(&mut self) {
        let keys = OPEN.with(|o| o.take());
        drop(keys);
    }
}

/// `f` of the keys of the open scope, `None` outside a scope, borrowed once
/// for the strings of a block.
pub(crate) fn with<T>(f: impl FnOnce(Option<&mut Keys>) -> T) -> T {
    OPEN.with(|o| f(o.borrow_mut().as_mut()))
}
