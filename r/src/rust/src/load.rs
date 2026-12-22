//! The loads of packages that `r8register()` has begun and not ended.
//!
//! A load replaces the package's declarations, impl functions, codecs,
//! function bodies, and module in place, so that each step reads what the
//! steps before it registered. The registry saves its documents
//! ([`rtemis_r8::registry`]), and the load holds what the package had
//! registered of its compiled code, moved out where the load first replaces
//! it; the first load of a package moves nothing. A failure puts both back,
//! and a success drops them. The code of the earlier entries stays mapped after
//! R unloads the package's library, to which R8's routine `exports` adds a
//! reference (`r8_package_exports()` in `view.c`), as `rtemis-r8-api` does.
//!
//! Loads nest: a package that a load loads registers itself, and ends its own
//! load. When the outer load fails, the registry returns to the state before
//! both, so the outer load lists the packages that ended within it, which
//! `r8register()` registers again.
//! spec: R8/class-system#packages

use std::cell::RefCell;

use extendr_api::prelude::*;
use rtemis_r8::ir::{ImplDef, ImplKey};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::registry::SaveToken;

use crate::declare::registry;
use crate::exports::{Bodies, Entries};
use crate::pins::Module;

/// A load of `package`: what the package had registered before it, each
/// `None` until the load replaces it.
pub(crate) struct Load {
    token: u64,
    package: String,
    pub(crate) entries: Option<Entries>,
    pub(crate) bodies: Option<Bodies>,
    pub(crate) module: Option<Option<(usize, Module)>>,
    /// The packages whose loads ended within this one, in their order.
    ended: Vec<String>,
}

thread_local! {
    // R loads packages on its main thread; the innermost load is the last.
    static LOADS: RefCell<Vec<Load>> = const { RefCell::new(Vec::new()) };
}

/// Holds `earlier`, which `package` had registered, in the member `slot` of
/// the innermost load of `package`. Drops it outside a load, and where the
/// member holds what the load replaced first.
pub(crate) fn keep<T>(package: &str, slot: impl FnOnce(&mut Load) -> &mut Option<T>, earlier: T) {
    LOADS.with(|l| {
        if let Some(load) = (l.borrow_mut().iter_mut().rev()).find(|l| l.package == package) {
            slot(load).get_or_insert(earlier);
        }
    });
}

/// Begins a load of `package`: saves the registry, withdraws the package's
/// declarations from it, and holds what the load replaces of the package's
/// compiled code.
///
/// @param package Character: The package.
/// @return List: `token`, the load's, for `r8_load_fail()` or `r8_load_end()`;
///   and `impls`, a list of `trait_name` and `key`, the text of its key, of
///   each impl withdrawn.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_load_begin(package: crate::utf8::Utf8) -> List {
    let token = registry().save().0;
    LOADS.with(|l| {
        l.borrow_mut().push(Load {
            token,
            package: package.to_string(),
            entries: None,
            bodies: None,
            module: None,
            ended: Vec::new(),
        });
    });
    let impls = registry().withdraw(&package);
    crate::construct::record_dispatch_change();
    list!(token = token as f64, impls = keys_of(&impls))
}

/// The impls `impls` as R's tables hold them: `trait_name`, and `key`, the text
/// of each one's key.
fn keys_of(impls: &[ImplDef]) -> List {
    list!(
        trait_name = (impls.iter().map(|i| i.r#trait.to_string())).collect::<Vec<_>>(),
        key = (impls.iter().map(|i| ImplKey::from(i).text())).collect::<Vec<_>>()
    )
}

/// Takes the traits, the functions, and the impls of a package out of the
/// registry, for the evaluation of its code in a new namespace
/// (`Registry::set_aside()`).
///
/// @param package Character: The package.
/// @return List: `trait_name` and `key`, the text of its key, of each impl
///   taken.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_load_aside(package: crate::utf8::Utf8) -> List {
    let impls = registry().set_aside(&package);
    crate::construct::record_dispatch_change();
    keys_of(&impls)
}

/// Puts back the types, the traits, and the functions that the package had
/// before the innermost load and its new version lacks
/// (`Registry::reinstate()`).
///
/// @param package Character: The package.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_load_reinstate(package: crate::utf8::Utf8) {
    registry().reinstate(&package);
    crate::construct::record_dispatch_change();
}

/// The load `token`, the innermost, removed from the loads.
fn pop(token: f64) -> Option<Load> {
    LOADS.with(|l| {
        let mut l = l.borrow_mut();
        l.pop_if(|load| load.token == token as u64)
    })
}

/// Ends the load `token`, the innermost, which failed: restores the registry
/// and puts back what the load replaced of the package's compiled code.
///
/// @param token Double: The token of `r8_load_begin()`.
/// @return Character: The packages whose loads ended within this one, in
///   order, whose registrations the registry holds no more; or the refusal of
///   `r8_registry_restore()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_load_fail(token: f64) -> Robj {
    if let Err(e) = registry().restore(SaveToken(token as u64)) {
        return crate::table::refusal(&e.record(&RSyntax));
    }
    let Some(load) = pop(token) else {
        return Vec::<String>::new().into();
    };
    if let Some(entries) = load.entries {
        crate::exports::put_back_entries(&load.package, entries);
    }
    if let Some(bodies) = load.bodies {
        crate::exports::put_back_bodies(&load.package, bodies);
    }
    if let Some(module) = load.module {
        crate::pins::take(&load.package);
        if let Some(module) = module {
            crate::pins::put_back(module);
        }
    }
    // The declarations, the codecs, and the modules changed together.
    crate::construct::record_dispatch_change();
    load.ended.into()
}

/// Ends the load `token`, the innermost, which succeeded. A load of another
/// package around it lists the package, and a load of the same package takes
/// what this one replaced, unless it holds what it replaced itself.
///
/// @param token Double: The token of `r8_load_begin()`.
/// @return Logical: Whether no load of the package remains, so that nothing
///   can put back its earlier functions; or the refusal of
///   `r8_registry_release()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_load_end(token: f64) -> Robj {
    if let Err(e) = registry().release(SaveToken(token as u64)) {
        return crate::table::refusal(&e.record(&RSyntax));
    }
    let Some(load) = pop(token) else {
        return true.into();
    };
    LOADS
        .with(|l| {
            let mut l = l.borrow_mut();
            let Some(outer) = l.last_mut() else {
                return true;
            };
            for p in load.ended.into_iter().chain([load.package.clone()]) {
                outer.ended.retain(|e| *e != p);
                if p != outer.package {
                    outer.ended.push(p);
                }
            }
            let Some(same) = l.iter_mut().rev().find(|o| o.package == load.package) else {
                return true;
            };
            same.entries = same.entries.take().or(load.entries);
            same.bodies = same.bodies.take().or(load.bodies);
            same.module = same.module.take().or(load.module);
            false
        })
        .into()
}

extendr_module! {
    mod load;
    fn r8_load_begin;
    fn r8_load_aside;
    fn r8_load_reinstate;
    fn r8_load_fail;
    fn r8_load_end;
}
