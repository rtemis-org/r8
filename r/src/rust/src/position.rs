//! The objects that name a dispatched position, as R observes them, to the
//! specifications of the core's builders (`rtemis_r8::ir::build::position()`),
//! and the class that `host_class()` names.
//! spec: R8/class-system#host-classes

use extendr_api::prelude::*;
use extendr_ffi::SEXP;
use rtemis_r8::diagnostic::dispatch::position_text;
use rtemis_r8::ir::build::{
    HostClassSpec, PositionSpec, S7Class, checked_host_class, positions, s7_host_class,
};
use rtemis_r8::ir::{BaseShape, ClassSystem, FieldType};

use crate::builders::{Raised, refused_call};
use crate::reader::{entries, is_true, member, names_of, one_string, type_object_name};
use crate::rview::{inherits, is_null};

/// The classes of the objects that S7 declares types with: a class, a union,
/// a base class, and an S3 class.
const S7_KINDS: [&str; 4] = ["S7_class", "S7_union", "S7_base_class", "S7_S3_class"];

/// `field type -> shape`: the shape of `type_matrix()` or `type_array()`
/// without an element type and without an extent, which names a matrix or an
/// array of any element at a dispatched position and is no field type of the
/// IR; `None` for another object.
pub(crate) fn any_element(x: SEXP) -> Option<BaseShape> {
    let states = |key: &str| !is_null(member(x, key));
    match one_string(member(x, "kind"))?.as_str() {
        "matrix" if !["element", "nrow", "ncol"].into_iter().any(states) => Some(BaseShape::Matrix),
        "array" if !["element", "dim"].into_iter().any(states) => Some(BaseShape::Array),
        _ => None,
    }
}

/// `object of S7 -> S7Class`: the name and the package that an object of one
/// of [`S7_KINDS`] states in its attributes, read without a call of S7; `None`
/// for one that is no class of `S7::new_class()`.
fn s7_class(x: SEXP) -> Option<S7Class> {
    let of = |name: &str| unsafe { Robj::from_sexp(x) }.get_attrib(name);
    let text = |a: Robj| one_string(unsafe { a.get() });
    if !inherits(x, "S7_class") {
        return None;
    }
    Some(S7Class {
        name: of("name").and_then(text).filter(|n| !n.is_empty())?,
        package: of("package").map_or_else(|| Some(String::new()), text),
    })
}

/// Whether `x` is an object that S7 declares types with ([`S7_KINDS`]).
pub(crate) fn is_s7(x: SEXP) -> bool {
    S7_KINDS.into_iter().any(|c| inherits(x, c))
}

/// `observation -> PositionSpec`: the object that names a dispatched position,
/// as `observed_position()` gives it: `s4`, the facts of the class object of
/// an S4 class, or `object`, another object as given.
/// spec: R8/class-system#host-classes
pub(crate) fn position_spec(observed: SEXP) -> PositionSpec {
    let s4 = member(observed, "s4");
    if !is_null(s4) {
        let text = |key: &str| one_string(member(s4, key)).unwrap_or_default();
        return PositionSpec::S4 {
            class: text("class"),
            package: text("package"),
            old_class: is_true(member(s4, "old_class")),
        };
    }
    let x = member(observed, "object");
    if is_null(x) {
        PositionSpec::Null
    } else if inherits(x, "r8_type") {
        type_object_name(x).map_or(PositionSpec::Other, PositionSpec::Type)
    } else if inherits(x, "r8_field_type") {
        any_element(x).map_or_else(
            || crate::fieldtype::field_type(x).map_or(PositionSpec::Other, PositionSpec::FieldType),
            PositionSpec::Shape,
        )
    } else if is_s7(x) {
        PositionSpec::S7(s7_class(x))
    } else {
        one_string(x).map_or(PositionSpec::Other, PositionSpec::Text)
    }
}

/// The host class that a call of `host_class()` names
/// (`rtemis_r8::ir::build::checked_host_class()`).
/// spec: R8/class-system#host-classes
///
/// @param class The class, as given: a string, or an S7 class object, which
///   states its own package and system.
/// @param package The package, as given.
/// @param system Optional Character: The class system, where the call states
///   one.
/// @return List: The members of an `r8_host_class`; or the `r8_refused` list
///   of the refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_checked_host_class(class: Robj, package: Robj, system: Robj) -> Robj {
    let (class, package, system) = unsafe { (class.get(), package.get(), system.get()) };
    let checked = if is_s7(class) {
        s7_host_class(s7_class(class).as_ref())
    } else {
        checked_host_class(&HostClassSpec {
            class: one_string(class),
            package: one_string(package),
            system: one_string(system).and_then(|s| ClassSystem::from_name(&s)),
        })
    };
    match checked {
        Ok(FieldType::HostClass {
            host,
            package,
            class,
            system,
        }) => list!(
            kind = "host_class",
            host = &*host,
            package = &*package,
            class = &*class,
            system = system.name()
        )
        .into(),
        // `checked_host_class()` gives a host class alone.
        Ok(_) => unreachable!(),
        Err(e) => {
            let given: Robj = unsafe {
                list!(
                    class = Robj::from_sexp(class),
                    package = Robj::from_sexp(package)
                )
                .into()
            };
            refused_call("", &[e], &Raised::new(), &[unsafe { given.get() }])
        }
    }
}

/// The dispatched positions that the types of an impl name
/// (`rtemis_r8::ir::build::positions()`).
/// spec: R8/class-system#multiple-dispatch
///
/// @param types List: The types, each as `observed_position()` gives it, with
///   a name or without one.
/// @param dispatch Character: The dispatched argument names.
/// @param label Character: The generic or trait, for messages.
/// @return List: `key`, the key of each position, and `ir`, the IR of each; or
///   the `r8_refused` list of the refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_positions(types: Robj, dispatch: Robj, label: &str) -> extendr_api::Result<Robj> {
    let types: Vec<_> = entries(unsafe { types.get() })
        .into_iter()
        .map(|(name, x)| ((!name.is_empty()).then_some(name), position_spec(x)))
        .collect();
    let named = match positions(&types, &names_of(unsafe { dispatch.get() }), label) {
        Ok(named) => named,
        Err(e) => return Ok(refused_call("", &[e], &Raised::new(), &[])),
    };
    let key: Vec<String> = named.iter().map(position_text).collect();
    let ir = named.iter().map(crate::declare::position_ir);
    let ir = ir.collect::<extendr_api::Result<Vec<Robj>>>()?;
    Ok(list!(key = key, ir = List::from_values(ir)).into())
}

extendr_module! {
    mod position;
    fn r8_checked_host_class;
    fn r8_positions;
}
