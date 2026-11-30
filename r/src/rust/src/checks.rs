//! The binding's entry to the core's validator. In a build with the feature
//! `unchecked`, which the table benchmark's install script alone sets
//! (`R8_UNCHECKED`), every check of values reports no problem, so that a
//! comparison with the checked build gives the time that the checks take; such
//! a build reads only data that is valid for its types. Every other build runs
//! `rtemis_r8::validate` as it is.
use rtemis_r8::access::Access;
use rtemis_r8::ir::FieldType;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::validate::{RuleCache, ValueError};

/// [`rtemis_r8::validate::validate_access`], or no problem in a build without
/// checks.
pub(crate) fn validate_access<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
) -> Vec<ValueError> {
    if cfg!(feature = "unchecked") {
        return Vec::new();
    }
    rtemis_r8::validate::validate_access(value, ty, lookup, cache)
}

/// [`rtemis_r8::validate::validate_field_access`], or no problem in a build
/// without checks.
pub(crate) fn validate_field_access<'a, A: Access<'a>>(
    value: A,
    ty: &FieldType,
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
) -> Vec<ValueError> {
    if cfg!(feature = "unchecked") {
        return Vec::new();
    }
    rtemis_r8::validate::validate_field_access(value, ty, lookup, cache)
}
