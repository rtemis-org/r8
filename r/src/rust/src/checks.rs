//! The binding's entry to the core's validator. In a build with the feature
//! `unchecked`, which the table benchmark's install script alone sets
//! (`R8_UNCHECKED`), every check of values reports no problem and no change, so that a
//! comparison with the checked build gives the time that the checks take; such
//! a build reads only data that is valid for its types. Every other build runs
//! `rtemis_r8::validate` as it is.
use rtemis_r8::access::Access;
use rtemis_r8::ir::FieldType;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::validate::{Checked, Options, RuleCache, ValueError};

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

/// [`rtemis_r8::validate::check_access`], or no problem and no change in a
/// build without checks.
pub(crate) fn check_access<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
    options: Options,
) -> Checked {
    if cfg!(feature = "unchecked") {
        return Checked::default();
    }
    rtemis_r8::validate::check_access(value, ty, lookup, cache, options)
}

/// [`rtemis_r8::validate::check_construction`], or no problem and no change
/// in a build without checks.
pub(crate) fn check_construction<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    given: &[bool],
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
    options: Options,
) -> Checked {
    if cfg!(feature = "unchecked") {
        return Checked::default();
    }
    rtemis_r8::validate::check_construction(value, ty, given, lookup, cache, options)
}

/// [`rtemis_r8::validate::check_change`], or no problem and no change in a
/// build without checks.
pub(crate) fn check_change<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    changed: &[bool],
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
    options: Options,
) -> Checked {
    if cfg!(feature = "unchecked") {
        return Checked::default();
    }
    rtemis_r8::validate::check_change(value, ty, changed, lookup, cache, options)
}

/// [`rtemis_r8::validate::check_field_access`], or no problem and no change
/// in a build without checks.
pub(crate) fn check_field_access<'a, A: Access<'a>>(
    value: A,
    ty: &FieldType,
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
    options: Options,
) -> Checked {
    if cfg!(feature = "unchecked") {
        return Checked::default();
    }
    rtemis_r8::validate::check_field_access(value, ty, lookup, cache, options)
}

/// [`rtemis_r8::validate::check_table_access`], or no problem and no change
/// in a build without checks.
pub(crate) fn check_table_access<'a, A: Access<'a>, C: rtemis_r8::ir::Column>(
    value: A,
    columns: &[C],
    open: bool,
    rules: &[rtemis_r8::ir::RuleDef],
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
    options: Options,
) -> Checked {
    if cfg!(feature = "unchecked") {
        return Checked::default();
    }
    rtemis_r8::validate::check_table_access(value, columns, open, rules, lookup, cache, options)
}

/// [`rtemis_r8::validate::check_own_rules`], or no problem in a build without
/// checks.
pub(crate) fn check_own_rules<'a, A: Access<'a>, C: rtemis_r8::ir::Column>(
    table: A,
    columns: &[C],
    rules: &[rtemis_r8::ir::RuleDef],
    own: &[rtemis_r8::ir::RuleDef],
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
) -> Vec<ValueError> {
    if cfg!(feature = "unchecked") {
        return Vec::new();
    }
    rtemis_r8::validate::check_own_rules(table, columns, rules, own, lookup, cache)
}
