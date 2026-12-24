//! `extends`: the lowering of a child struct onto its parent, and the check
//! that a lowered child agrees with the parent a lookup holds.
//!
//! A child's declaration lists the fields and rules it adds. [`extend`]
//! flattens the parent's fields and rules in front of them, each marked
//! with `inherited_from`, the ancestor that declared it, and applies the
//! child's changes to inherited fields: a default, the removal of an
//! `option()` field's default, `sensitive`, and a description.
//! [`check_extends`] checks a lowered child against the parent:
//! the inherited members equal the parent's, up to those changes.
//! spec: R8/class-system#inheritance

use super::check::DeclError;
use super::decl::{FieldDef, RuleDef, StructDef, VariantKind};
use super::decl_error::{DeclErrorKind as K, DefaultsOf, OrderCause};
use super::document::TypeDef;
use super::literal::Literal;
use super::types::FieldType;
use crate::diagnostic::messages::declaration::TypeStaleDeclaration;
use crate::name::{Name, QualifiedName};
use crate::resolution::StaleType;
use crate::rules::TypeLookup;

/// A child's change to a field it inherits.
#[derive(Debug, Clone, PartialEq)]
pub struct InheritedChange {
    /// The inherited field.
    pub name: Name,
    /// The child's default: `Some(Some(d))` replaces the inherited one, and
    /// `Some(None)`, or the null of the option, removes it from an
    /// `option()` field.
    pub default: Option<Option<Box<Literal>>>,
    /// The child marks the field sensitive.
    pub sensitive: bool,
    /// The child's description, which replaces the inherited one.
    pub description: Option<Box<str>>,
}

/// The registered struct that `extends` names, `parent`, in `lookup`, with
/// its qualified name: the parent onto which [`extend`] lowers a child. A
/// name that is no qualified name and a name that `lookup` does not hold
/// are `extends_unknown`, an enum or a table is `extends_not_struct`, and a
/// struct that `lookup` holds as stale, whose child would be stale as well, is
/// `type_stale_declaration`, each at `/extends`.
/// spec: R8/class-system#inheritance
pub fn find_parent<'a>(
    parent: &str,
    lookup: &'a dyn TypeLookup,
) -> Result<(QualifiedName, &'a StructDef), DeclError> {
    let refusal = |kind| DeclError::of_kind("/extends", kind);
    let name =
        QualifiedName::parse(parent).map_err(|error| refusal(K::ExtendsUnreadable { error }))?;
    match lookup.find(&name) {
        Some(TypeDef::Struct(_)) if lookup.is_stale(&name) => {
            let (type_name, parent, through) = StaleType::of(&name, lookup).names();
            let through = Some(through);
            Err(refusal(K::Argument {
                refusal: TypeStaleDeclaration {
                    type_name,
                    parent,
                    through,
                }
                .into(),
                received: None,
            }))
        }
        Some(TypeDef::Struct(p)) => Ok((name, p)),
        Some(other) => Err(refusal(K::ExtendsNotStruct {
            parent: name.to_string(),
            table: matches!(other, TypeDef::Table(_)),
        })),
        None => Err(refusal(K::ExtendsUnknown {
            parent: name.to_string(),
            name: None,
        })),
    }
}

/// Lowers `child` onto its parent `parent`, named `parent_name`: the
/// parent's fields and rules, marked with their declaring ancestor, precede
/// the child's own, `changes` apply to the inherited fields, and `extends`
/// names the parent. `child` holds the fields and rules it adds; each error
/// is located in the child's declaration before the lowering, and `child`
/// is unchanged when there is one.
pub fn extend(
    child: &mut StructDef,
    parent_name: &QualifiedName,
    parent: &StructDef,
    changes: &[InheritedChange],
) -> Result<(), Vec<DeclError>> {
    let mut errors = Vec::new();
    let mut report = |path: String, kind: K| errors.push(DeclError::of_kind(path, kind));
    let parent_text = || parent_name.to_string();
    for (i, f) in child.fields.iter().enumerate() {
        if parent.fields.iter().any(|p| p.name == f.name) {
            report(
                format!("/fields/{i}/name"),
                K::FieldInherited {
                    field: f.name.to_string(),
                    parent: parent_text(),
                },
            );
        }
        if f.inherited_from.is_some() {
            report(
                format!("/fields/{i}/inherited_from"),
                K::ExtendsOrder(OrderCause::ChildField {
                    field: f.name.to_string(),
                }),
            );
        }
    }
    for (i, r) in child.rules.iter().enumerate() {
        if let Some(id) = &r.id
            && parent.rules.iter().any(|p| p.id.as_ref() == Some(id))
        {
            report(
                format!("/rules/{i}/id"),
                K::RuleInherited {
                    id: id.to_string(),
                    parent: parent_text(),
                },
            );
        }
        if r.inherited_from.is_some() {
            report(
                format!("/rules/{i}/inherited_from"),
                K::ExtendsOrder(OrderCause::ChildRule { index: i }),
            );
        }
    }
    for (i, c) in changes.iter().enumerate() {
        match parent.fields.iter().find(|p| p.name == c.name) {
            None => report(
                format!("/defaults/{i}"),
                K::InheritedUnknown {
                    field: c.name.to_string(),
                    parent: parent_text(),
                    fields: parent.fields.iter().map(|p| p.name.to_string()).collect(),
                },
            ),
            Some(p) if matches!(c.default, Some(None)) && required_without_default(p) => report(
                format!("/defaults/{i}"),
                K::DefaultRemoved {
                    field: c.name.to_string(),
                    missing: is_scalar_option(&p.ty),
                },
            ),
            Some(_) => {}
        }
        if changes[..i].iter().any(|o| o.name == c.name) {
            report(
                format!("/defaults/{i}"),
                K::DefaultNamedTwice {
                    field: c.name.to_string(),
                },
            );
        }
    }
    if !errors.is_empty() {
        return Err(errors);
    }
    let mut fields: Vec<FieldDef> = parent
        .fields
        .iter()
        .map(|p| inherited_field(p, parent_name))
        .collect();
    for c in changes {
        let f = fields
            .iter_mut()
            .find(|f| f.name == c.name)
            .expect("checked above");
        if let Some(d) = &c.default {
            f.default = super::decl::field_default(d.clone(), &f.ty);
        }
        f.sensitive |= c.sensitive;
        if let Some(d) = &c.description {
            f.description = d.clone();
        }
    }
    fields.append(&mut child.fields);
    let mut rules: Vec<RuleDef> = parent
        .rules
        .iter()
        .map(|r| inherited_rule(r, parent_name))
        .collect();
    rules.append(&mut child.rules);
    child.fields = fields;
    child.rules = rules;
    child.extends = Some(parent_name.clone());
    Ok(())
}

/// The parent's field `p` as a child holds it: marked with the ancestor
/// that declared it.
fn inherited_field(p: &FieldDef, parent_name: &QualifiedName) -> FieldDef {
    let mut f = p.clone();
    f.inherited_from
        .get_or_insert_with(|| Box::new(parent_name.clone()));
    f
}

/// The parent's rule `p` as a child holds it.
fn inherited_rule(p: &RuleDef, parent_name: &QualifiedName) -> RuleDef {
    let mut r = p.clone();
    r.inherited_from
        .get_or_insert_with(|| Box::new(parent_name.clone()));
    r
}

/// Whether the child's inherited field `c` agrees with the parent's field
/// `p`: equal up to the default, a `sensitive` that only tightens, and the
/// description.
fn field_agrees(c: &FieldDef, p: &FieldDef, parent_name: &QualifiedName) -> bool {
    let mut expected = inherited_field(p, parent_name);
    expected.default = c.default.clone();
    expected.description = c.description.clone();
    expected.sensitive = c.sensitive;
    c == &expected && (c.sensitive || !p.sensitive) && (!c.is_required() || p.is_required())
}

/// Whether the parent's field `p` without its default is one that a value
/// states, so that a child removes no default of it.
fn required_without_default(p: &FieldDef) -> bool {
    FieldDef {
        default: None,
        ..p.clone()
    }
    .is_required()
}

/// Whether `ty` is an option of a scalar type, whose missing value is `NA`.
fn is_scalar_option(ty: &super::types::FieldType) -> bool {
    matches!(ty, super::types::FieldType::Option { inner } if inner.is_scalar())
}

/// The order of inherited members within one declaration, which needs no
/// lookup: the fields and rules marked `inherited_from` precede the others,
/// and a struct without `extends` has none.
pub(super) fn check_order(s: &StructDef, path: &str) -> Vec<DeclError> {
    let mut out = Vec::new();
    let fields = s.fields.iter().map(|f| f.inherited_from.is_some());
    let rules = s.rules.iter().map(|r| r.inherited_from.is_some());
    order_of(s, "fields", fields, path, &mut out);
    order_of(s, "rules", rules, path, &mut out);
    out
}

/// Reports each member marked inherited, of the `marks` of the members
/// `what` of `s`, that follows one of the struct's own, or any marked member
/// of a struct without `extends`.
fn order_of(
    s: &StructDef,
    what: &'static str,
    marks: impl Iterator<Item = bool>,
    path: &str,
    out: &mut Vec<DeclError>,
) {
    let mut own_seen = s.extends.is_none();
    for (i, marked) in marks.enumerate() {
        if !marked {
            own_seen = true;
            continue;
        }
        if own_seen {
            let name = s.name.to_string();
            let cause = if s.extends.is_none() {
                OrderCause::NoParent { name, what }
            } else {
                OrderCause::AfterOwn { name, what }
            };
            out.push(DeclError::of_kind(
                format!("{path}/{what}/{i}/inherited_from"),
                K::ExtendsOrder(cause),
            ));
        }
    }
}

/// The problems of the struct `s`, named `name` and declared at `path`,
/// that need its parent: the parent is a struct the lookup holds, the chain
/// of parents does not return to `s`, and the inherited fields and rules
/// agree with the parent's. With `stale`, as at a package's load, a
/// disagreement is `extends_stale`, a child built against another version of
/// its parent; otherwise it is `extends_field_changed` or
/// `extends_rule_changed`.
pub fn check_extends(
    s: &StructDef,
    name: &QualifiedName,
    path: &str,
    lookup: &dyn TypeLookup,
    stale: bool,
) -> Vec<DeclError> {
    let Some(parent_name) = &s.extends else {
        return Vec::new();
    };
    let mut out = Vec::new();
    let mut report = |at: String, kind: K| out.push(DeclError::of_kind(at, kind));
    let child = name.to_string();
    let parent_text = parent_name.to_string();
    let at = format!("{path}/extends");
    let parent = match lookup.find(parent_name) {
        Some(TypeDef::Struct(p)) => p,
        Some(other) => {
            let table = matches!(other, TypeDef::Table(_));
            report(
                at,
                K::ExtendsNotStruct {
                    parent: parent_text,
                    table,
                },
            );
            return out;
        }
        None => {
            report(
                at,
                K::ExtendsUnknown {
                    parent: parent_text,
                    name: Some(child),
                },
            );
            return out;
        }
    };
    if lookup.is_subtype(parent_name, name) {
        report(
            at,
            K::ExtendsCycle {
                name: child,
                parent: parent_text,
            },
        );
        return out;
    }
    let names = || (child.clone(), parent_text.clone());
    let inherited = s
        .fields
        .iter()
        .take_while(|f| f.inherited_from.is_some())
        .count();
    let fields_agree = inherited == parent.fields.len()
        && s.fields[..inherited]
            .iter()
            .zip(&parent.fields)
            .all(|(c, p)| field_agrees(c, p, parent_name));
    if !fields_agree {
        let (name, parent_text) = names();
        if stale {
            report(
                format!("{path}/fields"),
                K::ExtendsStale {
                    name,
                    parent: parent_text,
                },
            );
        } else {
            let at = s.fields[..inherited]
                .iter()
                .zip(&parent.fields)
                .position(|(c, p)| !field_agrees(c, p, parent_name))
                .unwrap_or(inherited.min(parent.fields.len()));
            report(
                format!("{path}/fields/{at}"),
                K::ExtendsFieldChanged {
                    name,
                    parent: parent_text,
                },
            );
        }
    }
    let inherited = s
        .rules
        .iter()
        .take_while(|r| r.inherited_from.is_some())
        .count();
    let rules_agree = inherited == parent.rules.len()
        && s.rules[..inherited]
            .iter()
            .zip(&parent.rules)
            .all(|(c, p)| c == &inherited_rule(p, parent_name));
    if !rules_agree {
        let (name, parent_text) = names();
        let kind = if stale {
            K::ExtendsStale {
                name,
                parent: parent_text,
            }
        } else {
            K::ExtendsRuleChanged {
                name,
                parent: parent_text,
            }
        };
        report(format!("{path}/rules"), kind);
    }
    out
}

/// A field whose default applies: its type, its index among the fields of the
/// struct or the variant, and the variant of an enum.
type Applied = (QualifiedName, Option<Name>, usize);

/// The fields of the struct or of the variant `variant` of an enum.
fn fields_of<'a>(
    q: &QualifiedName,
    variant: Option<&str>,
    lookup: &'a dyn TypeLookup,
) -> &'a [FieldDef] {
    // A column has no default.
    (lookup.find(q))
        .and_then(|def| def.fields(variant, lookup))
        .unwrap_or_default()
}

/// The fields that `t`, a value of `ft`, leaves to their defaults.
fn collect_defaults(l: &Literal, ft: &FieldType, lookup: &dyn TypeLookup, out: &mut Vec<Applied>) {
    if matches!(l, Literal::Null) {
        return;
    }
    let named = |q: &QualifiedName, l: &Literal, out: &mut Vec<Applied>| {
        let (variant, members) = match (lookup.find(q), l) {
            (Some(TypeDef::Enum(_)), Literal::Variant { name, value }) => {
                (Name::new(&**name).ok(), value.members())
            }
            (Some(TypeDef::Enum(_)), _) => return,
            (_, Literal::Record(m)) => (None, &m[..]),
            _ => return,
        };
        let fields = fields_of(q, variant.as_ref().map(Name::as_str), lookup);
        for (i, f) in fields.iter().enumerate() {
            match members.iter().find(|(k, _)| **k == *f.name.as_str()) {
                Some((_, x)) if !matches!(x, Literal::Null) => {
                    collect_defaults(x, &f.ty, lookup, out)
                }
                _ if f.default.is_some() => out.push((q.clone(), variant.clone(), i)),
                _ => {}
            }
        }
    };
    match (ft, l) {
        (FieldType::Option { inner, .. }, _) => collect_defaults(l, inner, lookup, out),
        (FieldType::Vec { element, .. }, Literal::List(items)) => items
            .iter()
            .for_each(|x| collect_defaults(x, element, lookup, out)),
        (
            FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. },
            Literal::Map(m),
        ) => m
            .iter()
            .for_each(|(_, x)| collect_defaults(x, value, lookup, out)),
        (FieldType::Named { name }, _) => named(name, l, out),
        (FieldType::Dyn { .. } | FieldType::Subtype { .. }, Literal::Concrete { ty, value }) => {
            named(ty, value, out)
        }
        _ => {}
    }
}

/// The problems of the defaults of the type `name`, declared at `path`, that hold
/// themselves: a default that holds a value whose absent field has a default that
/// leads back to it has no end.
pub fn check_default_cycles(
    name: &QualifiedName,
    path: &str,
    lookup: &dyn TypeLookup,
) -> Vec<DeclError> {
    let starts: Vec<(Option<Name>, usize, String)> = match lookup.find(name) {
        Some(TypeDef::Struct(s)) => (0..s.fields.len())
            .map(|i| (None, i, format!("{path}/fields/{i}/default")))
            .collect(),
        Some(TypeDef::Enum(e)) => e
            .variants
            .iter()
            .enumerate()
            .flat_map(|(k, v)| {
                let n = match &v.kind {
                    VariantKind::Struct { fields, .. } => fields.len(),
                    _ => 0,
                };
                (0..n).map(move |i| (v.name.clone(), k, i))
            })
            .map(|(v, k, i)| {
                let at = format!("{path}/variants/{k}/fields/{i}/default");
                (Some(v), i, at)
            })
            .collect(),
        Some(TypeDef::Table(_)) | None => Vec::new(),
    };
    let mut out = Vec::new();
    for (variant, i, at) in starts {
        let start: Applied = (name.clone(), variant, i);
        let mut seen: Vec<Applied> = Vec::new();
        let mut next = vec![start.clone()];
        while let Some((q, v, k)) = next.pop() {
            let Some(f) = fields_of(&q, v.as_ref().map(Name::as_str), lookup).get(k) else {
                continue;
            };
            let Some(d) = f.default.as_deref() else {
                continue;
            };
            let mut found = Vec::new();
            collect_defaults(d, &f.ty, lookup, &mut found);
            if found.contains(&start) {
                out.push(DeclError::of_kind(
                    at.clone(),
                    K::DefaultRecursive {
                        field: start_name(&start, lookup),
                        name: name.to_string(),
                    },
                ));
                break;
            }
            for a in found {
                if !seen.contains(&a) {
                    seen.push(a.clone());
                    next.push(a);
                }
            }
        }
    }
    out
}

/// The name of the field of `a`.
fn start_name(a: &Applied, lookup: &dyn TypeLookup) -> String {
    fields_of(&a.0, a.1.as_ref().map(Name::as_str), lookup)
        .get(a.2)
        .map(|f| f.name.to_string())
        .unwrap_or_default()
}

/// The problems of the struct `s`, named `name` and declared at `path`: each
/// rule that reads no required field and that the record of the defaults
/// of `s`'s fields, filled at every depth (`Literal::defaults_of()`),
/// violates, or over which its evaluation fails, so that every
/// construction that leaves those fields to their defaults fails
/// (`default_violates_rule`, at `{path}/rules/{i}`). A rule that reads a
/// required field is checked at each construction alone. A rule whose
/// fields hold no value in the defaults, such as a computed field before
/// resolution, holds, as it holds at a construction.
/// spec: R8/class-system#declaration-checks
pub fn check_defaults(
    s: &StructDef,
    name: &QualifiedName,
    path: &str,
    lookup: &dyn TypeLookup,
) -> Vec<DeclError> {
    if s.rules.is_empty() {
        return Vec::new();
    }
    let defaults = Literal::defaults_of(&s.fields, lookup);
    let required: Vec<&str> = s
        .fields
        .iter()
        .filter(|f| f.is_required())
        .map(|f| f.name.as_str())
        .collect();
    let view = super::LiteralRef::new(&defaults);
    rules_over_defaults(&s.rules, &s.fields, view, &required, lookup)
        .into_iter()
        .map(|v| {
            DeclError::of_kind(
                format!("{path}/rules/{}", v.index),
                K::DefaultViolatesRule {
                    violation: Box::new(v),
                    of: DefaultsOf::Struct {
                        name: name.to_string(),
                        constructor: s.name.to_string(),
                        required: !required.is_empty(),
                    },
                },
            )
        })
        .collect()
}

/// A rule that a declaration's defaults violate, or over which its evaluation
/// fails, found by [`rules_over_defaults`].
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct DefaultViolation {
    /// The rule's position among the declaration's rules.
    pub index: usize,
    /// The rule's ID, or else `None`.
    pub id: Option<String>,
    /// The rule's description, where it has one.
    pub description: Option<String>,
    /// The fields or parameters that the rule reads, in declared order.
    pub read: Vec<String>,
    /// Each default that the rule read: its place, its value, and whether its
    /// type is one value that may be missing, whose null is a missing value.
    pub values: Vec<(Vec<crate::problem::Segment>, crate::rules::Shown, bool)>,
    /// The error of an evaluation that fails.
    pub failed: Option<Box<crate::rules::EvalError>>,
}

impl DefaultViolation {
    /// `syntax -> text`: the violation as the start of a sentence: "the
    /// defaults violate rule 1 at n = 0" in R, with the rule's ID for its
    /// position and its description in parentheses, where it has them; or,
    /// where the evaluation fails, "rule 1 does not evaluate over the defaults
    /// at n = 0, since division by zero".
    pub fn text(&self, s: &dyn crate::problem::Syntax) -> String {
        use crate::problem::{Notation, Position};
        use crate::rules::Shown;
        let label = match &self.id {
            Some(id) => format!("`{id}`"),
            None => Position(self.index as u64).text(s),
        };
        let rule = match &self.description {
            Some(d) => format!("rule {label} ({d})"),
            None => format!("rule {label}"),
        };
        let mut text = match &self.failed {
            None => format!("the defaults violate {rule}"),
            Some(_) => format!("{rule} does not evaluate over the defaults"),
        };
        let values: Vec<String> = (self.values.iter())
            .map(|(at, shown, missing)| {
                let place = s.path(at);
                let place = place.trim_matches('`').trim_start_matches('/');
                // R writes the null of one value as its missing value.
                let shown = match shown {
                    Shown::Absent if *missing && s.notation() == Notation::R => &Shown::Missing,
                    shown => shown,
                };
                format!("{place} = {}", s.shown(shown))
            })
            .collect();
        if !values.is_empty() {
            text.push_str(&format!(" at {}", values.join(", ")));
        }
        if let Some(e) = &self.failed {
            text.push_str(&format!(", since {}", e.sentence(s)));
        }
        text
    }
}

/// Whether `rule` reads a field of `scope` whose type names, or reaches, a type
/// that `lookup` lacks.
fn reads_unknown_type(
    rule: &crate::rules::CompiledRule,
    scope: &[FieldDef],
    lookup: &dyn TypeLookup,
) -> bool {
    let mut names = Vec::new();
    for f in scope.iter().filter(|f| rule.reads_field(f.name.as_str())) {
        f.ty.collect_named_types(true, &mut names);
    }
    let mut seen = std::collections::BTreeSet::new();
    let mut unknown = false;
    for n in names {
        crate::identity::walk(n, lookup, &mut |q, def| {
            unknown |= def.is_none();
            !unknown && seen.insert(q.clone())
        });
    }
    unknown
}

/// The rules among `rules`, over the fields `scope`, that read none of the
/// names `unset` and that the record `record` violates, or over which their
/// evaluation fails, as it fails at every use that leaves the defaults: the
/// check of a declaration's defaults, for the fields of a struct and the
/// parameters of a function or a method, read through `record`. The record
/// holds the defaults, filled; a name in `unset` has no constant default, so a
/// rule that reads it is checked at each use alone. A rule that does not
/// compile is left to the declaration's other checks, and one whose evaluation
/// fails over a type that `lookup` lacks to the check that holds the type.
pub(crate) fn rules_over_defaults<'a, A: crate::access::Access<'a>>(
    rules: &[RuleDef],
    scope: &[FieldDef],
    view: A,
    unset: &[&str],
    lookup: &dyn TypeLookup,
) -> Vec<DefaultViolation> {
    use crate::problem::Segment;
    use crate::rules::{CompiledRule, Outcome, Shown};
    let mut out = Vec::new();
    for (index, r) in rules.iter().enumerate() {
        let Ok(rule) = CompiledRule::compile(r, scope, lookup) else {
            continue;
        };
        if unset.iter().any(|n| rule.reads_field(n)) {
            continue;
        }
        let (paths, mut failed) = match rule.check_access(view, scope, lookup) {
            Ok(Outcome::Holds) => continue,
            Ok(Outcome::Violated { paths, .. }) => (paths, None),
            // The check that holds the types that the rule reads decides on it,
            // as the check of one document over an enum of another does not.
            Err(_) if reads_unknown_type(&rule, scope, lookup) => continue,
            Err(e) => (Vec::new(), Some(e)),
        };
        let at = paths.first().map_or(&[][..], Vec::as_slice);
        let fields = rule.diagnose_access(view, scope, lookup, at).fields;
        if let Some(e) = &mut failed
            && fields.iter().any(|(_, x)| *x == Shown::Sensitive)
        {
            e.withhold();
        }
        let missing = |at: &[Segment]| {
            matches!(at, [Segment::Field(n)] if scope.iter().any(|f| {
                f.name.as_str() == n
                    && matches!(&f.ty, FieldType::Option { inner } if inner.is_scalar())
            }))
        };
        out.push(DefaultViolation {
            index,
            id: r.id.as_ref().map(ToString::to_string),
            description: r.description.clone().filter(|d| !d.is_empty()),
            values: fields
                .into_iter()
                .map(|(at, shown)| {
                    let missing = missing(&at);
                    (at, shown, missing)
                })
                .collect(),
            failed,
            read: scope
                .iter()
                .filter(|f| rule.reads_field(f.name.as_str()))
                .map(|f| f.name.to_string())
                .collect(),
        });
    }
    out
}
