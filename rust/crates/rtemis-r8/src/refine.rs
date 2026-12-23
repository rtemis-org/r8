//! Whether a registered declaration refines a compiled one, so that code
//! compiled against the compiled declaration may read the fields of a value of
//! the registered type by name.
//!
//! The registered declaration of a type refines the compiled one when every
//! value that it admits, seen through the fields of the compiled declaration,
//! is a value that the compiled declaration admits. The order of the fields,
//! added fields, defaults, descriptions, extensions, `sensitive`, and fill
//! policies have no part in it. A variant that the registered enum adds passes:
//! code refuses a value of it when it reads the value.
//! spec: R8/class-system#reads-across-packages

use std::collections::HashSet;

use crate::ir::notation::notation;
use crate::ir::{
    CharacterType, Column, ColumnDef, DoubleType, EnumDef, FieldDef, FieldType, IntegerType, Logic,
    RuleDef, StructDef, TypeDef, VariantKind,
};
use crate::name::{Name, QualifiedName};
use crate::problem::{Syntax, more};
use crate::rules::TypeLookup;
use crate::rules::text::text_in;

/// A difference for which the registered declaration of a type does not
/// refine the compiled one.
#[derive(Debug, Clone, PartialEq)]
pub struct Difference {
    /// The stable code, such as `field_removed`.
    pub code: &'static str,
    /// The type that differs: the one compared, or one that it holds.
    pub type_name: String,
    /// What differs, worded by [`Difference::message`].
    what: What,
}

/// What differs: a sentence, or a rule that the compiled declaration holds
/// and the registered one does not, whose text the host's syntax writes.
#[derive(Debug, Clone, PartialEq)]
enum What {
    Sentence(String),
    /// The field or column `at` of a type that the registered declaration
    /// does not refine.
    Type {
        at: String,
        compiled: Box<FieldType>,
        declared: Box<FieldType>,
    },
    RuleRemoved {
        id: Option<Name>,
        invariant: Logic,
        variant: Option<String>,
    },
}

impl Difference {
    /// What differs, in the syntax `s`, such as "`x` is compiled as double
    /// \[0, Inf), and declared as double" or "the rule `x > 10L` is compiled,
    /// and not declared": a rule without an ID by its invariant's text in
    /// `s`.
    /// spec: R8/class-system#reads-across-packages
    pub fn message(&self, s: &dyn Syntax) -> String {
        match &self.what {
            What::Sentence(t) => t.clone(),
            What::Type {
                at,
                compiled,
                declared,
            } => format!(
                "`{at}` is compiled as {}, and declared as {}",
                notation(compiled, s),
                notation(declared, s)
            ),
            What::RuleRemoved {
                id,
                invariant,
                variant,
            } => {
                let rule = match id {
                    Some(id) => format!("rule `{id}`"),
                    None => format!("rule `{}`", text_in(invariant, s)),
                };
                let scope = match variant {
                    Some(v) => format!(" of the variant `{v}`"),
                    None => String::new(),
                };
                format!("the {rule}{scope} is compiled, and not declared")
            }
        }
    }
}

/// The most differences that [`ReadRefused::Changed`] states.
const SHOWN: usize = 4;

/// Why the compiled code of a package may not read the fields of a value.
/// spec: R8/class-system#reads-across-packages
#[derive(Debug, Clone, PartialEq)]
pub enum ReadRefused {
    /// The host does not hold the declaration of the type that the code was
    /// compiled against.
    NotPinned {
        /// The type's qualified name.
        type_name: String,
    },
    /// The registered declaration of the type does not refine the one that the
    /// code was compiled against.
    Changed {
        /// The package of the code.
        package: String,
        /// The type's qualified name.
        type_name: String,
        /// The package that declares into the type's namespace; `None` for a
        /// namespace without one.
        owner: Option<String>,
        /// The differences, at least one.
        differences: Vec<Difference>,
    },
}

impl ReadRefused {
    /// The stable code, which a package's compiled code reads.
    pub fn code(&self) -> &'static str {
        match self {
            ReadRefused::NotPinned { .. } => crate::abi::CODE_DECLARATION_NOT_PINNED,
            ReadRefused::Changed { .. } => "declaration_changed",
        }
    }

    /// The refusal in the syntax `s`, without its period: for a changed
    /// declaration, the first four differences, the number of the others, and
    /// the packages to install.
    pub fn message(&self, s: &dyn Syntax) -> String {
        match self {
            ReadRefused::NotPinned { type_name } => {
                format!("R8 does not hold the compiled declaration of `{type_name}`")
            }
            ReadRefused::Changed {
                package,
                type_name,
                owner,
                differences,
            } => {
                let mut stated: Vec<String> = differences
                    .iter()
                    .take(SHOWN)
                    .map(|d| d.message(s))
                    .collect();
                if differences.len() > SHOWN {
                    stated.push(more(differences.len() - SHOWN));
                }
                let owner = match owner {
                    Some(p) if p != package => format!("package '{p}'"),
                    _ => format!("the package that declares `{type_name}`"),
                };
                format!(
                    "package '{package}' was compiled against another declaration of `{type_name}` than the registered one: {}. Install versions of '{package}' and of {owner} that were built for each other",
                    stated.join("; ")
                )
            }
        }
    }
}

/// The differences for which the declaration of `ty` in `registered` does not
/// refine the one in `compiled`, the named types that its compiled fields hold
/// included; none when it refines it. A type that `compiled` does not declare
/// has none.
pub fn differences(
    ty: &QualifiedName,
    compiled: &dyn TypeLookup,
    registered: &dyn TypeLookup,
) -> Vec<Difference> {
    let mut c = Comparison {
        compiled,
        registered,
        seen: HashSet::new(),
        out: Vec::new(),
    };
    c.named_type(ty);
    c.out
}

struct Comparison<'a> {
    compiled: &'a dyn TypeLookup,
    registered: &'a dyn TypeLookup,
    seen: HashSet<QualifiedName>,
    out: Vec<Difference>,
}

/// What a rule requires, without its ID and description: its invariant and
/// its condition, compared by `==` as [`RuleDef::same_condition`] compares
/// them. spec: R8/class-system#identity-of-declarations
fn requirement(r: &RuleDef) -> (&Logic, Option<&Logic>) {
    (&r.invariant, r.when.as_ref())
}

/// Whether a lower bound is equal to, or above, the compiled one.
fn lower_within<T: PartialOrd + Copy>(
    have: Option<crate::ir::Bound<T>>,
    want: Option<crate::ir::Bound<T>>,
) -> bool {
    match (have, want) {
        (_, None) => true,
        (None, Some(_)) => false,
        (Some(h), Some(w)) => {
            h.value > w.value || (h.value == w.value && (h.exclusive || !w.exclusive))
        }
    }
}

/// Whether an upper bound is equal to, or below, the compiled one.
fn upper_within<T: PartialOrd + Copy>(
    have: Option<crate::ir::Bound<T>>,
    want: Option<crate::ir::Bound<T>>,
) -> bool {
    match (have, want) {
        (_, None) => true,
        (None, Some(_)) => false,
        (Some(h), Some(w)) => {
            h.value < w.value || (h.value == w.value && (h.exclusive || !w.exclusive))
        }
    }
}

fn integer_within(have: &IntegerType, want: &IntegerType) -> bool {
    if let Some(v) = &have.values {
        // A closed set is within when each value that the type admits is.
        return v
            .iter()
            .filter(|x| have.in_range(**x))
            .all(|x| want.admits(i64::from(*x)));
    }
    want.values.is_none()
        && want.min.is_none_or(|w| have.min.is_some_and(|h| h >= w))
        && want.max.is_none_or(|w| have.max.is_some_and(|h| h <= w))
}

fn double_within(have: &DoubleType, want: &DoubleType) -> bool {
    if let Some(v) = &have.values {
        return v
            .iter()
            .filter(|x| have.admits(**x))
            .all(|x| want.admits(*x))
            && (!have.nan || want.nan);
    }
    want.values.is_none()
        && (!have.infinite || want.infinite)
        && (!have.nan || want.nan)
        && lower_within(have.lower, want.lower)
        && upper_within(have.upper, want.upper)
}

fn character_within(have: &CharacterType, want: &CharacterType) -> bool {
    let values = match (&have.values, &want.values) {
        (_, None) => true,
        (None, Some(_)) => false,
        (Some(h), Some(w)) => h.iter().all(|x| w.contains(x)),
    };
    // Whether one regular expression admits a subset of another is not decided.
    values && (want.pattern.is_none() || have.pattern == want.pattern)
}

/// The type of the integers of `t`, as doubles: an integer type without bounds
/// and values states none.
fn as_double(t: &IntegerType) -> DoubleType {
    let bound = |v: i32| crate::ir::Bound::inclusive(f64::from(v));
    DoubleType {
        lower: t.min.map(bound),
        upper: t.max.map(bound),
        values: t
            .values
            .as_ref()
            .map(|v| v.iter().map(|x| f64::from(*x)).collect()),
        ..Default::default()
    }
}

/// Whether each value of the column type `have` is a value of the column type
/// `want`, where both are of one kind; `false` where it is not decided, such as
/// for two patterns that differ.
pub(crate) fn is_column_within(have: &FieldType, want: &FieldType) -> bool {
    let ((h, missing), (w, admits)) = (have.split_missing(), want.split_missing());
    (admits || !missing)
        && match (&*h, &*w) {
            (FieldType::Integer(h), FieldType::Integer(w)) => integer_within(h, w),
            (FieldType::Double(h), FieldType::Double(w)) => double_within(h, w),
            (FieldType::Character(h), FieldType::Character(w)) => character_within(h, w),
            (h, w) => h == w,
        }
}

/// Whether the column type `held` states a constraint that the column type `to`
/// does not: `to` admits a missing cell that `held` does not, or a number or a
/// text outside the bounds, the values, or the pattern of `held`. Integers and
/// doubles are compared as numbers: the storage of a number is no constraint.
/// A factor and a date-time state none: their cells hold their levels and their
/// zone.
pub(crate) fn loosens(held: &FieldType, to: &FieldType) -> bool {
    use FieldType as T;
    let ((h, missing), (t, admits)) = (held.split_missing(), to.split_missing());
    if admits && !missing {
        return true;
    }
    match (&*h, &*t) {
        (T::Integer(h), T::Integer(t)) => !integer_within(t, h),
        (T::Double(h), T::Double(t)) => !double_within(t, h),
        (T::Double(h), T::Integer(t)) => !double_within(&as_double(t), h),
        (T::Integer(h), T::Double(t)) => {
            let h = as_double(h);
            let states = h.lower.is_some() || h.upper.is_some() || h.values.is_some();
            // Beside the kind of its numbers, an integer type states its bounds
            // and its values alone.
            let h = DoubleType {
                infinite: true,
                nan: true,
                ..h
            };
            states && !double_within(t, &h)
        }
        (T::Character(h), T::Character(t)) => !character_within(t, h),
        (T::Character(h), T::Factor { levels, .. }) => {
            h.pattern.is_some()
                || h.values
                    .as_ref()
                    .is_some_and(|v| !levels.iter().all(|l| v.contains(l)))
        }
        (T::Character(h), _) => h.pattern.is_some() || h.values.is_some(),
        _ => false,
    }
}

/// Whether a size is equal to the compiled one, when the compiled type
/// declares it.
fn size_within<T: PartialEq>(have: &Option<T>, want: &Option<T>) -> bool {
    want.is_none() || have == want
}

impl Comparison<'_> {
    fn report(&mut self, code: &'static str, of: &str, message: String) {
        self.out.push(Difference {
            code,
            type_name: of.to_string(),
            what: What::Sentence(message),
        });
    }

    /// Compares the named type `q`, once.
    fn named_type(&mut self, q: &QualifiedName) {
        if !self.seen.insert(q.clone()) {
            return;
        }
        let compiled = self.compiled;
        let Some(want) = compiled.find(q) else {
            return;
        };
        let of = q.to_string();
        let registered = self.registered;
        let Some(have) = registered.find(q) else {
            self.report("type_removed", &of, format!("`{q}` is not registered"));
            return;
        };
        match (have, want) {
            (TypeDef::Struct(h), TypeDef::Struct(w)) => self.structs(&of, h, w),
            (TypeDef::Enum(h), TypeDef::Enum(w)) => self.enums(&of, h, w),
            (TypeDef::Struct(_), TypeDef::Enum(_)) => self.report(
                "type_changed",
                &of,
                format!("`{q}` is compiled as an enum, and declared as a struct"),
            ),
            (TypeDef::Enum(_), TypeDef::Struct(_)) => self.report(
                "type_changed",
                &of,
                format!("`{q}` is compiled as a struct, and declared as an enum"),
            ),
            (TypeDef::Table(_), _) | (_, TypeDef::Table(_)) if have != want => self.report(
                "type_changed",
                &of,
                format!("`{q}` is compiled as another table than the one declared"),
            ),
            (TypeDef::Table(_), _) | (_, TypeDef::Table(_)) => {}
        }
    }

    fn version(&mut self, of: &str, have: u32, want: u32) {
        if have != want {
            self.report(
                "version_changed",
                of,
                format!("the version of `{of}` is compiled as {want}, and declared as {have}"),
            );
        }
    }

    fn structs(&mut self, of: &str, have: &StructDef, want: &StructDef) {
        self.version(of, have.version, want.version);
        self.fields(of, "", &have.fields, &want.fields);
        self.rules(of, "", &have.rules, &want.rules);
    }

    fn enums(&mut self, of: &str, have: &EnumDef, want: &EnumDef) {
        self.version(of, have.version, want.version);
        for w in &want.variants {
            // A variant that is removed has no values.
            let Some(h) = have.variants.iter().find(|h| h.name == w.name) else {
                continue;
            };
            let at = format!("{}.", w.name);
            match (&h.kind, &w.kind) {
                // Code that knows a unit variant reads no field of it.
                (VariantKind::Unit | VariantKind::Struct { .. }, VariantKind::Unit) => {}
                (
                    VariantKind::Struct { fields, rules },
                    VariantKind::Struct {
                        fields: wanted,
                        rules: required,
                    },
                ) => {
                    self.fields(of, &at, fields, wanted);
                    self.rules(of, &at, rules, required);
                }
                (VariantKind::Newtype { of: h }, VariantKind::Newtype { of: w }) if h == w => {
                    self.named_type(w);
                }
                _ => self.report(
                    "type_changed",
                    of,
                    format!("the variant `{}` is declared as another kind", w.name),
                ),
            }
        }
    }

    fn fields(&mut self, of: &str, at: &str, have: &[FieldDef], want: &[FieldDef]) {
        for w in want {
            match have.iter().find(|h| h.name == w.name) {
                None => self.report(
                    "field_removed",
                    of,
                    format!("`{at}{}` is compiled, and not declared", w.name),
                ),
                Some(h) => self.field(of, at, h, w),
            }
        }
    }

    fn field(&mut self, of: &str, at: &str, have: &FieldDef, want: &FieldDef) {
        if let Some(code) = self.within(&have.ty, &want.ty) {
            self.out.push(Difference {
                code,
                type_name: of.to_string(),
                what: What::Type {
                    at: format!("{at}{}", want.name),
                    compiled: Box::new(want.ty.clone()),
                    declared: Box::new(have.ty.clone()),
                },
            });
        }
        if have.unit != want.unit {
            let text = |u: &Option<Box<str>>| match u {
                Some(u) => format!("in `{u}`"),
                None => "without a unit".to_string(),
            };
            self.report(
                "unit_changed",
                of,
                format!(
                    "`{at}{}` is compiled {}, and declared {}",
                    want.name,
                    text(&want.unit),
                    text(&have.unit)
                ),
            );
        }
    }

    fn rules(&mut self, of: &str, at: &str, have: &[RuleDef], want: &[RuleDef]) {
        if want.is_empty() {
            return;
        }
        let have: HashSet<(&Logic, Option<&Logic>)> = have.iter().map(requirement).collect();
        for w in want {
            if !have.contains(&requirement(w)) {
                self.out.push(Difference {
                    code: "rule_removed",
                    type_name: of.to_string(),
                    what: What::RuleRemoved {
                        id: w.id.clone(),
                        invariant: w.invariant.clone(),
                        variant: at.strip_suffix('.').map(str::to_string),
                    },
                });
            }
        }
    }

    /// The code of the difference when a value of the registered type `have`
    /// may not be one of the compiled type `want`.
    fn within(&mut self, have: &FieldType, want: &FieldType) -> Option<&'static str> {
        use FieldType as T;
        let ok = |within: bool| (!within).then_some("bound_loosened");
        match (have, want) {
            // The missing cell of a factor column is a member of the factor type.
            (h, w) if h.is_factor() && w.is_factor() => {
                if h.factor_parts() != w.factor_parts() {
                    Some("type_changed")
                } else if h.factor_missing() && !w.factor_missing() {
                    Some("required_to_optional")
                } else {
                    None
                }
            }
            (T::Option { inner: h }, T::Option { inner: w }) => self.within(h, w),
            (h, T::Option { inner: w }) => self.within(h, w),
            (T::Option { inner: h }, w) => Some(match self.within(h, w) {
                Some("type_changed") => "type_changed",
                _ => "required_to_optional",
            }),
            (T::Integer(h), T::Integer(w)) => ok(integer_within(h, w)),
            (T::Double(h), T::Double(w)) => ok(double_within(h, w)),
            (T::Character(h), T::Character(w)) => {
                if w.pattern.is_some() && h.pattern != w.pattern {
                    return Some("pattern_changed");
                }
                ok(character_within(h, w))
            }
            (
                T::Vec {
                    element: h,
                    min_length: h_min,
                    max_length: h_max,
                    unique: h_unique,
                },
                T::Vec {
                    element: w,
                    min_length: w_min,
                    max_length: w_max,
                    unique: w_unique,
                },
            ) => self.within(h, w).or_else(|| {
                ok(h_min.unwrap_or(0) >= w_min.unwrap_or(0)
                    && w_max.is_none_or(|w| h_max.is_some_and(|h| h <= w))
                    && (*h_unique || !*w_unique))
            }),
            (T::BtreeMap { value: h, keys: hk }, T::BtreeMap { value: w, keys: wk })
            | (T::IndexMap { value: h, keys: hk }, T::IndexMap { value: w, keys: wk }) => {
                self.within(h, w).or_else(|| ok(character_within(hk, wk)))
            }
            (
                T::Matrix {
                    element: h,
                    nrow: hr,
                    ncol: hc,
                },
                T::Matrix {
                    element: w,
                    nrow: wr,
                    ncol: wc,
                },
            )
            | (
                T::SparseMatrix {
                    element: h,
                    nrow: hr,
                    ncol: hc,
                },
                T::SparseMatrix {
                    element: w,
                    nrow: wr,
                    ncol: wc,
                },
            ) => self
                .within(h, w)
                .or_else(|| ok(size_within(hr, wr) && size_within(hc, wc))),
            (
                T::Array {
                    element: h,
                    dim: hd,
                },
                T::Array {
                    element: w,
                    dim: wd,
                },
            ) => self.within(h, w).or_else(|| ok(size_within(hd, wd))),
            (
                T::Table {
                    columns: h,
                    open: h_open,
                    rules: h_rules,
                },
                T::Table {
                    columns: w,
                    open: w_open,
                    rules: w_rules,
                },
            ) => {
                if *h_open && !*w_open {
                    return Some("bound_loosened");
                }
                self.columns(h, w).or_else(|| {
                    let have: HashSet<(&Logic, Option<&Logic>)> =
                        h_rules.iter().map(requirement).collect();
                    ok(w_rules.iter().all(|r| have.contains(&requirement(r))))
                })
            }
            (T::MatrixOf { of: h }, T::MatrixOf { of: w })
            | (T::TableOf { of: h }, T::TableOf { of: w })
            | (T::Named { name: h }, T::Named { name: w })
                if h == w =>
            {
                self.named_type(w);
                None
            }
            (T::Subtype { of: h } | T::Named { name: h }, T::Subtype { of: w })
                if self.registered.is_subtype(h, w) =>
            {
                self.named_type(w);
                None
            }
            (h, w) if h == w => None,
            _ => Some("type_changed"),
        }
    }

    /// `within()` of the columns of a table: each compiled column is declared,
    /// required where the compiled one is, and unique where it is.
    fn columns(&mut self, have: &[ColumnDef], want: &[ColumnDef]) -> Option<&'static str> {
        for w in want {
            let code = match have.iter().find(|h| h.field().name == w.field().name) {
                None => Some("field_removed"),
                Some(h) => self.column(h, w),
            };
            if code.is_some() {
                return code;
            }
        }
        None
    }

    fn column(&mut self, have: &ColumnDef, want: &ColumnDef) -> Option<&'static str> {
        if have.field().unit != want.field().unit {
            return Some("unit_changed");
        }
        if (want.is_required() && !have.is_required()) || (want.unique() && !have.unique()) {
            return Some("bound_loosened");
        }
        self.within(&have.field().ty, &want.field().ty)
    }
}

#[cfg(test)]
mod tests {
    use super::{Difference, ReadRefused, What, differences};
    use crate::ir::IrDocument;
    use crate::name::QualifiedName;
    use crate::problem::{Neutral, RSyntax};
    use crate::rules::{DocumentSet, NoLookup};

    fn set(rules: &str) -> DocumentSet {
        let text = format!(
            r#"{{"$ir": 1, "namespace": "pa", "types": [{{"kind": "struct", "name": "S", "description": "", "version": 1, "fields": [{{"name": "n", "type": {{"kind": "integer"}}, "description": ""}}], "rules": [{rules}]}}]}}"#
        );
        DocumentSet::from(vec![IrDocument::from_json(&text, &NoLookup).unwrap()])
    }

    /// A removed rule without an ID is named by its invariant in each host's
    /// syntax: R's integer constant with `L`, and r8's without.
    #[test]
    fn a_removed_rule_is_written_in_the_host_s_syntax() {
        let compiled = set(r#"{"invariant": {"<": [{"val": ["n"]}, {"$integer": 10}]}}"#);
        let registered = set("");
        let ty = QualifiedName::parse("pa::S").unwrap();
        let found = differences(&ty, &compiled, &registered);
        assert_eq!(found.len(), 1);
        assert_eq!(found[0].code, "rule_removed");
        assert_eq!(
            found[0].message(&RSyntax),
            "the rule `n < 10L` is compiled, and not declared"
        );
        assert_eq!(
            found[0].message(&Neutral),
            "the rule `n < 10` is compiled, and not declared"
        );
    }

    /// A changed declaration states four differences, the number of the others,
    /// and the package that declares the type, where another package than the
    /// code's own does.
    #[test]
    fn a_refused_read_states_what_changed_and_what_to_install() {
        let refused = |n: usize, owner: Option<&str>| ReadRefused::Changed {
            package: "pb".into(),
            type_name: "pa::S".into(),
            owner: owner.map(str::to_string),
            differences: (1..=n)
                .map(|i| Difference {
                    code: "field_removed",
                    type_name: "pa::S".into(),
                    what: What::Sentence(format!("d{i}")),
                })
                .collect(),
        };
        let head = "package 'pb' was compiled against another declaration of `pa::S` than the registered one: ";
        assert_eq!(refused(1, None).code(), "declaration_changed");
        assert_eq!(
            refused(4, Some("pa")).message(&RSyntax),
            format!(
                "{head}d1; d2; d3; d4. Install versions of 'pb' and of package 'pa' that were built for each other"
            )
        );
        let own = format!(
            "{head}d1; d2; d3; d4; and 2 more. Install versions of 'pb' and of the package that declares `pa::S` that were built for each other"
        );
        assert_eq!(refused(6, Some("pb")).message(&RSyntax), own);
        assert_eq!(refused(6, None).message(&RSyntax), own);
        let not_pinned = ReadRefused::NotPinned {
            type_name: "pa::S".into(),
        };
        assert_eq!(not_pinned.code(), "declaration_not_pinned");
        assert_eq!(
            not_pinned.message(&RSyntax),
            "R8 does not hold the compiled declaration of `pa::S`"
        );
    }
}
