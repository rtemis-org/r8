//! What differs between the declaration that a value was made under and the
//! registered one, and whether the value's fields mean the same under both, so
//! that they can be given to the registered type, which validates them.
//!
//! A value keeps its meaning when every field that it holds is declared under
//! the same name, as the same kind of type, in the same unit, and with the same
//! factor levels in the same order, and every field that the registered declaration adds is
//! optional or has a default. A version that differs states that the meaning
//! differs. Factor levels that are added or removed, bounds, rules, defaults, and the order of fields have no part in
//! the meaning: the registered type validates the value.

use std::collections::{HashMap, HashSet};
use std::sync::{Arc, OnceLock};

use crate::compiled::Snapshot;
use crate::identity::Digest;
use crate::ir::notation::notation;
use crate::ir::{
    Column, ColumnDef, EnumDef, FieldDef, FieldType, Logic, RuleDef, StructDef, TableDef, TypeDef,
    VariantKind,
};
use crate::name::QualifiedName;
use crate::problem::Syntax;
use crate::rules::fault::{Part, phrase};
use crate::rules::{DocumentSet, TypeLookup};

/// A difference between two declarations of a type.
#[derive(Debug, Clone, PartialEq)]
pub struct Change {
    /// The stable code, such as `unit_changed`.
    pub code: &'static str,
    /// The type that differs: the one compared, or one that it holds.
    pub type_name: String,
    /// What differs, such as "`dose` was in `mg`, and is in `mg/kg`".
    pub message: String,
    /// The sentence of `message` where it names field types, which each host
    /// writes with its own missing value.
    pub typed: Option<crate::rules::fault::Phrase>,
    /// What it means for a value made under the earlier declaration.
    pub effect: Effect,
}

/// What a difference means for a value made under the earlier declaration.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Effect {
    /// The value is one of the registered declaration as it is: a default and
    /// whether a field is shown have no part in a value.
    None,
    /// The fields mean the same, and the registered declaration may hold them in
    /// another order, add fields, or not admit their values; a variant that was
    /// removed is not admitted.
    Form,
    /// The fields may mean something else, or are not declared.
    Meaning,
}

/// A value of a registered type made under another declaration of the type
/// than the registered one: what differs, and whether `update` converts the
/// value.
#[derive(Debug, Clone, PartialEq)]
pub struct OtherDeclaration {
    /// The type's qualified name.
    pub name: QualifiedName,
    /// What differs between the declaration that the value was made under and
    /// the registered one.
    pub changes: Vec<Change>,
    /// Whether R8 reads the declaration that the value was made under.
    pub read: bool,
}

impl OtherDeclaration {
    /// `(name, ancestors, hash, declarations, registered) -> what differs`: the
    /// one decision whether a value of the registered type `name` is of its
    /// registered declaration, `None` where it is. The value was made with the
    /// ancestors `ancestors`, the nearest first, under the declaration hash
    /// `hash` ([`crate::identity::declaration_hash()`]) and the declarations
    /// that `made` reads, `None` for those that this R8 does not read;
    /// `registered_hash` is the hash of `name` in `registered`.
    ///
    /// The value is of the registered declaration where the ancestors are the
    /// same and the hashes are equal, or every difference has the effect
    /// [`Effect::None`], as a default does, rules in another order, and a table
    /// type closed for the value and open where it is registered. `made` is called only where the
    /// ancestors or the hashes differ, and types are written in the notation of
    /// `s`.
    pub fn of(
        name: &QualifiedName,
        ancestors: &[String],
        hash: Digest,
        made: impl FnOnce() -> Option<Arc<Snapshot>>,
        registered: &dyn TypeLookup,
        registered_hash: Digest,
        s: &dyn Syntax,
    ) -> Option<OtherDeclaration> {
        let after = names_of(&registered.ancestors(name));
        if ancestors == after && hash == registered_hash {
            return None;
        }
        let made = made();
        let read = made.is_some();
        let mut changes = made.map_or_else(Vec::new, |m| changes(name, &*m, registered, s));
        if read && ancestors != after {
            changes.push(ancestors_changed(name, ancestors, &after));
        }
        let current = read && changes.iter().all(|c| c.effect == Effect::None);
        (!current).then(|| OtherDeclaration {
            name: name.clone(),
            changes,
            read,
        })
    }

    /// The most changes that [`OtherDeclaration::what`] names.
    const SHOWN: usize = 4;

    /// Whether the value's fields mean the same under both declarations.
    pub fn keeps_meaning(&self) -> bool {
        self.read && self.changes.iter().all(|c| c.effect < Effect::Meaning)
    }

    /// What differs, as a sentence goes on after "the value was" or "one":
    /// the changes that keep `update` from converting the value first, at
    /// most four of them, and the number of the others.
    pub fn what(&self) -> String {
        let q = &self.name;
        if !self.read {
            return format!(
                "made under another declaration of `{q}` than the registered one, which this version of R8 does not read"
            );
        }
        let mut found: Vec<&Change> = self.changes.iter().collect();
        found.retain(|c| c.effect > Effect::None);
        found.sort_by_key(|c| std::cmp::Reverse(c.effect));
        let mut lines: Vec<String> = found
            .iter()
            .take(Self::SHOWN)
            .map(|c| {
                if c.type_name == q.to_string() {
                    c.message.clone()
                } else {
                    format!("{} (in `{}`)", c.message, c.type_name)
                }
            })
            .collect();
        if found.len() > Self::SHOWN {
            lines.push(crate::problem::more(found.len() - Self::SHOWN));
        }
        format!(
            "made under another declaration of `{q}` than the registered one: {}",
            lines.join("; ")
        )
    }

    /// Why `update` does not convert the value.
    pub fn reason(&self) -> &'static str {
        match self.changes.iter().find(|c| c.effect == Effect::Meaning) {
            None => "its declaration does not read",
            Some(c) => match c.code {
                "field_added" => "it lacks a field without a default",
                "column_added" => "it lacks a column that the registered declaration requires",
                "field_removed" => "it holds a field that was removed",
                "variant_removed" => "its variant was removed",
                "version_changed" => "another version states that the fields mean something else",
                _ => "its fields may mean something else",
            },
        }
    }

    /// What differs, and whether `update` converts the value, named in the
    /// syntax `s`, as a sentence goes on after "the value was".
    pub fn message(&self, s: &dyn crate::problem::Syntax) -> String {
        let update = s.function("R8::update");
        if self.keeps_meaning() {
            format!(
                "{}; {update} gives its value under the registered one",
                self.what()
            )
        } else {
            format!(
                "{}; {update} does not convert it: {}",
                self.what(),
                self.reason()
            )
        }
    }

    /// The sentence "The value was ..." of [`OtherDeclaration::message`].
    pub fn sentence(&self, s: &dyn crate::problem::Syntax) -> String {
        format!("The value was {}.", self.message(s))
    }
}

/// The qualified names of `types`.
fn names_of(types: &[QualifiedName]) -> Vec<String> {
    types.iter().map(ToString::to_string).collect()
}

/// The declaration of a type that values were made under, as the values keep
/// it: the type's qualified name, its ancestors, its declaration hash, and the
/// record of the declarations that it reaches. The values of one declaration
/// share one ([`Snapshot::made_under()`]), which keeps no other declaration of
/// the snapshot alive.
#[derive(Debug)]
pub struct MadeUnder {
    name: QualifiedName,
    ancestors: Vec<String>,
    hash: Digest,
    record: Vec<u8>,
    /// The declarations of `record`, once read; `None` where they do not read.
    read: OnceLock<Option<Arc<Snapshot>>>,
}

impl MadeUnder {
    /// The declaration of the type `name` in `lookup`, which holds it.
    pub(crate) fn new(name: &QualifiedName, lookup: &dyn TypeLookup) -> MadeUnder {
        MadeUnder {
            name: name.clone(),
            ancestors: names_of(&lookup.ancestors(name)),
            hash: crate::identity::declaration_hash(name, lookup),
            record: crate::canonical::declaration_record(name, lookup),
            read: OnceLock::new(),
        }
    }

    /// The type's qualified name.
    pub fn name(&self) -> &QualifiedName {
        &self.name
    }

    /// The type's declaration hash ([`crate::identity::declaration_hash()`]).
    pub fn hash(&self) -> Digest {
        self.hash
    }

    /// What differs between this declaration and the one that `registered`
    /// holds for the type ([`OtherDeclaration::of()`]); `None` where values made
    /// under this one are of the registered one, and where `registered` holds no
    /// such type.
    pub fn other(&self, registered: &Snapshot, s: &dyn Syntax) -> Option<OtherDeclaration> {
        let now = registered.made_under(&self.name)?;
        if std::ptr::eq(self, &**now) {
            return None;
        }
        let read = || self.declarations();
        OtherDeclaration::of(
            &self.name,
            &self.ancestors,
            self.hash,
            read,
            registered,
            now.hash,
            s,
        )
    }

    /// The declarations of the record, read once.
    fn declarations(&self) -> Option<Arc<Snapshot>> {
        let read = || {
            let docs = read_declaration_record(&self.record, &self.name, self.hash).ok()?;
            Some(Arc::new(Snapshot::new(Arc::new(docs))))
        };
        self.read.get_or_init(read).clone()
    }
}

/// The change of the ancestors of the type `name`, from `before` to `after`,
/// each by qualified name: a change of the value's form.
pub fn ancestors_changed(name: &QualifiedName, before: &[String], after: &[String]) -> Change {
    let text = |of: &[String]| match of {
        [] => "none".to_string(),
        _ => of.join(", "),
    };
    Change {
        code: "ancestors_changed",
        type_name: name.to_string(),
        message: format!(
            "the ancestors of `{name}` were {}, and are {}",
            text(before),
            text(after)
        ),
        typed: None,
        effect: Effect::Form,
    }
}

/// Why a record of the declarations that a value was made under is refused.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum DeclarationRecordError {
    /// The record is of another format, or does not decode.
    Record(crate::record::RecordError),
    /// The record holds a declaration that is not a type.
    NotAType,
    /// The record holds the type of this qualified name twice.
    Twice(String),
    /// The record holds a type that the value's type does not reach, or not
    /// the value's type.
    Unreached(String),
    /// The record's declarations hash to another hash than the one that names
    /// them.
    Hash,
}

impl std::fmt::Display for DeclarationRecordError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            DeclarationRecordError::Record(e) => write!(f, "{e}"),
            DeclarationRecordError::NotAType => {
                f.write_str("the record holds a declaration that is not a type")
            }
            DeclarationRecordError::Twice(q) => write!(f, "the record holds `{q}` twice"),
            DeclarationRecordError::Unreached(q) => write!(
                f,
                "the record holds a type that `{q}` does not reach, or does not hold `{q}`"
            ),
            DeclarationRecordError::Hash => {
                f.write_str("the record's declarations do not hash to the hash that names them")
            }
        }
    }
}

/// The declarations of a record that [`crate::canonical::declaration_record`]
/// wrote for the type `ty`, whose declaration hash is `hash`. The record is
/// refused where it is of another format or does not decode, where it holds a
/// declaration other than a type, a type twice, or a type that `ty` does not
/// reach, and where its declarations hash to another hash.
pub fn read_declaration_record(
    bytes: &[u8],
    ty: &QualifiedName,
    hash: crate::identity::Digest,
) -> Result<DocumentSet, DeclarationRecordError> {
    let entries = crate::record::decode(bytes).map_err(DeclarationRecordError::Record)?;
    let n = entries.len();
    let mut out = DocumentSet::default();
    for e in entries {
        let crate::record::Declaration::Type(def) = e.declaration else {
            return Err(DeclarationRecordError::NotAType);
        };
        let q = format!("{}::{}", e.namespace, def.name());
        if out.put_type(&e.namespace, def).previous.is_some() {
            return Err(DeclarationRecordError::Twice(q));
        }
    }
    if crate::canonical::reachable_count(std::slice::from_ref(ty), &out) != n {
        return Err(DeclarationRecordError::Unreached(ty.to_string()));
    }
    if crate::identity::declaration_hash(ty, &out) != hash {
        return Err(DeclarationRecordError::Hash);
    }
    Ok(out)
}

/// What differs between the declaration of `ty` in `made` and the registered
/// one, the named types that its fields hold included, with the types in the
/// notation of `s`.
pub fn changes(
    ty: &QualifiedName,
    made: &dyn TypeLookup,
    registered: &dyn TypeLookup,
    s: &dyn Syntax,
) -> Vec<Change> {
    let mut c = Comparison {
        made,
        registered,
        s,
        seen: HashSet::new(),
        out: Vec::new(),
    };
    c.named_type(ty);
    c.out
}

struct Comparison<'a> {
    made: &'a dyn TypeLookup,
    registered: &'a dyn TypeLookup,
    /// The host's spelling of the missing value in the notation of a type.
    s: &'a dyn Syntax,
    seen: HashSet<QualifiedName>,
    out: Vec<Change>,
}

/// What each rule of `rules` requires, without its ID and description, with
/// its count: the invariant and the condition, compared by `==` as
/// [`RuleDef::same_condition`] compares them.
fn requirements(rules: &[RuleDef]) -> HashMap<(&Logic, Option<&Logic>), usize> {
    let mut out = HashMap::new();
    for r in rules {
        *out.entry((&r.invariant, r.when.as_ref())).or_default() += 1;
    }
    out
}

/// What differs between two types of a field: a kind of type or a constraint.
enum TypeChange {
    /// The values have another form or meaning.
    Kind,
    Levels,
    Unit,
    /// A column that the registered table does not declare.
    Column,
    /// Bounds, patterns, sizes, and optionality, which validation checks.
    Constraint,
}

/// What differs between two factors: the meaning, when the levels that both
/// declare are in another order, or one is ordered and the other is not
/// (`same_flag` false). A level that is added or removed is checked as a bound
/// is.
fn factors(
    was: Option<&[Box<str>]>,
    is: Option<&[Box<str>]>,
    same_flag: bool,
) -> Option<TypeChange> {
    if !same_flag {
        return Some(TypeChange::Levels);
    }
    if was == is {
        return None;
    }
    let (Some(w), Some(i)) = (was, is) else {
        return Some(TypeChange::Constraint);
    };
    let before: Vec<_> = w.iter().filter(|l| i.contains(l)).collect();
    let after: Vec<_> = i.iter().filter(|l| w.contains(l)).collect();
    Some(if before == after {
        TypeChange::Constraint
    } else {
        TypeChange::Levels
    })
}

impl Comparison<'_> {
    fn report(&mut self, code: &'static str, of: &str, effect: Effect, message: String) {
        self.out.push(Change {
            code,
            type_name: of.to_string(),
            message,
            typed: None,
            effect,
        });
    }

    /// Compares the named type `q`, once.
    fn named_type(&mut self, q: &QualifiedName) {
        if !self.seen.insert(q.clone()) {
            return;
        }
        let (made, registered) = (self.made, self.registered);
        let Some(was) = made.find(q) else {
            return;
        };
        let of = q.to_string();
        let Some(is) = registered.find(q) else {
            self.report(
                "type_removed",
                &of,
                Effect::Meaning,
                format!("`{q}` is not registered"),
            );
            return;
        };
        match (was, is) {
            (TypeDef::Struct(w), TypeDef::Struct(i)) => self.structs(&of, w, i),
            (TypeDef::Enum(w), TypeDef::Enum(i)) => self.enums(&of, w, i),
            (TypeDef::Struct(_), TypeDef::Enum(_)) => self.report(
                "type_changed",
                &of,
                Effect::Meaning,
                format!("`{q}` was a struct, and is an enum"),
            ),
            (TypeDef::Enum(_), TypeDef::Struct(_)) => self.report(
                "type_changed",
                &of,
                Effect::Meaning,
                format!("`{q}` was an enum, and is a struct"),
            ),
            (TypeDef::Table(w), TypeDef::Table(i)) => self.tables(&of, w, i),
            (TypeDef::Table(_), _) => self.report(
                "type_changed",
                &of,
                Effect::Meaning,
                format!("`{q}` was a table"),
            ),
            (_, TypeDef::Table(_)) => self.report(
                "type_changed",
                &of,
                Effect::Meaning,
                format!("`{q}` is a table"),
            ),
        }
    }

    fn version(&mut self, of: &str, was: u32, is: u32) {
        if was != is {
            self.report(
                "version_changed",
                of,
                Effect::Meaning,
                format!("the version of `{of}` was {was}, and is {is}"),
            );
        }
    }

    fn tables(&mut self, of: &str, was: &TableDef, is: &TableDef) {
        self.version(of, was.version, is.version);
        let cells =
            |t: &TableDef| -> Vec<FieldDef> { t.columns.iter().map(|c| c.field.clone()).collect() };
        self.fields(of, "", &cells(was), &cells(is), Some(&is.columns));
        self.rules(of, "", &was.rules, &is.rules);
        for w in &was.columns {
            if let Some(i) = is.columns.iter().find(|i| i.name == w.name)
                && (w.unique != i.unique || w.required != i.required)
            {
                self.report(
                    "constraint_changed",
                    of,
                    Effect::Form,
                    format!("what column `{}` requires changed", w.name),
                );
            }
        }
        if was.open && !is.open {
            self.report(
                "constraint_changed",
                of,
                Effect::Form,
                format!("`{of}` admitted other columns, and does not"),
            );
        }
    }

    fn structs(&mut self, of: &str, was: &StructDef, is: &StructDef) {
        self.version(of, was.version, is.version);
        self.fields(of, "", &was.fields, &is.fields, None);
        self.rules(of, "", &was.rules, &is.rules);
    }

    fn enums(&mut self, of: &str, was: &EnumDef, is: &EnumDef) {
        self.version(of, was.version, is.version);
        for w in &was.variants {
            let Some(i) = is.variants.iter().find(|i| i.name == w.name) else {
                self.report(
                    "variant_removed",
                    of,
                    Effect::Form,
                    format!("the variant `{}` was removed", w.name),
                );
                continue;
            };
            let at = format!("{}.", w.name);
            match (&w.kind, &i.kind) {
                (VariantKind::Unit, VariantKind::Unit) => {}
                (
                    VariantKind::Struct { fields, rules },
                    VariantKind::Struct {
                        fields: is_fields,
                        rules: is_rules,
                    },
                ) => {
                    self.fields(of, &at, fields, is_fields, None);
                    self.rules(of, &at, rules, is_rules);
                }
                (VariantKind::Unit, VariantKind::Struct { fields, .. }) => {
                    self.fields(of, &at, &[], fields, None);
                }
                (VariantKind::Newtype { of: w }, VariantKind::Newtype { of: i }) if w == i => {
                    self.named_type(w);
                }
                _ => self.report(
                    "type_changed",
                    of,
                    Effect::Meaning,
                    format!("the variant `{}` was of another kind", w.name),
                ),
            }
        }
        for i in &is.variants {
            if !was.variants.iter().any(|w| w.name == i.name) {
                self.report(
                    "variant_added",
                    of,
                    Effect::Form,
                    format!("the variant `{}` was added", i.name),
                );
            }
        }
        if was.tag != is.tag {
            self.report(
                "tag_changed",
                of,
                Effect::Form,
                format!("the tag was `{}`, and is `{}`", was.tag, is.tag),
            );
        }
    }

    /// The changes of the fields `was` to `is`, or of the columns of a table,
    /// whose declarations `columns` give. An added field is filled where it
    /// is not required ([`FieldDef::is_required`]); an added column, where a
    /// value may lack it, since a table's construction fills no column.
    fn fields(
        &mut self,
        of: &str,
        at: &str,
        was: &[FieldDef],
        is: &[FieldDef],
        columns: Option<&[ColumnDef]>,
    ) {
        for w in was {
            match is.iter().find(|i| i.name == w.name) {
                None => self.report(
                    "field_removed",
                    of,
                    Effect::Meaning,
                    format!("`{at}{}` was removed", w.name),
                ),
                Some(i) => self.field(of, at, w, i),
            }
        }
        for i in is {
            if was.iter().any(|w| w.name == i.name) {
                continue;
            }
            let (filled, how) = match columns.and_then(|cs| cs.iter().find(|c| c.name == i.name)) {
                Some(c) if !c.required => (true, "as a column that a value may lack"),
                Some(_) => (false, "as a required column"),
                None if i.is_required() => (false, "without a default"),
                None if i.default.is_some() => (true, "with a default"),
                None => (true, "as an optional field"),
            };
            let name = &i.name;
            self.report(
                if columns.is_some() {
                    "column_added"
                } else {
                    "field_added"
                },
                of,
                if filled {
                    Effect::Form
                } else {
                    Effect::Meaning
                },
                format!("`{at}{name}` was added {how}"),
            );
        }
        let common = |of: &[FieldDef], other: &[FieldDef]| -> Vec<String> {
            let held = of.iter().filter(|f| other.iter().any(|o| o.name == f.name));
            held.map(|f| f.name.to_string()).collect()
        };
        let (before, after) = (common(was, is), common(is, was));
        if before != after {
            let scope = at.strip_suffix('.').unwrap_or(of);
            self.report(
                "order_changed",
                of,
                Effect::Form,
                format!(
                    "the fields of `{scope}` were in the order {}, and are in the order {}",
                    before.join(", "),
                    after.join(", ")
                ),
            );
        }
    }

    fn field(&mut self, of: &str, at: &str, was: &FieldDef, is: &FieldDef) {
        let name = &was.name;
        if let Some(t) = self.types(&was.ty, &is.ty) {
            let (code, effect) = match t {
                TypeChange::Kind => ("type_changed", Effect::Meaning),
                TypeChange::Levels => ("levels_changed", Effect::Meaning),
                TypeChange::Unit => ("unit_changed", Effect::Meaning),
                TypeChange::Column => ("field_removed", Effect::Meaning),
                TypeChange::Constraint => ("constraint_changed", Effect::Form),
            };
            if notation(&was.ty, self.s) == notation(&is.ty, self.s) {
                let message = format!("the type of `{at}{name}` is declared otherwise");
                self.report(code, of, effect, message);
            } else {
                let typed = phrase![
                    Part::TypeName(format!("{at}{name}")),
                    " was ",
                    Part::Declared(Box::new(was.ty.clone())),
                    ", and is ",
                    Part::Declared(Box::new(is.ty.clone())),
                ];
                self.report(code, of, effect, typed.text(self.s));
                if let Some(c) = self.out.last_mut() {
                    c.typed = Some(typed);
                }
            }
        }
        if was.unit != is.unit {
            let text = |u: &Option<Box<str>>| match u {
                Some(u) => format!("in `{u}`"),
                None => "without a unit".to_string(),
            };
            let message = format!(
                "`{at}{name}` was {}, and is {}",
                text(&was.unit),
                text(&is.unit)
            );
            self.report("unit_changed", of, Effect::Meaning, message);
        }
        if was.default != is.default {
            let message = format!("the default of `{at}{name}` differs");
            self.report("default_changed", of, Effect::None, message);
        }
        if was.resolve != is.resolve {
            let message = format!("how `{at}{name}` is filled differs");
            self.report("fill_changed", of, Effect::Form, message);
        }
        if was.sensitive != is.sensitive {
            let message = format!("whether `{at}{name}` is shown differs");
            self.report("field_changed", of, Effect::None, message);
        }
    }

    fn rules(&mut self, of: &str, at: &str, was: &[RuleDef], is: &[RuleDef]) {
        if requirements(was) != requirements(is) {
            let scope = match at.strip_suffix('.') {
                Some(v) => format!("the variant `{v}`"),
                None => format!("`{of}`"),
            };
            self.report(
                "rules_changed",
                of,
                Effect::Form,
                format!("the rules of {scope} differ"),
            );
        }
    }

    fn types(&mut self, was: &FieldType, is: &FieldType) -> Option<TypeChange> {
        use FieldType as T;
        match (was, is) {
            (T::Option { inner: w }, T::Option { inner: i }) => self.types(w, i),
            (T::Option { inner: w }, i) => Some(self.types(w, i).unwrap_or(TypeChange::Constraint)),
            (w, T::Option { inner: i }) => Some(self.types(w, i).unwrap_or(TypeChange::Constraint)),
            (T::Integer(w), T::Integer(i)) => (w != i).then_some(TypeChange::Constraint),
            (T::Double(w), T::Double(i)) => (w != i).then_some(TypeChange::Constraint),
            (T::Character(w), T::Character(i)) => (w != i).then_some(TypeChange::Constraint),
            // A missing code admitted or refused: another constraint on the
            // same codes.
            (w, i) if w.is_factor() && i.is_factor() => {
                let ((wl, wo), (il, io)) = (w.factor_parts()?, i.factor_parts()?);
                factors(wl, il, wo == io).or_else(|| {
                    (w.factor_missing() != i.factor_missing()).then_some(TypeChange::Constraint)
                })
            }
            // A zone stated, unset, or open: another zone is another
            // constraint on the same instants.
            (w, i) if w.is_posixct() && i.is_posixct() => {
                (w != i).then_some(TypeChange::Constraint)
            }
            (T::Vec { element: w, .. }, T::Vec { element: i, .. })
            | (T::Matrix { element: w, .. }, T::Matrix { element: i, .. })
            | (T::Array { element: w, .. }, T::Array { element: i, .. })
            | (T::SparseMatrix { element: w, .. }, T::SparseMatrix { element: i, .. })
            | (T::BtreeMap { value: w, .. }, T::BtreeMap { value: i, .. })
            | (T::IndexMap { value: w, .. }, T::IndexMap { value: i, .. }) => {
                let inner = self.types(w, i);
                inner.or_else(|| (was != is).then_some(TypeChange::Constraint))
            }
            (T::Table { columns: w, .. }, T::Table { columns: i, .. }) => {
                let inner = self.columns(w, i);
                inner.or_else(|| (was != is).then_some(TypeChange::Constraint))
            }
            (T::MatrixOf { of: w }, T::MatrixOf { of: i })
            | (T::TableOf { of: w }, T::TableOf { of: i })
            | (T::Named { name: w }, T::Named { name: i })
                if w == i =>
            {
                self.named_type(w);
                None
            }
            (w, i) if w == i => None,
            _ => Some(TypeChange::Kind),
        }
    }

    /// The change of the columns of a table that matters most.
    fn columns(&mut self, was: &[ColumnDef], is: &[ColumnDef]) -> Option<TypeChange> {
        let mut out = None;
        for w in was {
            let Some(i) = is.iter().find(|i| i.field().name == w.field().name) else {
                return Some(TypeChange::Column);
            };
            if w.field().unit != i.field().unit {
                return Some(TypeChange::Unit);
            }
            match self.types(&w.field().ty, &i.field().ty) {
                None => {}
                Some(TypeChange::Constraint) => out = Some(TypeChange::Constraint),
                Some(t) => return Some(t),
            }
        }
        out
    }
}

/// The values that one call gave under the registered declarations of their
/// types, and what differed between the declarations that they were made
/// under and the registered ones: the message that `r8update()` writes at
/// `verbosity = 2` and above.
#[derive(Debug, Default, Clone, PartialEq)]
pub struct Updated {
    /// Each type of a value made under another declaration, with the number of
    /// its values, in the order first met.
    values: Vec<(String, usize)>,
    /// Each difference once, in the order first met.
    changes: Vec<Change>,
}

impl Updated {
    /// Adds a value of the type `type_name`, made under another declaration,
    /// and what differs ([`changes`]); a difference already added is kept once.
    pub fn add(&mut self, type_name: &str, changes: &[Change]) {
        match self.values.iter_mut().find(|(t, _)| t == type_name) {
            Some((_, n)) => *n += 1,
            None => self.values.push((type_name.to_string(), 1)),
        }
        for c in changes {
            if !self.changes.contains(c) {
                self.changes.push(c.clone());
            }
        }
    }

    /// The message of information of the code `updated`: a headline that
    /// counts the values, and a line for each difference, which names its type
    /// and ends with its code; `None` where it holds no value.
    pub fn record(&self) -> Option<crate::diagnostic::Diagnostic> {
        use crate::diagnostic::{Diagnostic, Kind, Severity};
        let n: usize = self.values.iter().map(|(_, n)| n).sum();
        let values = if n == 1 { "value" } else { "values" };
        let headline = match self.values.as_slice() {
            [] => return None,
            [(q, _)] => format!(
                "Updated {n} {values} of `{q}` made under another declaration than the registered one."
            ),
            more => format!(
                "Updated {n} values of {} types made under other declarations than the registered ones.",
                more.len()
            ),
        };
        let lines: Vec<String> = self
            .changes
            .iter()
            .map(|c| format!("  `{}`: {} [{}]", c.type_name, c.message, c.code))
            .collect();
        Some(Diagnostic::checked(Diagnostic {
            detail: (!lines.is_empty()).then(|| lines.join("\n")),
            ..Diagnostic::new("updated", Kind::OtherDeclaration, Severity::Info, headline)
        }))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::Neutral;

    fn change(code: &'static str, of: &str, message: &str, effect: Effect) -> Change {
        Change {
            code,
            type_name: of.to_string(),
            message: message.to_string(),
            typed: None,
            effect,
        }
    }

    /// The declarations of `files::Visits` whose columns are `id` and `extra`.
    fn visits(extra: &str) -> crate::rules::DocumentSet {
        let doc = format!(
            r#"{{"$ir": 1, "namespace": "files", "types": [{{"kind": "table", "name": "Visits", "description": "", "version": 1, "columns": [{{"name": "id", "type": {{"kind": "integer"}}, "description": ""}}{extra}]}}]}}"#
        );
        crate::rules::DocumentSet::from(vec![
            crate::ir::IrDocument::from_json(&doc, &crate::rules::NoLookup).unwrap(),
        ])
    }

    #[test]
    fn an_added_column_keeps_the_meaning_of_a_table_only_where_a_value_may_lack_it() {
        let q = QualifiedName::parse("files::Visits").unwrap();
        let was = visits("");
        let added = |extra: &str| {
            let c = changes(&q, &was, &visits(extra), &Neutral);
            assert_eq!(c.len(), 1, "{c:?}");
            assert_eq!(c[0].code, "column_added");
            (c[0].effect, c[0].message.clone())
        };
        let option = r#", {"name": "extra", "type": {"kind": "option", "inner": {"kind": "character"}}, "description": ""}"#;
        assert_eq!(
            added(option),
            (
                Effect::Meaning,
                "`extra` was added as a required column".to_string()
            )
        );
        let lacked = r#", {"name": "extra", "type": {"kind": "character"}, "description": "", "required": false}"#;
        assert_eq!(
            added(lacked),
            (
                Effect::Form,
                "`extra` was added as a column that a value may lack".to_string()
            )
        );
    }

    /// The type `clinic::Visits`, open where `open`, with the column `dose` in
    /// `unit` and `rules`, registered.
    fn registered(open: bool, unit: &str, rules: &str) -> Snapshot {
        let doc = format!(
            r#"{{"$ir": 1, "namespace": "clinic", "types": [{{"kind": "table", "name": "Visits",
                "version": 1, "open": {open}, "rules": [{rules}], "columns": [
                {{"name": "dose", "type": {{"kind": "double"}}, "unit": "{unit}"}}]}}]}}"#
        );
        let doc = crate::ir::IrDocument::from_json(&doc, &crate::rules::NoLookup).unwrap();
        Snapshot::new(Arc::new(crate::rules::DocumentSet::from(vec![doc])))
    }

    #[test]
    fn a_value_keeps_the_declaration_that_it_was_made_under() {
        const LOW: &str = r#"{"invariant": {">=": [{"val": ["dose"]}, 0]}}"#;
        const HIGH: &str = r#"{"invariant": {"<=": [{"val": ["dose"]}, 9]}}"#;
        let name = QualifiedName::parse("clinic::Visits").unwrap();
        let (one, other) = (format!("{LOW}, {HIGH}"), format!("{HIGH}, {LOW}"));
        let docs = registered(false, "mg", &one);
        let made = Arc::clone(docs.made_under(&name).unwrap());
        assert!(Arc::ptr_eq(&made, docs.made_under(&name).unwrap()));
        let found = |docs: &Snapshot| made.other(docs, &crate::problem::RSyntax);
        assert_eq!(found(&docs), None);
        // Another registration of one declaration, the rules in another order,
        // and a type closed for the value and open where it is registered.
        for now in [(false, &one), (false, &other), (true, &one)] {
            let now = registered(now.0, "mg", now.1);
            assert_eq!(found(&now), None);
        }
        assert_ne!(
            registered(true, "mg", &one)
                .made_under(&name)
                .unwrap()
                .hash(),
            made.hash()
        );
        let differs = found(&registered(false, "g", LOW)).unwrap();
        let codes: Vec<_> = differs.changes.iter().map(|c| c.code).collect();
        assert_eq!(codes, ["unit_changed", "rules_changed"]);
        assert!(differs.read && !differs.keeps_meaning());
        // The reverse: open for the value and closed where it is registered.
        let open = registered(true, "mg", &one);
        let open = open.made_under(&name).unwrap();
        let differs = open.other(&docs, &crate::problem::RSyntax).unwrap();
        assert_eq!(differs.changes[0].code, "constraint_changed");
        assert!(differs.keeps_meaning());
    }

    #[test]
    fn an_added_field_is_filled_only_where_a_value_may_omit_it() {
        let q = QualifiedName::parse("files::Visit").unwrap();
        let visit = |extra: &str| {
            let doc = format!(
                r#"{{"$ir": 1, "namespace": "files", "types": [{{"kind": "struct", "name": "Visit", "description": "", "version": 1, "fields": [{{"name": "id", "type": {{"kind": "character"}}, "description": ""}}{extra}]}}]}}"#
            );
            crate::rules::DocumentSet::from(vec![
                crate::ir::IrDocument::from_json(&doc, &crate::rules::NoLookup).unwrap(),
            ])
        };
        let was = visit("");
        let added = |rest: &str| {
            let c = changes(
                &q,
                &was,
                &visit(&format!(r#", {{"name": "w", {rest}}}"#)),
                &Neutral,
            );
            assert_eq!(c.len(), 1, "{c:?}");
            assert_eq!(c[0].code, "field_added");
            (c[0].effect, c[0].message.clone())
        };
        let double = r#""type": {"kind": "option", "inner": {"kind": "double"}}"#;
        let is = |effect, how: &str| (effect, format!("`w` was added {how}"));
        assert_eq!(added(double), is(Effect::Meaning, "without a default"));
        assert_eq!(
            added(&format!(r#"{double}, "default": null"#)),
            is(Effect::Form, "with a default")
        );
        assert_eq!(
            added(&format!(r#"{double}, "resolve": {{"policy": "context"}}"#)),
            is(Effect::Form, "as an optional field")
        );
        assert_eq!(
            added(r#""type": {"kind": "option", "inner": {"kind": "raw"}}"#),
            is(Effect::Form, "as an optional field")
        );
    }

    #[test]
    fn missing_codes_admitted_by_a_factor_field_are_a_constraint() {
        let q = QualifiedName::parse("files::Arm").unwrap();
        let arm = |missing: &str| {
            let doc = format!(
                r#"{{"$ir": 1, "namespace": "files", "types": [{{"kind": "struct", "name": "Arm", "description": "", "version": 1, "fields": [{{"name": "a", "type": {{"kind": "factor_open"{missing}}}, "description": ""}}]}}]}}"#
            );
            crate::rules::DocumentSet::from(vec![
                crate::ir::IrDocument::from_json(&doc, &crate::rules::NoLookup).unwrap(),
            ])
        };
        let mut c = changes(&q, &arm(""), &arm(r#", "missing": true"#), &Neutral);
        // The types, for the host that writes them.
        let typed = c[0].typed.take().expect("the types");
        assert_eq!(
            typed.text(&crate::problem::RSyntax),
            "`a` was factor of any levels, and is factor of any levels or NA"
        );
        assert_eq!(
            c,
            [change(
                "constraint_changed",
                "files::Arm",
                "`a` was factor of any levels, and is factor of any levels or missing",
                Effect::Form
            )]
        );
    }

    #[test]
    fn the_message_of_updated_values_counts_them_and_lists_each_difference_once() {
        let site = change(
            "field_added",
            "demo::Visit",
            "`site` was added as optional",
            Effect::Form,
        );
        let mut u = Updated::default();
        assert_eq!(u.record(), None);
        u.add("demo::Visit", std::slice::from_ref(&site));
        let d = u.record().unwrap();
        assert_eq!(d.severity, crate::diagnostic::Severity::Info);
        assert!(d.kind.classes(d.severity).is_empty());
        assert_eq!(
            d.render(&Neutral),
            "Updated 1 value of `demo::Visit` made under another declaration than the registered one. [updated]\n  \
             `demo::Visit`: `site` was added as optional [field_added]"
        );
        let unit = change(
            "default_changed",
            "demo::Dose",
            "the default of `n` differs",
            Effect::None,
        );
        u.add("demo::Visit", &[site.clone(), unit.clone()]);
        u.add("demo::Dose", std::slice::from_ref(&unit));
        assert_eq!(
            u.record().unwrap().render(&Neutral),
            "Updated 3 values of 2 types made under other declarations than the registered ones. [updated]\n  \
             `demo::Visit`: `site` was added as optional [field_added]\n  \
             `demo::Dose`: the default of `n` differs [default_changed]"
        );
    }
}
