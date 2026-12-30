//! A value of a struct or an enum.

use std::collections::HashMap;
use std::fmt;
use std::path::Path;
use std::sync::Arc;

use super::of::member;
use super::parts::depth_over;
use super::{Cell, ValueType, Within};
use crate::access::Form;
use crate::compiled::{CompiledType, Snapshot};
use crate::emit::Sensitive;
use crate::equal::{equal_access, equal_access_but_reasons};
use crate::hash::{HashOptions, SensitiveMode, content_hash};
use crate::identity::Digest;
use crate::ir::{FieldDef, FieldType, TypeDef};
use crate::layout::LayoutOptions;
use crate::name::QualifiedName;
use crate::problem::Syntax;
use crate::r8d;
use crate::rules::TypeLookup;
use crate::table::owned::{Error, OwnedView, Settings};
use crate::text::Text;
use crate::update::OtherDeclaration;
use crate::validate::{
    Change, Checked, Options, RuleCache, ValueError, check_access, check_change, check_construction,
};

/// A value of a struct or an enum, checked whole against its type. It never changes; a
/// clone shares it.
///
/// Two values are equal where their types are declared alike and their fields are equal,
/// as every host compares two values: a missing value equals a missing one, a `NaN` a
/// `NaN`, and `-0.0` `0.0`. Two equal values have one [`OwnedValue::content_hash()`].
///
/// `{:?}` names the type alone, so that no log shows a `sensitive` field.
#[derive(Clone)]
pub struct OwnedValue(Arc<Held>);

struct Held {
    ty: ValueType,
    /// The place of the variant of an enum, 0 for a struct.
    variant: u32,
    /// The levels that the value nests, itself included.
    depth: u32,
    /// The cell of each field, in declared order.
    cells: Box<[Cell]>,
}

/// Why the core makes no value.
#[derive(Debug)]
pub enum Refused {
    /// The problems of the value under its type.
    Invalid(Vec<ValueError>),
    /// The refusal of a table or a column within the value, or of a file: its cells, or
    /// the memory of them.
    Failed(Error),
}

impl From<Form> for Refused {
    fn from(form: Form) -> Refused {
        ValueError::of_form(form, Vec::new()).into()
    }
}

impl From<ValueError> for Refused {
    fn from(problem: ValueError) -> Refused {
        Refused::Invalid(vec![problem])
    }
}

/// A field that [`OwnedValue::at()`] finds.
#[derive(Debug, Clone, Copy)]
pub struct Reached<'a> {
    /// The field's value.
    pub view: OwnedView<'a>,
    /// The type that the field declares.
    pub ty: &'a FieldType,
    /// Whether the field, or one on the path to it, is `sensitive`, so that no message
    /// shows the value.
    pub sensitive: bool,
}

impl OwnedValue {
    /// `(type, variant, cells, declarations, options) -> (value, changes)`: the value of
    /// the struct `ty`, or of the variant of the enum `ty` at `variant` (0 for a struct),
    /// whose fields `given` holds in declared order, [`Cell::Omitted`] for one that is
    /// not given.
    ///
    /// A field not given takes its default, and one of an option without a default is
    /// absent. The fields given are checked as `docs` declares the functions and the
    /// values of `type_dyn()` and `type_subtype()` that they read, and each is stored in
    /// the form of its type: the changes state what the conversion changed.
    ///
    /// The refusals: the problems of the fields and of the rules, another number of cells
    /// than of fields, and a value that nests too deep (`too_deep`).
    pub fn construct(
        ty: &ValueType,
        variant: usize,
        given: Vec<Cell>,
        docs: &Snapshot,
        options: Options,
    ) -> Result<(OwnedValue, Vec<Change>), Refused> {
        let fields = ty.fields(variant);
        if fields.len() != given.len() || variant >= ty.variants() {
            let why = format!(
                "a value of `{}` must have one cell for each of its fields",
                ty.name()
            );
            return Err(Form::new("type_mismatch", why).into());
        }
        let is_given = |x: &Cell| !matches!(x, Cell::Omitted);
        let mask: Vec<bool> = given.iter().map(is_given).collect();
        let mut cells = given;
        for (i, x) in cells.iter_mut().enumerate() {
            if !mask[i] {
                *x = match ty.default_of(variant, i, docs) {
                    Some(d) => d,
                    None if fields[i].default.is_none() && !fields[i].is_required() => {
                        match fields[i].ty.is_missing_whole() {
                            true => Cell::Missing,
                            false => Cell::Absent,
                        }
                    }
                    None => Cell::Omitted,
                };
            }
        }
        let draft = OwnedValue::checked(ty.clone(), variant, cells)?;
        let within = &Within::new(ty, docs);
        let (view, cache) = (OwnedView::of_value(&draft), &mut RuleCache::new());
        let found = check_construction(view, ty.name(), &mask, within, cache, options);
        draft.stored(found, within)
    }

    /// `(value, changes, declarations, options) -> (value, changes)`: the value with the
    /// cell of each field of `changes`, by its place, in place of its own. The new value
    /// shares every other field, and is of the type of this one, also where `docs` declares
    /// that name otherwise. The fields given are checked and stored as
    /// [`OwnedValue::construct()`] does it, with the rules that read them.
    pub fn with_fields(
        &self,
        changes: Vec<(usize, Cell)>,
        docs: &Snapshot,
        options: Options,
    ) -> Result<(OwnedValue, Vec<Change>), Refused> {
        let (ty, variant) = (self.value_type(), self.0.variant as usize);
        let mut cells = self.0.cells.to_vec();
        let mut mask = vec![false; cells.len()];
        for (i, x) in changes {
            let Some(cell) = cells.get_mut(i) else {
                let why = format!("a value of `{}` has no field at index {i}", ty.name());
                return Err(Form::new("type_mismatch", why).into());
            };
            // A field given as omitted takes its default, as at a construction.
            *cell = match x {
                Cell::Omitted => ty.default_of(variant, i, docs).unwrap_or(Cell::Omitted),
                x => x,
            };
            mask[i] = true;
        }
        let draft = OwnedValue::checked(ty.clone(), variant, cells)?;
        let within = &Within::new(ty, docs);
        let (view, cache) = (OwnedView::of_value(&draft), &mut RuleCache::new());
        // The unchanged fields are valid as they were declared. One of `type_dyn()` or
        // `type_subtype()` can hold a value of a type that `docs` declares otherwise.
        let alike = !ty.holds_unnamed() || self.unnamed().values().all(|t| within.holds(t));
        let found = match alike {
            true => check_change(view, ty.name(), &mask, within, cache, options),
            false => check_access(view, ty.name(), within, cache, options),
        };
        draft.stored(found, within)
    }

    /// The value with each cell in the form of its type, where the check `found` no
    /// problem.
    fn stored(
        self,
        found: Checked,
        within: &Within<'_>,
    ) -> Result<(OwnedValue, Vec<Change>), Refused> {
        if !found.errors.is_empty() {
            return Err(Refused::Invalid(found.errors));
        }
        let is_stored = |(f, x): (&FieldDef, &Cell)| x.is_stored(&f.ty, within);
        if self.fields().zip(self.cells()).all(is_stored) {
            return Ok((self, found.changes));
        }
        let cells =
            self.fields()
                .zip(self.cells())
                .map(|(f, x)| match x.is_stored(&f.ty, within) {
                    true => Ok(x.clone()),
                    false => member(OwnedView::of(x), f, within),
                });
        let cells = cells.collect::<Result<Vec<_>, _>>()?;
        let made = OwnedValue::checked(self.0.ty.clone(), self.0.variant as usize, cells)?;
        Ok((made, found.changes))
    }

    /// The value of `cells`, one for each field, which a check has accepted or is still to
    /// read, or the refusal of a level too deep.
    pub(super) fn checked(
        ty: ValueType,
        variant: usize,
        cells: Vec<Cell>,
    ) -> Result<OwnedValue, Refused> {
        let depth = depth_over(&cells)?;
        Ok(OwnedValue(Arc::new(Held {
            ty,
            variant: variant as u32,
            depth,
            cells: cells.into(),
        })))
    }

    /// The type, with the definition that the value was checked against.
    pub fn value_type(&self) -> &ValueType {
        &self.0.ty
    }

    /// The variant of an enum; `None` for a struct.
    pub fn variant(&self) -> Option<&str> {
        match self.0.ty.def() {
            TypeDef::Enum(e) => Some(e.variants[self.0.variant as usize].name.as_str()),
            _ => None,
        }
    }

    /// The place of the variant in its enum, 0 for a struct.
    pub fn variant_index(&self) -> usize {
        self.0.variant as usize
    }

    /// The value of the struct that a newtype variant holds, with the same fields;
    /// `None` for a value of another variant and of a struct.
    pub fn newtype_content(&self) -> Option<OwnedValue> {
        let ty = self.0.ty.newtype(self.variant_index())?;
        OwnedValue::checked(ty, 0, self.0.cells.to_vec()).ok()
    }

    /// The declarations of the fields, in order.
    pub fn field_defs(&self) -> &[FieldDef] {
        self.0.ty.fields(self.0.variant as usize)
    }

    pub(crate) fn fields(&self) -> std::slice::Iter<'_, FieldDef> {
        self.field_defs().iter()
    }

    /// The cell of each field, in declared order.
    pub fn cells(&self) -> &[Cell] {
        &self.0.cells
    }

    /// `path -> field`: the field that the names of `path` lead to, each a field of the
    /// value that the name before it holds; `None` where one is no field.
    pub fn at(&self, path: &[&str]) -> Option<Reached<'_>> {
        let (name, rest) = path.split_first()?;
        let i = self.fields().position(|f| f.name.as_str() == *name)?;
        let (f, x) = (&self.field_defs()[i], &self.cells()[i]);
        if rest.is_empty() {
            return Some(Reached {
                view: OwnedView::of(x),
                ty: &f.ty,
                sensitive: f.sensitive,
            });
        }
        let Cell::Value(x) = x else { return None };
        let mut found = x.at(rest)?;
        found.sensitive |= f.sensitive;
        Some(found)
    }

    pub(super) fn depth(&self) -> u32 {
        self.0.depth
    }

    /// Whether both are one value in memory.
    pub(crate) fn is_shared(&self, other: &OwnedValue) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }

    /// The types of the values that the value holds and its definition does not name, at
    /// any depth.
    fn unnamed(&self) -> HashMap<QualifiedName, ValueType> {
        fn collect(x: &Cell, out: &mut HashMap<QualifiedName, ValueType>) {
            match x {
                Cell::Value(x) => {
                    let ty = x.value_type();
                    if !out.contains_key(ty.name()) {
                        out.insert(ty.name().clone(), ty.clone());
                    }
                    if ty.holds_unnamed() {
                        x.cells().iter().for_each(|x| collect(x, out));
                    }
                }
                Cell::List(x) => x.items().iter().for_each(|x| collect(x, out)),
                Cell::Map(x) => collect(x.values(), out),
                _ => {}
            }
        }
        let mut out = HashMap::new();
        self.cells().iter().for_each(|x| collect(x, &mut out));
        out
    }

    /// `(value, declarations) -> value`: the value as a print and a read show it, which
    /// withholds each field that `docs` marks as sensitive, whatever else `docs` declares
    /// otherwise; `None` where the value has every mark. It shares the fields.
    pub fn marked(&self, docs: &Snapshot) -> Option<OwnedValue> {
        let ty = self.value_type().marked(docs)?;
        let shown = OwnedValue::checked(ty, self.variant_index(), self.cells().to_vec());
        // `None` would show the fields.
        Some(shown.expect("the same fields"))
    }

    /// The definitions that a read of the whole value takes.
    pub(super) fn definitions(&self) -> Definitions<'_> {
        let own = self.value_type();
        let unnamed = match own.holds_unnamed() {
            true => self.unnamed(),
            false => HashMap::new(),
        };
        Definitions { own, unnamed }
    }

    /// `(value, declarations, syntax) -> lines`: a line on each type of the value that
    /// `docs` declares otherwise, or not at all, as the message of a read states it: the
    /// value's own type, and each type of a value within it that its definition does not
    /// name.
    pub fn declaration_lines(&self, docs: &Snapshot, s: &dyn Syntax) -> Vec<String> {
        let own = self.value_type();
        let mut within: Vec<ValueType> = match own.holds_unnamed() {
            true => self.unnamed().into_values().collect(),
            false => Vec::new(),
        };
        within.retain(|t| own.find(t.name()).is_none());
        within.sort_by(|a, b| a.name().cmp(b.name()));
        let line = |ty: &ValueType| {
            let name = ty.name();
            let Some(registered) = docs.value_type(name) else {
                return Some(r8d::unregistered_line(name));
            };
            let ancestors: Vec<_> = ty.ancestors(name).iter().map(|q| q.to_string()).collect();
            let made = || Some(ty);
            let hash = registered.hash();
            let other = OtherDeclaration::of(name, &ancestors, ty.hash(), made, docs, hash, s)?;
            Some(format!("The value was {}.", other.what()))
        };
        std::iter::once(own)
            .chain(&within)
            .filter_map(line)
            .collect()
    }

    /// `(value, options) -> text`: the print of the value, its type and then a line for
    /// each field, a nested value's fields under it. The content of a `sensitive` field
    /// is withheld.
    pub fn layout(&self, options: &LayoutOptions) -> Text {
        let name = self.value_type().name();
        let view = OwnedView::of_value(self);
        crate::layout::layout(view, name, &self.definitions(), options)
    }

    /// `(value, sensitive, settings) -> hash`: the content hash, `sha256:<hex>`, by the type and the
    /// fields, which every host gives an equal value ([`content_hash()`]). It reads the
    /// threads of `settings`. The hash of a value that holds a sensitive field or column is
    /// refused, with its name, unless `sensitive` includes it.
    pub fn content_hash(
        &self,
        sensitive: SensitiveMode,
        settings: &Settings,
    ) -> Result<String, Sensitive> {
        let docs = &self.definitions();
        let options = HashOptions {
            threads: settings.threads,
            declaration_hash: Some(&|q| docs.hash(q)),
            sensitive,
            ..HashOptions::default()
        };
        let name = self.value_type().name();
        content_hash(OwnedView::of_value(self), name, docs, &options)
    }

    /// `(value, path, overwrite) -> size`: writes the value with its declaration as the
    /// `.r8d` file `path`, which [`Cell::from_file()`] and every host read, and gives the
    /// size of the file in bytes, as [`crate::table::owned::Table::write_file()`] does it.
    pub fn write_file(&self, path: &Path, overwrite: bool) -> Result<u64, Error> {
        let (view, docs) = (OwnedView::of_value(self), &self.definitions());
        r8d::write_file(path, view, self.value_type().name(), docs, overwrite)
            .map_err(|e| Error::not_written(e, path))
    }
}

/// The definitions of a value's type, and those of the types of the values within it that
/// its type does not name. A name that both hold is the type's own.
pub(super) struct Definitions<'a> {
    own: &'a ValueType,
    unnamed: HashMap<QualifiedName, ValueType>,
}

impl Definitions<'_> {
    fn holding(&self, name: &QualifiedName) -> Option<&ValueType> {
        if self.own.find(name).is_some() {
            return Some(self.own);
        }
        let exact = self.unnamed.get(name);
        exact.or_else(|| self.unnamed.values().find(|t| t.find(name).is_some()))
    }

    fn hash(&self, name: &QualifiedName) -> Digest {
        let held = self.holding(name).and_then(|t| t.hash_of(name));
        held.unwrap_or_else(|| crate::identity::declaration_hash(name, self))
    }
}

impl TypeLookup for Definitions<'_> {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        self.holding(name)?.find(name)
    }

    fn compiled(&self, name: &QualifiedName) -> Option<&CompiledType> {
        self.holding(name)?.compiled(name)
    }
}

impl PartialEq for OwnedValue {
    fn eq(&self, other: &OwnedValue) -> bool {
        let [a, b] = [self, other].map(OwnedView::of_value);
        self.is_shared(other)
            || (self.has_type_of(other)
                && equal_access(self.value_type().name(), a, b, &self.definitions()))
    }
}

impl OwnedValue {
    fn has_type_of(&self, other: &OwnedValue) -> bool {
        self.value_type().is_same(other.value_type()) && self.0.variant == other.0.variant
    }

    /// Whether the values are equal where two missing values are equal whatever their
    /// reasons ([`equal_access_but_reasons()`]), so that a `NaN` equals a missing value.
    /// Two such values can have two content hashes.
    pub fn equal_but_reasons(&self, other: &OwnedValue) -> bool {
        let [a, b] = [self, other].map(OwnedView::of_value);
        self.is_shared(other)
            || (self.has_type_of(other)
                && equal_access_but_reasons(self.value_type().name(), a, b, &self.definitions()))
    }
}

impl fmt::Debug for OwnedValue {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "a value of `{}`", self.value_type().name())
    }
}
