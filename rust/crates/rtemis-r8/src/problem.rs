//! The parts of a validation problem, from which each host writes its
//! message: the path as typed segments, the requirement or fact, the value
//! found, and the nearest name. The wording lives here, once; a host
//! supplies the subject and its literals in its own syntax, so every host
//! reads the same.

use crate::metadata::factor_words;
use crate::rules::Shown;

pub mod action;
pub mod kind;
mod python;
pub mod r;
mod r8;

pub use kind::{ValueForm, ValueKind, ValueRelation};

/// The name that the host `host`, by its language's name, gives the function of
/// the qualified name `qualified`: R's ([`r::r_function`], `r8map` for
/// `R8::map`) where the host is R, and the name within the namespace for any
/// other host. A name without a namespace, such as a host's own function, is
/// the name given. Data names R8's functions by their qualified names, and text
/// for a person writes them through this function.
pub fn function_as(qualified: &str, host: &str) -> String {
    if host.eq_ignore_ascii_case("r") {
        return r::r_function(qualified);
    }
    qualified
        .rsplit_once("::")
        .map_or(qualified, |(_, name)| name)
        .to_string()
}
pub use python::{Annotation, PythonSyntax, annotation, class_name, column_annotation};
pub use r::RSyntax;
pub use r8::R8Syntax;

/// The number of allowed values a message lists before it counts the rest.
pub const LISTED: usize = 5;

/// The most values that a suggested call holds ([`crate::diagnostic::call::suggested`]):
/// a call of more is no suggestion, since a suggestion is code to run, written
/// in full.
pub const SUGGESTED: usize = 50;

/// The most names that a message lists in one list: an unknown name's
/// message lists every name where there are at most this many, and
/// [`listed_names`] lists the first ones and the number of the others.
pub const LISTED_NAMES: usize = 5;

/// A number in its shortest decimal form that reads back exactly, as a
/// message writes a bound or an allowed value, and `Inf` or `-Inf`.
pub fn number_text(x: f64) -> String {
    match x {
        f64::INFINITY => "Inf".to_string(),
        f64::NEG_INFINITY => "-Inf".to_string(),
        x => crate::emit::number_text(x),
    }
}

/// One step of a problem's path.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Segment {
    /// A field of a struct or an enum value.
    Field(String),
    /// A key of a `btree_map()` or of a semi-structured map, and the position of
    /// its entry from 0, `None` for a key that a rule names.
    Key(String, Option<u64>),
    /// A column of a table.
    Column(String),
    /// An element of a vector, a table column, or an `index_map()`, at its
    /// position from 0, and how its sequence holds the elements.
    Element(u64, Held),
    /// A part of a value's JSON form that the host writes another way, such
    /// as `/levels` or `/shape`, with its JSON Pointer suffix.
    Form(String),
}

/// How a sequence holds its elements, which decides how a host writes the
/// path to one: R writes an element of an array of unboxed values `w[3]` and
/// any other element `ps[[2]]`; Python writes both `w[2]`; a JSON Pointer
/// writes both `/w/2`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Held {
    /// In one array of unboxed values: a vector of scalars, the codes of a
    /// factor, its levels, the dimensions of a matrix, and a table column of
    /// scalars.
    Unboxed,
    /// Each as a value of its own: a vector of structs, of vectors, of maps,
    /// or of semi-structured values, an item of a map, and a list column.
    Boxed,
}

impl Held {
    /// How a vector whose element type is `element` holds its elements:
    /// unboxed for a scalar type and an option of one, boxed for any other.
    pub fn of_element(element: &crate::ir::FieldType) -> Held {
        let inner = match element {
            crate::ir::FieldType::Option { inner, .. } => inner.as_ref(),
            other => other,
        };
        if inner.is_scalar() {
            Held::Unboxed
        } else {
            Held::Boxed
        }
    }

    /// How a table column of the type `ty` holds its cells: as a vector of
    /// `ty`'s elements, and unboxed for a factor, whose cells are its codes.
    pub fn of_column(ty: &crate::ir::FieldType) -> Held {
        let inner = match ty {
            crate::ir::FieldType::Option { inner, .. } => inner.as_ref(),
            other => other,
        };
        if inner.factor_parts().is_some() {
            Held::Unboxed
        } else {
            Held::of_element(ty)
        }
    }
}

/// `name` as a token of a JSON Pointer (RFC 6901): `~` as `~0` and `/` as
/// `~1`.
pub fn pointer_token(name: &str) -> String {
    name.replace('~', "~0").replace('/', "~1")
}

/// The JSON Pointer of a path.
pub fn pointer(segments: &[Segment]) -> String {
    let esc = pointer_token;
    let mut out = String::new();
    for s in segments {
        match s {
            Segment::Field(k) | Segment::Key(k, _) | Segment::Column(k) => {
                out.push('/');
                out.push_str(&esc(k));
            }
            Segment::Element(i, _) => {
                out.push('/');
                out.push_str(&i.to_string());
            }
            Segment::Form(suffix) => out.push_str(suffix),
        }
    }
    out
}

/// A literal of a requirement: a bound, an allowed value, or a name.
#[derive(Debug, Clone, PartialEq)]
pub enum Lit {
    /// A number.
    Num(f64),
    /// A string.
    Str(String),
}

// The numbers of a declaration are finite, so equality is reflexive.
impl Eq for Lit {}

/// The stored form that a type declares for its values, where the form held
/// keeps the same values ([`Problem::Stored`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StoredForm {
    /// Integers.
    Integers,
    /// Doubles.
    Doubles,
    /// The codes and the levels of a factor.
    Factor,
}

impl StoredForm {
    /// The form as a message names it.
    pub fn noun(self) -> &'static str {
        match self {
            StoredForm::Integers => "integers",
            StoredForm::Doubles => "doubles",
            StoredForm::Factor => "a factor",
        }
    }
}

/// What a value fails: a requirement it must meet, or a fact about it.
#[derive(Debug, Clone, PartialEq)]
pub enum Problem {
    /// At least the bound.
    AtLeast(Lit),
    /// Above the bound.
    Above(Lit),
    /// At most the bound.
    AtMost(Lit),
    /// Below the bound.
    Below(Lit),
    /// An integer in R's range.
    IntegerRange {
        /// Whether the integer is a number of a value of
        /// `type_semi_structured()`, where a double of the same value reads
        /// as a number ([`action::HostAction::IntegerAsDouble`]).
        semi_structured: bool,
    },
    /// A position, from the host's base ([`Syntax::base`]).
    Position,
    /// A position from the host's base to [`crate::access::MAX_POSITION`]
    /// in the host's convention.
    PositionRange,
    /// A number, which `NaN` is not.
    Number,
    /// One of the allowed values, of which `total` exist.
    OneOf {
        /// The first allowed values, at most [`LISTED`].
        values: Vec<Lit>,
        /// The number of allowed values.
        total: usize,
    },
    /// One of a factor's levels, of which `total` exist.
    Level {
        /// The first levels, at most [`LISTED`].
        levels: Vec<Lit>,
        /// The number of levels.
        total: usize,
    },
    /// A variant of the enum `of`.
    Variant {
        /// The enum's qualified name.
        of: String,
        /// The first variants, at most [`LISTED`].
        variants: Vec<Lit>,
        /// The number of variants.
        total: usize,
    },
    /// A match of the regular expression.
    Pattern(String),
    /// A length of at least the bound.
    LengthAtLeast(u64),
    /// A length of at most the bound.
    LengthAtMost(u64),
    /// A string without U+0000.
    NoNul,
    /// A text of the form described, in which a document writes a date or a
    /// date-time.
    TextForm(String),
    /// A date in the years 0000 to 9999.
    DateRange,
    /// A date-time in R8's range.
    DateTimeRange,
    /// A civil date-time in R8's range, that of a date-time read as a civil
    /// reading.
    CivilDatetimeRange,
    /// A date-time of the zone of its type: a stated zone, or unset (`None`).
    Zone(Option<String>),
    /// A date-time in a zone that the bundled IANA database names, or in an
    /// unset zone (`zone_unknown`).
    KnownZone {
        /// The database's name nearest to the zone found, which the repairs
        /// of a host name (`diagnostic::relations::zone_repairs()`); `None`
        /// where no name is near.
        nearest: Option<String>,
    },
    /// A column in the unit that a table type declares for it, or without a
    /// unit (`unit_differs`).
    Unit(String),
    /// The declared dimensions.
    Dims(Vec<u64>),
    /// One cell per row of a table of `rows` rows.
    Cells(u64),
    /// A code from 1 to the number of levels.
    Code(u64),
    /// A value, not a missing one, as the type `.0` requires: a field, an
    /// argument, a result, a cell, or an element of a type other than
    /// an option, worded by [`present_text`].
    Present(Box<crate::ir::FieldType>),
    /// A code of one of the levels of a factor, not the missing code, which
    /// the factor type admits with `allow_missing = TRUE` ([`missing_code_remedy`]).
    PresentCode,
    /// A value of the kind `kind`, named in the words of the form in which it
    /// was read, or in R8's words where `form` is `None`
    /// ([`ValueKind::noun`]): a double is "a numeric vector" in an R object
    /// and "a number" in a JSON document.
    Kind {
        /// The kind expected.
        kind: ValueKind,
        /// The form in which the value was read.
        form: Option<ValueForm>,
    },
    /// A value of the named type `of`: "a value of `T`", and "a `T` object" in
    /// a JSON document; `relation`, how the R object found relates to a value
    /// of `of`, which the expectation states after it.
    ValueOf {
        /// The type's qualified name.
        of: crate::name::QualifiedName,
        /// The form in which the value was read.
        form: Option<ValueForm>,
        /// How the R object found relates to a value of `of`.
        relation: Option<ValueRelation>,
    },
    /// A string that names a variant of the enum, the JSON form of a value of
    /// an enum whose variants are all units.
    VariantName(crate::name::QualifiedName),
    /// A value of the type, which a missing value lacks (`missing_value`).
    Type(Box<crate::ir::FieldType>),
    /// A value of an R8 type that implements the trait (`not_implementor`),
    /// named with the trait's plain phrase where R8 has one
    /// ([`crate::diagnostic::facts::implementor_expected`]).
    Implementor(crate::name::QualifiedName),
    /// A value of the struct or of a struct that extends it (`not_subtype`).
    SubtypeOf(crate::name::QualifiedName),
    /// A whole number given for an integer (`not_integer`).
    WholeNumber,
    /// A whole number of days, the double of R's `Date` (`date_fraction`).
    WholeDays,
    /// A whole number of microseconds, the double of R's civil date-time
    /// (`invalid_civil_datetime`).
    WholeMicroseconds,
    /// A column or a field stored in the form that its type declares
    /// ([`crate::validate::Change::problem`]).
    Stored(StoredForm),
    /// A factor of at least one level (`factor_no_levels`).
    AtLeastOneLevel,
    /// Date-times in one zone, which the vector of a map's values holds
    /// (`zones_differ`).
    OneZone,
    /// Date-times in one zone, which a sequence holds (`zones_differ`).
    OneZoneVector,
    /// An object of the host's class (`type_host()`), the class written as a
    /// literal of the host.
    HostClass {
        /// The class's name.
        class: String,
        /// The package that defines it, where the check compares it.
        package: Option<String>,
    },
    /// One value, as a scalar field holds; the field's type where the check
    /// knows it, whose vector a message suggests for several values.
    OneValue(Option<Box<crate::ir::FieldType>>),
    /// A value of `type_semi_structured()` in one of the host's forms of its seven
    /// kinds, `forms`, as the host's view states them (`not_semi_structured`);
    /// `vector`, whether the value found is an atomic vector of a length
    /// other than one, whose list of items a message suggests
    /// ([`action::HostAction::VectorAsList`]).
    SemiStructured {
        /// The host's forms of the seven kinds.
        forms: String,
        /// Whether the value found is an atomic vector of a length other than
        /// one.
        vector: bool,
    },
    /// A computed column of the type of the column it replaces, `held`, where
    /// the computation gives a column of the type `computed`; a message
    /// suggests an expression of `held` or `computed` stated with
    /// `calc(type = )`.
    ColumnType {
        /// The type of the column replaced.
        held: Box<crate::ir::FieldType>,
        /// The type of the computed column.
        computed: Box<crate::ir::FieldType>,
        /// The one integer constant that computes the column, which marks its
        /// kind, as R's `1L` does; the message suggests `calc(1)`.
        integer: Option<i32>,
        /// Whether the levels of both types are withheld, as those of a
        /// column that the table's type marks `sensitive`.
        sensitive: bool,
    },
    /// A value that carries the attributes, which its type does not hold,
    /// with whether the value without them holds the same values.
    Attributes(crate::access::HostAttributes),
    /// A value of the struct, the enum, or the table type `ty` whose host form
    /// carries attributes or bits beyond those of R8's values of the type
    /// ([`crate::validate::value_attributes_error`]): its suggestion removes
    /// them with `r8conform(remove_attributes = TRUE)` or the host's own
    /// statements ([`action::HostAction::RemoveAttributes`]).
    ValueAttributes {
        /// The attributes and the bits.
        found: crate::access::HostAttributes,
        /// The value's type.
        ty: crate::name::QualifiedName,
    },
    /// A map key that is not empty.
    NonEmptyKey,
    /// A file, read with the secondary files or in the format that its type states.
    File(Box<crate::file_value::FileProblem>),
    /// A required field, column, or argument is absent; `na` where a field's
    /// type admits a missing value, so that a default of one would let a value
    /// leave the field out.
    Required {
        /// Whether a default of a missing value makes the field one that a
        /// value may leave out.
        na: bool,
    },
    /// A name that is not a field of `of`; `names` lists the fields when
    /// there are at most [`LISTED_NAMES`].
    UnknownField {
        /// The type's qualified name.
        of: String,
        /// The fields, when few.
        names: Vec<String>,
    },
    /// A member of a record of `of` that follows the member `after`, which
    /// `of` declares after it: a typed literal holds a record's members in
    /// declared order.
    MemberOutOfOrder {
        /// The type's qualified name.
        of: String,
        /// The member before it, which `of` declares after it.
        after: String,
    },
    /// A member that a record of `of` holds twice.
    RepeatedMember {
        /// The type's qualified name.
        of: String,
    },
    /// A value of a table or a sparse matrix, the type `ty`, within the
    /// member `member` of a value of `of` that a holder of a type declared in
    /// Rust holds (`SubtypeOf`, `ImplementorOf`), whose typed form holds
    /// neither.
    HolderMemberTypeUnsupported {
        /// The qualified name of the held value's type.
        of: String,
        /// The member of `of` that holds the value.
        member: String,
        /// The notation of the value's type, `type_table()` or
        /// `type_sparse_matrix()`.
        ty: String,
    },
    /// A column that the table's type, which takes no others, does not declare.
    UnknownColumn {
        /// The declared columns, when there are at most [`LISTED_NAMES`].
        names: Vec<String>,
    },
    /// An element or a key that repeats an earlier one, at `first`.
    Repeats {
        /// The earlier element's path.
        first: Vec<Segment>,
    },
    /// An element or a cell whose value, the value found, an earlier one
    /// holds.
    RepeatedValue,
    /// A type the lookup does not hold.
    UnknownType(String),
    /// A value that names no type, or no implementor of its trait.
    UnnamedType(crate::rules::ImplementorError),
    /// A problem of a value's form, as text.
    Text(String),
    /// A problem whose text quotes the content of a value, and the text that
    /// stands where that content is withheld.
    Quoted {
        /// The text.
        text: String,
        /// The text without the content.
        withheld: String,
    },
    /// A problem of a value's form, as a sentence of typed parts, such as the
    /// types that it names, which the host's syntax writes.
    Typed(crate::rules::fault::Phrase),
    /// More problems than a list of problems holds (`error_limit`), which
    /// holds the first [`ERROR_LIMIT`](crate::validate::ERROR_LIMIT).
    ErrorLimit {
        /// The number of problems found.
        total: u64,
        /// The number of problems that the list holds.
        listed: u64,
    },
    /// A factor of exactly the declared levels, in their order, of which
    /// `total` exist: a factor whose host form states other levels
    /// (`levels_order`, `levels_absent`, `levels_undeclared`).
    Levels {
        /// The first declared levels, at most [`LISTED`]; none where they are
        /// withheld ([`crate::validate::ValueError::withhold_levels()`]).
        levels: Vec<Lit>,
        /// The number of declared levels.
        total: usize,
        /// Whether the factor is ordered, its levels' order its order
        /// relation.
        ordered: bool,
    },
    /// A date-time of a whole number of microseconds (`not_microsecond`).
    Microsecond,
    /// A map whose only name is `name`, which R8's JSON form reads as another
    /// value (`map_name_reserved`): `$integer`, the name of the JSON form of
    /// an integer ([`crate::semi_structured::INTEGER_TAG`]). Its remedy is
    /// another name ([`reserved_name_remedy`]).
    ReservedName {
        /// The reserved name.
        name: String,
    },
    /// A rule of a table that does not compile over the table's columns
    /// (`rule_field`, `rule_type`, ...): its fault, whose sentence is the
    /// problem's.
    Rule(Box<crate::rules::Fault>),
    /// A rule that fails to evaluate over a value (`rule_error`,
    /// `computed_error`): its error, whose sentence is the problem's.
    Evaluation(Box<crate::rules::EvalError>),
}

// The numbers of a declaration's types are finite, so equality is reflexive.
impl Eq for Problem {}

/// What a missing value of the type `ty` is expected to be: the kind's noun
/// ([`scalar_noun`], or `noun` where the reader names it), `in every <every>`
/// for the cells of a column (`row`) or the elements of a vector (`element`),
/// and the type that requires it in the syntax `s`: "a number in every row, as
/// type_double() requires".
pub fn present_text(
    ty: &crate::ir::FieldType,
    noun: Option<&str>,
    every: Option<&str>,
    s: &dyn Syntax,
) -> String {
    let mut out = present_value(ty, noun, every, s);
    if let Some(t) = required_type(ty, s) {
        out.push_str(", as ");
        out.push_str(&t);
        out.push_str(" requires");
    }
    out
}

/// The requirement of [`present_text`] without the type that requires it: "a
/// number in every row".
pub(crate) fn present_value(
    ty: &crate::ir::FieldType,
    noun: Option<&str>,
    every: Option<&str>,
    s: &dyn Syntax,
) -> String {
    let noun = noun_in(noun.unwrap_or_else(|| scalar_noun(ty)), s);
    match every {
        Some(e) => format!("{noun} in every {e}"),
        None => noun.to_string(),
    }
}

/// The type `ty` as [`present_text`] names it: the one-line text of its call
/// in the syntax `s`, such as `type_double()`, a factor of more than
/// [`LISTED`] levels with its first [`LISTED`] and `and n more`; the text of the type,
/// `double`, where the syntax has one.
fn required_type(ty: &crate::ir::FieldType, s: &dyn Syntax) -> Option<String> {
    let call = crate::diagnostic::call::field_type(ty)?;
    Some(match s.has_type_text() {
        true => crate::ir::notation::notation(ty, s),
        false => s.call_line(&call),
    })
}

/// The noun of one logical value, which [`noun_in`] writes in a host's words.
pub(crate) const LOGICAL_NOUN: &str = "TRUE or FALSE";
/// The noun of one integer.
pub(crate) const INTEGER_NOUN: &str = "an integer";
/// The noun of one double.
pub(crate) const NUMBER_NOUN: &str = "a number";
/// The noun of one text.
pub(crate) const STRING_NOUN: &str = "a string";
/// The noun of one date.
pub(crate) const DATE_NOUN: &str = "a date";

/// `(noun, syntax) -> noun`: the noun of a scalar ([`scalar_noun`]) in the syntax
/// `s`: that of a logical value by the host's literals ([`Syntax::logical_noun`]),
/// and every other one as it is.
fn noun_in<'a>(noun: &'a str, s: &dyn Syntax) -> &'a str {
    match noun {
        LOGICAL_NOUN => s.logical_noun(),
        noun => noun,
    }
}

/// The noun of one value of the type `ty`, with its article: "a number" of a
/// double, "TRUE or FALSE" of a logical, "a level" of a factor, and "a value"
/// of a type of several values.
pub fn scalar_noun(ty: &crate::ir::FieldType) -> &'static str {
    use crate::ir::FieldType as T;
    match ty {
        T::Logical => LOGICAL_NOUN,
        T::Integer(_) => INTEGER_NOUN,
        T::Position => "a position",
        T::Double(_) => NUMBER_NOUN,
        T::Character(_) => STRING_NOUN,
        T::Date => DATE_NOUN,
        T::Posixct { .. } | T::PosixctOpen { .. } => "a date-time",
        T::CivilDatetime => "a civil date-time",
        T::Factor { .. } | T::FactorOpen { .. } => "a level",
        T::Option { inner, .. } => scalar_noun(inner),
        _ => "a value",
    }
}

/// The values that the atomic type `ty` admits, in the words of the problems
/// of a value of it: "one of \"r\" or \"rust\"", "a number above 0 and at most
/// 1", "a string that matches \"^a\"", or the kind's noun ([`scalar_noun`]);
/// "a file" and "a directory" of a type of one, which states its format apart;
/// `None` for a type of another shape.
fn admitted_words(ty: &crate::ir::FieldType, s: &dyn Syntax) -> Option<String> {
    use crate::ir::FieldType as T;
    let num = |x: f64| Lit::Num(x);
    let stated = |p: &Problem| Some(p.requirement(s)?.trim_start_matches("be ").to_string());
    let (values, limits): (Option<Vec<Lit>>, Vec<Problem>) = match ty {
        T::Integer(t) => (
            (t.values.as_ref()).map(|v| v.iter().map(|x| num(f64::from(*x))).collect()),
            (t.min
                .map(|x| Problem::AtLeast(num(f64::from(x))))
                .into_iter())
            .chain(t.max.map(|x| Problem::AtMost(num(f64::from(x)))))
            .collect(),
        ),
        T::Double(t) => (
            (t.values.as_ref()).map(|v| v.iter().map(|x| num(*x)).collect()),
            (t.min().map(|x| Problem::AtLeast(num(x))).into_iter())
                .chain(t.exclusive_min().map(|x| Problem::Above(num(x))))
                .chain(t.max().map(|x| Problem::AtMost(num(x))))
                .chain(t.exclusive_max().map(|x| Problem::Below(num(x))))
                .collect(),
        ),
        T::Character(t) => (
            (t.values.as_ref()).map(|v| v.iter().map(|x| Lit::Str(x.to_string())).collect()),
            (t.pattern.iter().map(|p| Problem::Pattern(p.to_string()))).collect(),
        ),
        T::Position => return stated(&Problem::Position),
        T::File { .. } => return Some("a file".to_string()),
        T::Directory { .. } => return Some("a directory".to_string()),
        T::Posixct { zone, .. } => {
            return stated(&Problem::Zone(zone.as_ref().map(|z| z.to_string())));
        }
        t if t.is_scalar() => (None, Vec::new()),
        _ => return None,
    };
    let noun = match &values {
        Some(v) => {
            let (values, total) = listed_values(v);
            format!("one of {}", one_of(&values, total, &|x| s.lit(x)))
        }
        None => noun_in(scalar_noun(ty), s).to_string(),
    };
    if let [p @ Problem::Pattern(_)] = &limits[..] {
        return p.expected(Some(&noun), s);
    }
    let limits: Vec<String> = limits.iter().filter_map(stated).collect();
    Some(match (limits.is_empty(), values.is_some()) {
        (true, _) => noun,
        (false, false) => format!("{noun} {}", and_list(&limits)),
        (false, true) => format!("{noun} that is {}", and_list(&limits)),
    })
}

/// The remedy of [`Problem::PresentCode`] in the syntax `s`: the factor
/// type's argument that admits the missing code.
pub fn missing_code_remedy(s: &dyn Syntax) -> String {
    let on = crate::diagnostic::messages::named_argument(
        s,
        "allow_missing",
        &crate::diagnostic::call::logical(true),
    );
    format!("admit a missing code with `{on}` in the factor type")
}

/// The text `t` as a string literal of the host-neutral syntax, as a message
/// of a declaration (`DeclError::message`) and of a file writes it.
pub(crate) fn neutral_string(t: &str) -> String {
    Neutral.lit(&Lit::Str(t.to_string()))
}

/// A date-time of the zone `zone` in the syntax `s`, the noun of
/// [`Shown::Zone`] and of [`Problem::Zone`]: "a date-time in the zone
/// \"UTC\"", or "a date-time whose zone is unset" for `None`, with the host's own
/// zone of such a date-time ([`Syntax::unset_zone`]).
pub(crate) fn zone_found(zone: Option<&str>, s: &dyn Syntax) -> String {
    match zone {
        Some(z) => format!(
            "a date-time in the zone {}",
            s.lit(&Lit::Str(z.to_string()))
        ),
        None => match s.unset_zone() {
            Some(z) => format!("a date-time in `{z}`, an unset zone"),
            None => "a date-time whose zone is unset".to_string(),
        },
    }
}

/// The phrase of a value found that names a zone or a unit, each a string
/// literal of the syntax `s`: [`Shown::Zone`], [`Shown::Zones`], and
/// [`Shown::Unit`]; empty for another value.
pub(crate) fn found_phrase(x: &Shown, s: &dyn Syntax) -> String {
    let lit = |t: &str| s.lit(&Lit::Str(t.to_string()));
    let zone = |z: &Option<String>| match z {
        Some(z) => format!("the zone {}", lit(z)),
        None => match s.unset_zone() {
            Some(z) => format!("`{z}`, an unset zone"),
            None => "an unset zone".to_string(),
        },
    };
    match x {
        Shown::Zone(z) => zone_found(z.as_deref(), s),
        Shown::Zones(z) => format!("date-times in {} and in {}", zone(&z[0]), zone(&z[1])),
        Shown::Unit(u) => format!("a column in {}", lit(u)),
        _ => String::new(),
    }
}

/// `(found, syntax) -> text`: the fact of [`Problem::RepeatedValue`] of the
/// value `found`: `"a" appears more than once`.
pub(crate) fn repeated_value_text(found: Option<&Shown>, s: &dyn Syntax) -> String {
    let value = found.map_or_else(|| "a value".to_string(), |f| s.shown(f));
    format!("{value} appears more than once")
}

/// `(segments, bool) -> segments`: a path in which each entry of a map is at its
/// position where `hidden` withholds the content of values, its name included.
/// A key that a rule names stays.
pub fn positioned(segments: &[Segment], hidden: bool) -> Vec<Segment> {
    let position = |s: &Segment| match s {
        Segment::Key(_, Some(i)) if hidden => Segment::Element(*i, Held::Boxed),
        s => s.clone(),
    };
    segments.iter().map(position).collect()
}

/// An object of the S4 class `class`, a literal of the host, that `package`
/// defines, as a message names what a field takes and what it was given.
pub fn s4_object_text(class: &str, package: &str) -> String {
    format!("an object of the S4 class {class} of the package `{package}`")
}

impl Problem {
    /// Puts the text without the content in the place of a text that quotes it.
    pub(crate) fn withhold(&mut self) {
        match self {
            Problem::Quoted { text, withheld } => text.clone_from(withheld),
            Problem::File(p) => p.withhold(),
            _ => {}
        }
    }
}

/// `(text, withheld, syntax) -> text`: the text of a [`Problem::Quoted`].
pub(crate) fn quoted<'t>(text: &'t str, withheld: &'t str, s: &dyn Syntax) -> &'t str {
    if hides_content(s) { withheld } else { text }
}

/// The clause that names the nearest `what`, the name or the value `quoted`.
fn nearest_text(what: &str, quoted: String) -> String {
    format!("; the nearest {what} is {quoted}")
}

/// The remedy of [`Problem::ReservedName`] of the reserved name `name`.
pub fn reserved_name_remedy(name: &str) -> String {
    format!("give the member a name other than `{name}`")
}

/// A map whose names are other than `name` alone, the phrase of
/// [`Problem::ReservedName`].
fn reserved_map(name: &str) -> String {
    format!("a map whose names are not `{name}` alone, which R8's JSON form reads as an integer")
}

/// An order of names that a type holds.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NameOrder {
    /// By Unicode code point, the order of the names of a `type_btree_map()`
    /// and of each map of a `type_semi_structured()` value.
    CodePoint,
}

impl NameOrder {
    /// The unit by which the order sorts names: "code point".
    pub fn unit(self) -> &'static str {
        match self {
            NameOrder::CodePoint => "code point",
        }
    }
}

/// The levels of a factor in their order: separated by commas, or by `<` for
/// an ordered factor, the first of `total` followed by the number of the rest.
pub fn levels_text(
    levels: &[Lit],
    total: usize,
    ordered: bool,
    lit: &dyn Fn(&Lit) -> String,
) -> String {
    let items: Vec<String> = levels.iter().map(lit).collect();
    let joined = items.join(if ordered { " < " } else { ", " });
    if total > items.len() {
        format!("{joined}, {}", more(total - items.len()))
    } else {
        joined
    }
}

/// The levels of a [`Problem::Level`]: `the levels "a" or "b"`, or their
/// number where none is listed.
fn level_set(levels: &[Lit], total: usize, lit: &dyn Fn(&Lit) -> String) -> String {
    if levels.is_empty() {
        return own_levels(total);
    }
    format!("the levels {}", one_of(levels, total, lit))
}

/// The levels of a table's own column, withheld: `the column's 2 levels`.
fn own_levels(total: usize) -> String {
    let n = crate::message::pluralize(total as u64, "level", "levels");
    format!("the column's {n}")
}

/// Whether `s` hides the content of values, as [`ValuesHidden`] does.
pub fn hides_content(s: &dyn Syntax) -> bool {
    s.hides(&Shown::Bool(true))
}

/// The host-neutral syntax, which hides the content of values where `s` does.
pub fn neutral_of(s: &dyn Syntax) -> ValuesHidden<'static> {
    ValuesHidden {
        syntax: &Neutral,
        hidden: hides_content(s),
    }
}

/// The levels of a factor as a refusal of a table lists them: `the levels "a"
/// and "b"`, or their number, `2 levels`, where `hidden` withholds them, since
/// the levels of a column may come from its data.
pub fn column_levels<S: AsRef<str> + Clone>(levels: &[S], hidden: bool) -> String {
    let (shown, n) = listed_values(levels);
    if hidden {
        return crate::message::pluralize(n as u64, "level", "levels");
    }
    let text = |l: &S| Neutral.lit(&Lit::Str(l.as_ref().to_string()));
    let mut items: Vec<String> = shown.iter().map(text).collect();
    if n > items.len() {
        items.push(others(n - items.len()));
    }
    format!("the levels {}", and_list(&items))
}

/// The parts of `values` that a message lists, and their number: the first
/// [`LISTED`], and also the last where it is the one other.
pub fn listed_values<T: Clone>(values: &[T]) -> (Vec<T>, usize) {
    let shown = match values.len() {
        n if n == LISTED + 1 => n,
        _ => LISTED,
    };
    (values.iter().take(shown).cloned().collect(), values.len())
}

/// Items separated by commas, the last after the conjunction `conj`, with a
/// comma before it where there are three or more (the serial comma).
pub fn series(items: &[String], conj: &str) -> String {
    match items {
        [] => String::new(),
        [a] => a.clone(),
        [a, b] => format!("{a} {conj} {b}"),
        _ => format!(
            "{}, {conj} {}",
            items[..items.len() - 1].join(", "),
            items[items.len() - 1]
        ),
    }
}

/// Names each in backticks, as a [`series`] after the conjunction `conjunction`:
/// `` `a` ``, `` `a` or `b` ``, and `` `a`, `b`, and `c` ``.
pub fn name_series<'a>(names: impl IntoIterator<Item = &'a str>, conjunction: &str) -> String {
    let names: Vec<String> = names.into_iter().map(|n| format!("`{n}`")).collect();
    series(&names, conjunction)
}

/// An attribute as a message names it: `"names"`, or `"names" of "dimnames"`
/// for an attribute of an attribute; a bit of the host's object, `S4 bit`.
pub fn attribute_text(a: &crate::access::HostAttribute, s: &dyn Syntax) -> String {
    if a.bit {
        return format!("{} bit", a.name);
    }
    let name = s.lit(&Lit::Str(a.name.clone()));
    match &a.of {
        Some(of) => format!("{name} of {}", s.lit(&Lit::Str(of.clone()))),
        None => name,
    }
}

/// Attributes and bits of the host's object as a message names them, with
/// the article: `the attribute "label"`, `the attributes "a" and "b"`, `the
/// S4 bit`, `the attribute "label" and the S4 bit`, and `the attributes "a"
/// and "b", and the S4 bit`.
pub fn attributes_phrase(found: &[crate::access::HostAttribute], s: &dyn Syntax) -> String {
    let names: Vec<String> = found
        .iter()
        .filter(|a| !a.bit)
        .map(|a| attribute_text(a, s))
        .collect();
    let mut parts = match names.len() {
        0 => Vec::new(),
        1 => vec![format!("the attribute {}", names[0])],
        _ => vec![format!("the attributes {}", and_list(&names))],
    };
    parts.extend(
        found
            .iter()
            .filter(|a| a.bit)
            .map(|a| format!("the {}", attribute_text(a, s))),
    );
    match parts.as_slice() {
        // A list of attributes, which holds its own conjunction, is set off by
        // a comma.
        [a, b] if names.len() > 1 => format!("{a}, and {b}"),
        _ => and_list(&parts),
    }
}

/// A position from 0 in the core: of a row, an element, an item of a map, a
/// column, a dimension, or a rule among a table's rules. A host writes it in
/// its own convention, from [`Syntax::base`]: row 3 in R is row 2 in Python.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Position(pub u64);

impl Position {
    /// The position as the host counts it.
    pub fn number(self, s: &dyn Syntax) -> u64 {
        self.0 + s.base()
    }

    /// The position as the host writes it.
    pub fn text(self, s: &dyn Syntax) -> String {
        self.number(s).to_string()
    }
}

/// An ordinal, from 1 in every host: an argument's place in a call, a line of a
/// file, and a rule without an ID among its rules.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Ordinal(pub u64);

impl std::fmt::Display for Ordinal {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.0)
    }
}

/// The positions of `n` parts as the host counts them, with the negative
/// positions that count from the end: "from 1 to 150, or from -150 to -1" in
/// R; "no position" for none.
pub fn position_range(n: u64, s: &dyn Syntax) -> String {
    match n {
        0 => "no position".to_string(),
        n => format!(
            "from {} to {}, or from -{n} to -1",
            s.base(),
            n - 1 + s.base()
        ),
    }
}

/// Items separated by commas, the last after `and` ([`series`]).
pub fn and_list(items: &[String]) -> String {
    series(items, "and")
}

/// Items separated by commas, the last after `or` ([`series`]).
pub fn or_list(items: &[String]) -> String {
    series(items, "or")
}

/// The names `names`, as `s` writes each, as a message lists them: the first
/// [`LISTED_NAMES`], then the number of the others (`3 others`), for
/// [`and_list`] or an `or` list to join.
pub fn listed_names(names: &[String], s: &dyn Syntax) -> Vec<String> {
    listed(names, |n| s.name(n))
}

/// [`listed_names`] for the qualified names of declarations, each written as it
/// is.
pub(crate) fn listed_qualified(names: &[String]) -> Vec<String> {
    listed(names, |n| format!("`{n}`"))
}

/// `(name, is_held) -> name`: a name that the table does not hold for a column made from its
/// column `name`: `age_new`, then `age_new2`, and so on.
#[doc(hidden)]
pub fn free_name(name: &str, is_held: impl Fn(&str) -> bool) -> String {
    let first = format!("{name}_new");
    let mut numbered = (2..).map(|i: u64| format!("{first}{i}"));
    match is_held(&first) {
        true => numbered.find(|n| !is_held(n)).unwrap_or(first),
        false => first,
    }
}

fn listed(names: &[String], write: impl Fn(&String) -> String) -> Vec<String> {
    let mut items: Vec<String> = names.iter().take(LISTED_NAMES).map(write).collect();
    if names.len() > LISTED_NAMES {
        items.push(others(names.len() - LISTED_NAMES));
    }
    items
}

/// The count `n` of the items a list leaves out after the ones it writes:
/// `and 195 more`.
pub fn more(n: usize) -> String {
    format!("and {} more", crate::message::group_digits(n as u64))
}

/// The count of the items a list leaves out: `1 other`, `2 others`.
pub fn others(n: usize) -> String {
    if n == 1 {
        "1 other".to_string()
    } else {
        format!("{n} others")
    }
}

/// The allowed values of a message: all of them, or the first and the
/// number of the rest.
fn one_of(values: &[Lit], total: usize, lit: &dyn Fn(&Lit) -> String) -> String {
    let items: Vec<String> = values.iter().map(lit).collect();
    if total > items.len() {
        format!("{}, {}", items.join(", "), more(total - items.len()))
    } else {
        series(&items, "or")
    }
}

/// `(literal, type) -> text`: the text of a value of a named type within a
/// literal that [`Syntax::literal()`] writes; `None` refuses the literal.
pub type NamedText<'a> = &'a dyn Fn(&crate::ir::Literal, &crate::ir::FieldType) -> Option<String>;

/// How a host writes the parts of a message, its notation. A syntax error, a
/// mistake in the form of a text, is of the kind
/// [`crate::diagnostic::Kind::Syntax`].
pub trait Syntax: std::fmt::Debug {
    /// A path, as the subject of a sentence, quoted as code.
    fn path(&self, segments: &[Segment]) -> String;
    /// A literal.
    fn lit(&self, x: &Lit) -> String;
    /// A value found.
    fn shown(&self, x: &Shown) -> String;
    /// Whether the syntax hides the content of `x`, so that a message leaves
    /// out its clause "found" and its line `Received`: false but in
    /// [`ValuesHidden`].
    fn hides(&self, x: &Shown) -> bool {
        let _ = x;
        false
    }
    /// A field or column name, quoted as code.
    fn name(&self, n: &str) -> String;
    /// The number from which the host counts positions: 1 in R, 0 in Python
    /// and in the host-neutral syntax.
    fn base(&self) -> u64;
    /// The argument `name = value` of a call, outside it: `name` as the host writes a
    /// name of its code, and `value` as it writes a call.
    fn argument(&self, name: &str, value: &crate::diagnostic::call::CallExpr) -> String {
        let name = crate::diagnostic::call::variable(name);
        format!("{} = {}", self.call(&name), self.call(value))
    }
    /// The parameter `name` of the type `ty` as a declaration writes it, such as
    /// `cutoff = arg(type_double())` in R.
    fn parameter(&self, name: &str, ty: &crate::ir::FieldType) -> String {
        use crate::diagnostic::call;
        let ty = call::whole_type(ty).unwrap_or_else(|| call::source("..."));
        self.argument(name, &call::call("R8::arg", &[("", ty)]))
    }
    /// Whether the host writes the standard input of a program before `|>`, as
    /// r8's text does. Another host gives it as the argument `stdin`: its `|>`,
    /// where it has one, gives the first argument.
    fn pipes_programs(&self) -> bool {
        false
    }
    /// Whether the host shows the place of a refusal in the text of the declaration, as r8
    /// does. The refusal for another host names the step in its sentence.
    fn shows_place(&self) -> bool {
        false
    }
    /// A call, or a value of one, as the host writes it in code
    /// ([`crate::diagnostic::call`]).
    fn call(&self, e: &crate::diagnostic::call::CallExpr) -> String;
    /// `e` -> its one-line text in the host's syntax, which a message writes
    /// in its prose: a vector of more than [`LISTED`] items as its first
    /// [`LISTED`] and `and n more` ([`crate::diagnostic::call::Writer::write_line`]).
    fn call_line(&self, e: &crate::diagnostic::call::CallExpr) -> String;
    /// The function of the qualified name `qualified`, named in a sentence, as
    /// the host's code calls it, followed by `()`: in R, R8's
    /// functions by their names in R (`params()`, `type_dyn()`,
    /// `r8register()`), base R's by the bare name (`c()`), and another
    /// package's with its namespace (`S7::new_class()`); in the host-neutral
    /// syntax, the qualified name.
    fn function(&self, qualified: &str) -> String;
    /// The literal of the integer constant `i` of an expression of the rule
    /// dialect ([`crate::rules::text::text_in`]): `1L` in R, which R reads
    /// back as an integer, and `1` in the host-neutral syntax.
    fn integer(&self, i: i32) -> String;
    /// The double `x` of an expression of the rule dialect in a message or a
    /// print: in the host-neutral syntax its exact digits, always with a
    /// fraction or an exponent, `100.0`, `3e9`, `1e21`
    /// ([`crate::rules::text`]); in R at most 15 significant digits, `100`,
    /// `0.333333333333333` ([`r::r_double_shown`]).
    fn double(&self, x: f64) -> String;
    /// The literal of the double `x` in the source of a declaration, which the
    /// host's reader reads back as the double: in R the text of
    /// [`r::r_double`].
    fn source_double(&self, x: f64) -> String {
        self.double(x)
    }
    /// The literal of the string `s` of an expression of the rule dialect, in
    /// double quotes with the host's escapes: in the host-neutral syntax `\n`,
    /// `\r`, `\t`, `\\`, `\"`, `\0`, and `\u{...}`, the escapes of r8's text;
    /// in R the escapes of R's `print()` ([`r::r_string`]).
    fn string(&self, s: &str) -> String;
    /// `true` when the host's rule text writes `name`, a name of a field or a
    /// column, without backticks: in the host-neutral syntax an identifier of
    /// r8's text ([`crate::name::is_identifier`]), and in R a syntactic R
    /// name, `Sepal.Length` included ([`crate::name::is_syntactic_r_name`]).
    fn is_identifier(&self, name: &str) -> bool;
    /// The host's spelling of the operator `op` of the rule dialect in the
    /// form `form`, which the writer of rule text writes; `None` where the
    /// host writes `op` in no such form. The host-neutral syntax writes r8's
    /// spellings ([`rtemis_r8_parser::r8_spelling`]), `in`, `%`,
    /// `floor_div()`, `is_missing()`, and `and(a, b, c)`; R writes R's
    /// ([`crate::rules::spelling::r_spelling`]), `%in%`, `%%`, `%/%`,
    /// `is.na()`, and an operator of `rules::spelling::VARIADIC` of another
    /// count of operands than two by R's own name, `` `&&`(a, b, c) ``.
    fn spelling(
        &self,
        op: crate::ir::Operator,
        form: crate::rules::spelling::Form,
    ) -> Option<&'static str>;
    /// The notation of the host's rule text, which gives the forms that are
    /// not one operator's spelling: its constants, arrays, paths, `if`, the
    /// argument `na_rm`, and the parentheses of an operand
    /// ([`crate::rules::text::text_in`]).
    fn notation(&self) -> Notation;
    /// Whether the host has R8's function `qualified`, or the argument of one that
    /// parentheses name, as in `R8::read_table(recode_in)`. Where it lacks one that a
    /// message would name, the message says what else to do.
    fn has(&self, _qualified: &str) -> bool {
        true
    }
    /// Whether the host runs `call`, a suggested call: its functions and their arguments
    /// are the host's. A rendered message leaves out the suggestion of another.
    fn runs(&self, _call: &crate::diagnostic::call::CallExpr) -> bool {
        true
    }
    /// A template string of the parts `literals`, with the code `values[i]` between the
    /// braces after each but the last; `None` for a host without one.
    fn template(&self, _literals: &[String], _values: &[String]) -> Option<String> {
        None
    }
    /// The code that gives the date-time `t` the zone `zone`, or none where it is unset,
    /// at the same instant; `None` for a host whose suggestion the object given decides,
    /// as R's, and for one without such code.
    fn in_zone(&self, _t: &str, _zone: Option<&str>) -> Option<String> {
        None
    }
    /// The zone object of the host whose date-times have an unset zone, as Python's
    /// `timezone.utc`; `None` for a host without one.
    fn unset_zone(&self) -> Option<&'static str> {
        None
    }
    /// Whether the host writes a type as the text of r8 does, `string` and
    /// `Array<date>`, which reads back ([`crate::ir::type_text::print`]).
    fn has_type_text(&self) -> bool {
        false
    }
    /// The type of a vector of `items`, the notation of its elements' type.
    fn vector_of(&self, items: &str) -> String {
        format!("vector of {items}")
    }
    /// The missing value of an atomic type or a factor type, as the notation of
    /// a type names it after `or`: `NA` in R, and `missing` in the
    /// host-neutral syntax, as r8's rule text writes it.
    fn missing_value(&self) -> &'static str;
    /// The word that counts missing values in a problem's line: `` `NA` `` in
    /// R, "2 `NA` values at rows 4, 272", and `missing` in the host-neutral
    /// syntax.
    fn missing_word(&self) -> &'static str {
        "missing"
    }
    /// The code of a missing value, as a call gives one: `NA` in R, and `r8.missing` in
    /// Python.
    fn missing_code(&self) -> &'static str {
        self.missing_value()
    }
    /// The two values of a logical, as a requirement names them: "TRUE or
    /// FALSE" in R and by default, "True or False" in Python, and "true or false" in
    /// r8.
    fn logical_noun(&self) -> &'static str {
        LOGICAL_NOUN
    }
    /// The host's language, as a sentence names it after `in`: `R` in R, and
    /// `the host's language` in the host-neutral syntax, so that a message
    /// of a function of the host, such as `calc_host_function`, names the
    /// language of the host that raises it.
    fn host(&self) -> &'static str;
    /// A function written in the host's language, the example that a message
    /// of a refused function gives: `function(x = arg(type_double())) x` in
    /// R, and none in the host-neutral syntax.
    fn function_example(&self) -> Option<&'static str>;
    /// The code of the action `a`, in the host's language and on one line,
    /// which [`action::HostAction::text()`] joins to the action's words: R's
    /// code in R; `None` where the host has none, as in the host-neutral
    /// syntax, whose message words the action alone. Each host's match over
    /// the actions is exhaustive, so that each host decides each new action.
    fn action(&self, a: &action::HostAction) -> Option<String>;
    /// `(literal, type, named, is_source) -> text`: the literal `l` of the field
    /// type `ty` as the host writes it in code, such as a declaration's default;
    /// `None` where the host has no literal of it, which the caller writes
    /// another way. `named` writes a value of a named type, `l` itself or one
    /// that `l` holds. Where `is_source`, a double reads back as itself
    /// ([`Syntax::source_double`]), and otherwise it is as a message writes it
    /// ([`Syntax::double`]). The host-neutral syntax has none until the
    /// literals of r8-lang are decided.
    fn literal(
        &self,
        l: &crate::ir::Literal,
        ty: &crate::ir::FieldType,
        named: NamedText<'_>,
        is_source: bool,
    ) -> Option<String> {
        let _ = (l, ty, named, is_source);
        None
    }
}

/// The syntax `syntax`, which writes a value found by its kind alone, "a
/// number", where `hidden` holds, as `options(r8.show_values = FALSE)` asks. A
/// length, dimensions, a kind, a zone, a unit, and an absence stay
/// ([`Shown::content_noun`]), as does every part of a declaration.
#[derive(Debug)]
pub struct ValuesHidden<'a> {
    /// The host's syntax, or the host-neutral one.
    pub syntax: &'a dyn Syntax,
    /// Whether the content of a value is hidden.
    pub hidden: bool,
}

/// Implements each method listed of [`Syntax`] by the method of `syntax`.
macro_rules! by_syntax {
    ($($name:ident($($arg:ident: $ty:ty),*) -> $out:ty;)*) => {
        $(fn $name(&self, $($arg: $ty),*) -> $out {
            self.syntax.$name($($arg),*)
        })*
    };
}

impl Syntax for ValuesHidden<'_> {
    fn hides(&self, x: &Shown) -> bool {
        // A description stays, without the content that it quotes.
        self.hidden && x.content_noun().is_some() && !x.is_description()
    }
    fn shown(&self, x: &Shown) -> String {
        match (x, x.content_noun()) {
            (Shown::ColumnType(t), _) if self.hidden => {
                crate::ir::notation::column_notation(&t.0, true, self.syntax)
            }
            (_, Some(noun)) if self.hidden => noun.to_string(),
            _ => self.syntax.shown(x),
        }
    }
    fn path(&self, segments: &[Segment]) -> String {
        self.syntax.path(&positioned(segments, self.hidden))
    }
    by_syntax! {
        lit(x: &Lit) -> String;
        name(n: &str) -> String;
        pipes_programs() -> bool;
        base() -> u64;
        has(qualified: &str) -> bool;
        vector_of(items: &str) -> String;
        in_zone(t: &str, zone: Option<&str>) -> Option<String>;
        unset_zone() -> Option<&'static str>;
        missing_value() -> &'static str;
        missing_word() -> &'static str;
        missing_code() -> &'static str;
        logical_noun() -> &'static str;
        argument(name: &str, value: &crate::diagnostic::call::CallExpr) -> String;
        parameter(name: &str, ty: &crate::ir::FieldType) -> String;
        call(e: &crate::diagnostic::call::CallExpr) -> String;
        call_line(e: &crate::diagnostic::call::CallExpr) -> String;
        function(qualified: &str) -> String;
        integer(i: i32) -> String;
        double(x: f64) -> String;
        source_double(x: f64) -> String;
        string(s: &str) -> String;
        is_identifier(name: &str) -> bool;
        spelling(
            op: crate::ir::Operator,
            form: crate::rules::spelling::Form
        ) -> Option<&'static str>;
        notation() -> Notation;
        has_type_text() -> bool;
        host() -> &'static str;
        function_example() -> Option<&'static str>;
        action(a: &action::HostAction) -> Option<String>;
        literal(
            l: &crate::ir::Literal,
            ty: &crate::ir::FieldType,
            named: NamedText<'_>,
            is_source: bool
        ) -> Option<String>;
    }
}

/// The notation of a host's rule text ([`Syntax::notation`]), which the
/// writer of rule text matches exhaustively, so that each notation decides
/// each form.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Notation {
    /// r8's text, which r8's parser reads back to the same tree
    /// ([`rtemis_r8_parser::parse`]): `true`, `false`, `null`, `[a, b]`,
    /// `a.b`, `if a { b } else { c }`, `sum(x, skip_missing = true)`, and the
    /// parentheses of r8's precedence
    /// ([`rtemis_r8_parser::is_r8_parentheses_required`]).
    R8,
    /// R's code, which R's reader of rules reads back to the same tree:
    /// `TRUE`, `FALSE`, `NA`, `c(a, b)`, `a$b`, `if (a) b else c`,
    /// `sum(x, na.rm = TRUE)`, and the parentheses of R's precedence
    /// (`?Syntax`).
    R,
}

/// The Arrow type that a reader through Arrow gives a Parquet column that R8
/// does not read, by the group that a selection of columns tells apart: the
/// suggestion of the refusal of such a file reads through Arrow every
/// column whose Arrow type has an R8 kind
/// ([`action::HostAction::ParquetReadExcept`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArrowType {
    /// A timestamp, of an INT96 column, which converts to a date-time.
    Timestamp,
    /// A struct, a list, or a map: a nested group or a repeated field.
    Nested,
    /// A time of day, of a TIME column.
    Time,
    /// Bytes: a raw BYTE_ARRAY or FIXED_LEN_BYTE_ARRAY column, or one of
    /// another logical type of bytes.
    Binary,
    /// A type outside these groups.
    Other,
}

impl ArrowType {
    /// Whether the Arrow type converts to an R8 kind: a timestamp to a
    /// date-time.
    pub fn has_kind(self) -> bool {
        matches!(self, ArrowType::Timestamp)
    }
}

impl Problem {
    /// [`Problem::SemiStructured`]: a value of `type_semi_structured()` in one of the
    /// host's forms, `forms`; `vector`, whether the value found is an atomic
    /// vector of a length other than one.
    pub fn semi_structured(forms: &str, vector: bool) -> Problem {
        Problem::SemiStructured {
            forms: forms.to_string(),
            vector,
        }
    }

    /// The noun phrase of a problem of a kind of value ("a numeric vector",
    /// "a value of `T`", "a whole number of days"), which a requirement states
    /// after "be"; `None` for any other problem.
    fn kind_words(&self, s: &dyn Syntax) -> Option<String> {
        let value_of = |of: &crate::name::QualifiedName| {
            crate::diagnostic::facts::value_words(&of.to_string())
        };
        Some(match self {
            Problem::Kind {
                kind: ValueKind::Column(kind),
                ..
            } if s.has_type_text() => kind.column_in(s).to_string(),
            Problem::Kind {
                kind: ValueKind::Factor { ordered: Some(o) },
                form: None | Some(ValueForm::Literal),
            } if s.has_type_text() => factor_words(*o, true, s).to_string(),
            Problem::Kind { kind, form } => kind.noun(*form).into_owned(),
            Problem::ValueOf { of, form, relation } => {
                let mut w = match form {
                    Some(ValueForm::Json) => format!("a `{of}` object"),
                    _ => value_of(of),
                };
                if let Some(r) = relation {
                    w.push_str(&r.clause(of, s));
                }
                w
            }
            Problem::VariantName(of) => format!("a variant name of `{of}`"),
            Problem::Type(ft) => admitted_words(ft, s).unwrap_or_else(|| {
                format!("a value of type {}", crate::ir::notation::notation(ft, s))
            }),
            Problem::Implementor(tr) => {
                crate::diagnostic::facts::implementor_expected(&tr.to_string())
            }
            Problem::SubtypeOf(of) => format!("{} or of a struct that extends it", value_of(of)),
            Problem::WholeNumber => "a whole number".to_string(),
            Problem::WholeDays => "a whole number of days".to_string(),
            Problem::WholeMicroseconds => "a whole number of microseconds".to_string(),
            Problem::AtLeastOneLevel => "a factor of at least one level".to_string(),
            Problem::File(p) => p.noun(hides_content(s)),
            Problem::OneZone => "date-times in one zone, which the map's vector holds".to_string(),
            Problem::OneZoneVector => "date-times in one zone, which the vector holds".to_string(),
            Problem::HostClass { class, package } => {
                let class = s.lit(&Lit::Str(class.clone()));
                match package {
                    None => format!("an object of class {class}"),
                    Some(p) => s4_object_text(&class, p),
                }
            }
            _ => return None,
        })
    }

    /// The requirement a value must meet, as a verb phrase ("be at least
    /// 0"); `None` for a fact.
    pub fn requirement(&self, s: &dyn Syntax) -> Option<String> {
        let lit = |x: &Lit| s.lit(x);
        Some(match self {
            Problem::AtLeast(b) => format!("be at least {}", lit(b)),
            Problem::Above(b) => format!("be above {}", lit(b)),
            Problem::AtMost(b) => format!("be at most {}", lit(b)),
            Problem::Below(b) => format!("be below {}", lit(b)),
            Problem::IntegerRange { .. } => {
                "be an integer from -2147483647 to 2147483647".to_string()
            }
            Problem::Position => format!("be a position from {}", s.base()),
            Problem::PositionRange => format!(
                "be a position from {} to {}",
                s.base(),
                crate::access::MAX_POSITION as u64 + s.base()
            ),
            Problem::Number => "be a number".to_string(),
            Problem::OneOf { values, total } => {
                format!("be one of {}", one_of(values, *total, &lit))
            }
            Problem::Level { levels, total } => {
                format!("be one of {}", level_set(levels, *total, &lit))
            }
            Problem::Variant {
                of,
                variants,
                total,
            } => format!("be a variant of `{of}`: {}", one_of(variants, *total, &lit)),
            Problem::Pattern(p) => format!("match the pattern {}", lit(&Lit::Str(p.clone()))),
            Problem::LengthAtLeast(n) => format!("have length at least {n}"),
            Problem::LengthAtMost(n) => format!("have length at most {n}"),
            Problem::NoNul => "be a string without U+0000".to_string(),
            Problem::TextForm(form) => format!("be {form}"),
            Problem::DateRange => "be a date in the years 0000 to 9999".to_string(),
            Problem::DateTimeRange => {
                "be a date-time from 1827-04-16T00:06:12.629505Z to 2112-09-17T23:53:47.370495Z"
                    .to_string()
            }
            Problem::CivilDatetimeRange => {
                "be a civil date-time from 1827-04-16T00:06:12.629505 to 2112-09-17T23:53:47.370495"
                    .to_string()
            }
            Problem::Zone(Some(z)) => {
                format!("be a date-time in the zone {}", lit(&Lit::Str(z.clone())))
            }
            Problem::Zone(None) => "be a date-time whose zone is unset".to_string(),
            Problem::KnownZone { .. } => format!(
                "be a date-time in a zone that {} names, or in an unset zone",
                crate::zone::database_text()
            ),
            Problem::Unit(u) => format!("be in {}, or have no unit", lit(&Lit::Str(u.clone()))),
            Problem::Dims(d) => format!(
                "have dimensions {}",
                d.iter().map(u64::to_string).collect::<Vec<_>>().join(" x ")
            ),
            Problem::Cells(n) => format!("have {n} cells, one per row"),
            Problem::Code(k) => format!("be a code from 1 to {k}"),
            Problem::Levels { levels, total, .. } if levels.is_empty() => {
                format!("have {}, in their order", own_levels(*total))
            }
            Problem::Levels {
                levels,
                total,
                ordered,
            } => format!(
                "have the levels {}{}",
                levels_text(levels, *total, *ordered, &lit),
                if *ordered { "" } else { ", in this order" }
            ),
            Problem::Microsecond => "be a whole number of microseconds".to_string(),
            Problem::Stored(f) => format!("be stored as {}, as its type declares", f.noun()),
            Problem::ReservedName { name } => format!("be {}", reserved_map(name)),
            Problem::Present(_) | Problem::PresentCode => "be a value".to_string(),
            Problem::Kind { .. }
            | Problem::ValueOf { .. }
            | Problem::VariantName(_)
            | Problem::Type(_)
            | Problem::Implementor(_)
            | Problem::SubtypeOf(_)
            | Problem::WholeNumber
            | Problem::WholeDays
            | Problem::WholeMicroseconds
            | Problem::AtLeastOneLevel
            | Problem::OneZone
            | Problem::OneZoneVector
            | Problem::File(_)
            | Problem::HostClass { .. } => format!("be {}", self.kind_words(s)?),
            Problem::SemiStructured { forms, .. } => format!("be {forms}"),
            Problem::OneValue(_) => "be one value".to_string(),
            Problem::ColumnType {
                held, sensitive, ..
            } => {
                format!(
                    "be {}, the column's type",
                    crate::ir::notation::column_notation(held, *sensitive, s)
                )
            }
            Problem::NonEmptyKey => "be a key that is not empty".to_string(),
            Problem::Required { .. }
            | Problem::Attributes(_)
            | Problem::ValueAttributes { .. }
            | Problem::UnknownField { .. }
            | Problem::MemberOutOfOrder { .. }
            | Problem::RepeatedMember { .. }
            | Problem::HolderMemberTypeUnsupported { .. }
            | Problem::UnknownColumn { .. }
            | Problem::Repeats { .. }
            | Problem::RepeatedValue
            | Problem::UnknownType(_)
            | Problem::UnnamedType(_)
            | Problem::Text(_)
            | Problem::Quoted { .. }
            | Problem::Typed(_)
            | Problem::ErrorLimit { .. }
            | Problem::Rule(_)
            | Problem::Evaluation(_) => return None,
        })
    }

    /// What a value is expected to be, as a noun phrase that states its kind
    /// ("a number at least 0", "one of \"f\" or \"m\""): `noun` is the kind of
    /// the scalar that holds the constraint ([`crate::validate::ValueError::noun`]),
    /// and each phrase without one names its own. `None` for a fact.
    pub fn expected(&self, noun: Option<&str>, s: &dyn Syntax) -> Option<String> {
        let noun = noun.map(|n| noun_in(n, s));
        let lit = |x: &Lit| s.lit(x);
        let number = noun.unwrap_or("a number");
        Some(match self {
            Problem::AtLeast(b) => format!("{number} at least {}", lit(b)),
            Problem::Above(b) => format!("{number} above {}", lit(b)),
            Problem::AtMost(b) => format!("{number} at most {}", lit(b)),
            Problem::Below(b) => format!("{number} below {}", lit(b)),
            Problem::IntegerRange { .. } => "an integer from -2147483647 to 2147483647".to_string(),
            Problem::Position => format!("a position from {}", s.base()),
            Problem::PositionRange => format!(
                "a position from {} to {}",
                s.base(),
                crate::access::MAX_POSITION as u64 + s.base()
            ),
            Problem::Number => "a number".to_string(),
            Problem::OneOf { values, total } => format!("one of {}", one_of(values, *total, &lit)),
            Problem::Level { levels, total } => {
                format!("one of {}", level_set(levels, *total, &lit))
            }
            Problem::Variant {
                of,
                variants,
                total,
            } => format!("a variant of `{of}`: {}", one_of(variants, *total, &lit)),
            Problem::Pattern(p) => format!(
                "{} that matches {}",
                noun.unwrap_or("a string"),
                lit(&Lit::Str(p.clone()))
            ),
            Problem::LengthAtLeast(n) => format!("a length of at least {n}"),
            Problem::LengthAtMost(n) => format!("a length of at most {n}"),
            Problem::NoNul => "a string without U+0000".to_string(),
            Problem::TextForm(form) => form.clone(),
            Problem::DateRange => "a date in the years 0000 to 9999".to_string(),
            Problem::DateTimeRange => {
                "a date-time from 1827-04-16T00:06:12.629505Z to 2112-09-17T23:53:47.370495Z"
                    .to_string()
            }
            Problem::CivilDatetimeRange => {
                "a civil date-time from 1827-04-16T00:06:12.629505 to 2112-09-17T23:53:47.370495"
                    .to_string()
            }
            Problem::Zone(z) => zone_found(z.as_deref(), s),
            Problem::KnownZone { .. } => format!(
                "a date-time in a zone that {} names, or in an unset zone",
                crate::zone::database_text()
            ),
            Problem::Unit(u) => format!(
                "a column in {}, or a column without a unit",
                lit(&Lit::Str(u.clone()))
            ),
            Problem::Dims(d) => format!(
                "the dimensions {}",
                d.iter().map(u64::to_string).collect::<Vec<_>>().join(" x ")
            ),
            Problem::Cells(n) => format!("{n} cells, one per row"),
            Problem::Code(k) => format!("a code from 1 to {k}"),
            Problem::Levels {
                levels,
                total,
                ordered,
            } if levels.is_empty() => format!(
                "{} of {}, in their order",
                factor_words(*ordered, true, s),
                own_levels(*total)
            ),
            Problem::Levels {
                levels,
                total,
                ordered,
            } => format!(
                "{} of the levels {}{}",
                factor_words(*ordered, true, s),
                levels_text(levels, *total, *ordered, &lit),
                if *ordered { "" } else { ", in this order" }
            ),
            Problem::Microsecond => "a date-time of a whole number of microseconds".to_string(),
            Problem::Stored(f) => format!("{}, as its type declares", f.noun()),
            Problem::ReservedName { name } => reserved_map(name),
            Problem::Present(ty) => present_text(ty, noun, None, s),
            Problem::PresentCode => noun.unwrap_or("a value").to_string(),
            Problem::Kind { .. }
            | Problem::ValueOf { .. }
            | Problem::VariantName(_)
            | Problem::Type(_)
            | Problem::Implementor(_)
            | Problem::SubtypeOf(_)
            | Problem::WholeNumber
            | Problem::WholeDays
            | Problem::WholeMicroseconds
            | Problem::AtLeastOneLevel
            | Problem::OneZone
            | Problem::OneZoneVector
            | Problem::File(_)
            | Problem::HostClass { .. } => match noun {
                Some(n) => n.to_string(),
                None => self.kind_words(s)?,
            },
            Problem::SemiStructured { forms, .. } => forms.clone(),
            Problem::OneValue(_) => "one value".to_string(),
            Problem::ColumnType {
                held, sensitive, ..
            } => {
                format!(
                    "{}, the column's type",
                    crate::ir::notation::column_notation(held, *sensitive, s)
                )
            }
            Problem::NonEmptyKey => "a key that is not empty".to_string(),
            Problem::Required { .. }
            | Problem::Attributes(_)
            | Problem::ValueAttributes { .. }
            | Problem::UnknownField { .. }
            | Problem::MemberOutOfOrder { .. }
            | Problem::RepeatedMember { .. }
            | Problem::HolderMemberTypeUnsupported { .. }
            | Problem::UnknownColumn { .. }
            | Problem::Repeats { .. }
            | Problem::RepeatedValue
            | Problem::UnknownType(_)
            | Problem::UnnamedType(_)
            | Problem::Text(_)
            | Problem::Quoted { .. }
            | Problem::Typed(_)
            | Problem::ErrorLimit { .. }
            | Problem::Rule(_)
            | Problem::Evaluation(_) => return None,
        })
    }

    /// The clause that follows the value found for a requirement, after `; `:
    /// the remedy that the problem decides, the nearest zone of the database,
    /// or the nearest allowed value, `nearest`; empty where there is none.
    pub(crate) fn remedy(&self, nearest: Option<&str>, s: &dyn Syntax) -> String {
        let near = |what, n: &str| nearest_text(what, s.lit(&Lit::Str(n.to_string())));
        match (self, nearest) {
            (Problem::PresentCode, _) => format!("; {}", missing_code_remedy(s)),
            (Problem::ReservedName { name }, _) => format!("; {}", reserved_name_remedy(name)),
            (Problem::KnownZone { nearest: Some(n) }, _) => near("zone", n),
            (Problem::KnownZone { .. }, _) | (_, None) => String::new(),
            (_, Some(n)) => near("value", n),
        }
    }

    /// The problem's sentence, ending with a period: `subject must
    /// requirement; found value.` for a requirement, and the fact
    /// otherwise; `nearest` is the nearest allowed name or value, and
    /// `suggestion` an action that the validator decides, written after `; `.
    /// A rule that does not compile gives its fault's sentence, as the record
    /// of a declaration writes it.
    pub fn sentence(
        &self,
        segments: &[Segment],
        found: Option<&Shown>,
        nearest: Option<&str>,
        suggestion: Option<&crate::diagnostic::Suggestion>,
        s: &dyn Syntax,
    ) -> String {
        match self {
            Problem::Rule(f) => return f.sentence(s),
            Problem::Evaluation(e) => return e.sentence(s),
            _ => {}
        }
        let subject = if segments.is_empty() {
            "The value".to_string()
        } else {
            s.path(segments)
        };
        let near = nearest_text;
        let action = || suggestion.map_or_else(String::new, |a| format!("; {}", a.text(s)));
        let mut out = match self.requirement(s) {
            Some(r) => {
                let mut t = format!("{subject} must {r}");
                if let Some(f) = found.filter(|f| !s.hides(f)) {
                    t.push_str("; found ");
                    t.push_str(&s.shown(f));
                }
                t.push_str(&self.remedy(nearest, s));
                t.push_str(&action());
                t
            }
            None => match self {
                Problem::Required { .. } => format!("{subject} is required"),
                Problem::UnknownField { of, names } => {
                    let mut t = format!("{subject} is not a field of `{of}`");
                    match nearest {
                        Some(n) => t.push_str(&near("field", s.name(n))),
                        None if !names.is_empty() => {
                            let items: Vec<String> = names.iter().map(|n| s.name(n)).collect();
                            t.push_str(&format!(", whose fields are {}", and_list(&items)));
                        }
                        None => {}
                    }
                    t
                }
                Problem::UnknownColumn { names } => {
                    let mut t = format!("{subject} is not a column of the table's type");
                    match nearest {
                        Some(n) => t.push_str(&near("column", s.name(n))),
                        None if !names.is_empty() => {
                            let items: Vec<String> = names.iter().map(|n| s.name(n)).collect();
                            t.push_str(&format!(", which takes {} alone", and_list(&items)));
                        }
                        None => {}
                    }
                    t
                }
                Problem::Repeats { first } => {
                    format!("{subject} repeats {}", s.path(first))
                }
                Problem::RepeatedValue => {
                    format!("{subject}: {}", repeated_value_text(found, s))
                }
                Problem::MemberOutOfOrder { of, after } => format!(
                    "{subject} follows the member {}, which `{of}` declares after it",
                    s.name(after)
                ),
                Problem::RepeatedMember { of } => {
                    format!("{subject} appears twice in the value of `{of}`")
                }
                Problem::HolderMemberTypeUnsupported { of, member, ty } => format!(
                    "{subject}, within the member {} of `{of}`, is a value of `{ty}`, which \
                     a field of `subtype()` or `dyn()` of a type declared in Rust does \
                     not hold",
                    s.name(member)
                ),
                Problem::Attributes(found) | Problem::ValueAttributes { found, .. } => {
                    format!(
                        "{subject} carries {}, which its type does not hold",
                        attributes_phrase(&found.attributes, s)
                    )
                }
                Problem::UnknownType(t) => {
                    format!("{subject} has the type `{t}`, which is not registered")
                }
                Problem::UnnamedType(e) if segments.is_empty() => format!("{subject}: {e}"),
                Problem::UnnamedType(e) => e.sentence_of(&subject),
                Problem::Text(t) => format!("{subject}: {t}{}", action()),
                Problem::Quoted { text, withheld } => {
                    format!("{subject}: {}{}", quoted(text, withheld, s), action())
                }
                Problem::Typed(p) => format!("{subject}: {}{}", p.text(s), action()),
                Problem::ErrorLimit { total, listed } => format!(
                    "{subject} has {} problems; the first {} are listed",
                    crate::message::group_digits(*total),
                    crate::message::group_digits(*listed)
                ),
                _ => unreachable!("every requirement has a phrase"),
            },
        };
        out.push('.');
        out
    }
}

/// The host-neutral syntax, for logs and for hosts without a syntax of their
/// own: a path is a JSON Pointer, a literal or a value is JSON, a call is a
/// typed call, and a rule is r8's text ([`Notation::R8`]). R's syntax is
/// [`RSyntax`], that of Python [`PythonSyntax`], and that of r8's text
/// [`R8Syntax`].
#[derive(Debug)]
pub struct Neutral;

impl Syntax for Neutral {
    fn path(&self, segments: &[Segment]) -> String {
        format!("`{}`", pointer(segments))
    }
    fn lit(&self, x: &Lit) -> String {
        match x {
            Lit::Num(n) => number_text(*n),
            Lit::Str(t) => crate::emit::string_text(t),
        }
    }
    fn shown(&self, x: &Shown) -> String {
        match x {
            Shown::Number(t) | Shown::Date(t) | Shown::DateTime(t) => t.clone(),
            Shown::Position(p) => (p + self.base() as i64).to_string(),
            Shown::Bool(b) => b.to_string(),
            Shown::String { text, cut } => {
                let q = crate::emit::string_text(text);
                if *cut {
                    format!("{}...\"", &q[..q.len() - 1])
                } else {
                    q
                }
            }
            Shown::Length(n) => format!("length {n}"),
            Shown::Dim(d) => d.iter().map(u64::to_string).collect::<Vec<_>>().join(" x "),
            Shown::Sensitive => "<sensitive>".to_string(),
            Shown::Absent => "null".to_string(),
            Shown::Missing => "a missing value".to_string(),
            Shown::Kind(k) => k.clone(),
            Shown::Values(x) => x.1.clone(),
            Shown::Content(x) => x[0].clone(),
            Shown::ColumnType(t) => crate::ir::notation::column_notation(&t.0, t.1, self),
            Shown::MissingName(p) => format!("a list whose name {p} is missing"),
            Shown::BitLength(_) | Shown::Class(_) | Shown::Cells(_) => {
                x.neutral_phrase().unwrap_or_default()
            }
            Shown::Zone(_) | Shown::Zones(_) | Shown::Unit(_) => found_phrase(x, self),
            Shown::Other => "a value of another kind".to_string(),
        }
    }
    fn name(&self, n: &str) -> String {
        format!("`{}`", crate::text::escape_controls(n))
    }
    fn base(&self) -> u64 {
        0
    }
    fn call(&self, e: &crate::diagnostic::call::CallExpr) -> String {
        crate::diagnostic::call::Writer::write(self, e)
    }
    fn call_line(&self, e: &crate::diagnostic::call::CallExpr) -> String {
        crate::diagnostic::call::Writer::write_line(self, e)
    }
    fn function(&self, qualified: &str) -> String {
        format!("{qualified}()")
    }
    fn integer(&self, i: i32) -> String {
        i.to_string()
    }
    fn double(&self, x: f64) -> String {
        crate::rules::text::double(x)
    }
    fn string(&self, s: &str) -> String {
        crate::rules::text::string(s)
    }
    fn is_identifier(&self, name: &str) -> bool {
        crate::name::is_identifier(name)
    }
    fn spelling(
        &self,
        op: crate::ir::Operator,
        form: crate::rules::spelling::Form,
    ) -> Option<&'static str> {
        rtemis_r8_parser::r8_spelling(op, form)
    }
    fn missing_value(&self) -> &'static str {
        "missing"
    }
    /// r8's notation, which r8's parser reads back.
    fn notation(&self) -> Notation {
        Notation::R8
    }
    fn host(&self) -> &'static str {
        "the host's language"
    }
    fn function_example(&self) -> Option<&'static str> {
        None
    }
    fn action(&self, a: &action::HostAction) -> Option<String> {
        use action::HostAction as A;
        match a {
            A::VectorAsList { .. }
            | A::IntegerAsDouble { .. }
            | A::MapOverGroups
            | A::RemoveAttributes { .. }
            | A::ParquetReadExcept { .. }
            | A::FactorLabels
            | A::Unorder
            | A::Order
            | A::PlainDataFrame
            | A::FactorOfLevels { .. }
            | A::OneZone
            | A::RoundMicroseconds
            | A::IndexByNames { .. }
            | A::ColumnNamesAt { .. } => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_syntax_that_hides_values_writes_an_argument_as_its_host() {
        let value = crate::diagnostic::call::CallExpr::from("any");
        for syntax in [&PythonSyntax as &dyn Syntax, &RSyntax, &Neutral] {
            let hidden = ValuesHidden {
                syntax,
                hidden: true,
            };
            let written = hidden.argument("declaration", &value);
            assert_eq!(written, syntax.argument("declaration", &value));
        }
    }

    #[test]
    fn names_join_by_their_conjunction() {
        assert_eq!(name_series(["a"], "or"), "`a`");
        assert_eq!(name_series(["a", "b"], "or"), "`a` or `b`");
        assert_eq!(name_series(["a", "b", "c"], "and"), "`a`, `b`, and `c`");
    }

    #[test]
    fn a_list_leaves_out_two_values_or_more() {
        let shown = |n: usize| listed_values(&vec![0; n]).0.len();
        assert_eq!([4, 5, 6, 7].map(shown), [4, 5, 6, 5]);
    }

    #[test]
    fn attributes_and_bits_are_named_with_their_article() {
        use crate::access::HostAttribute as A;
        let r = &RSyntax;
        assert_eq!(
            attributes_phrase(&[A::new("label")], r),
            "the attribute \"label\""
        );
        assert_eq!(attributes_phrase(&[A::bit("S4")], r), "the S4 bit");
        assert_eq!(
            attributes_phrase(&[A::new("label"), A::bit("S4")], r),
            "the attribute \"label\" and the S4 bit"
        );
        assert_eq!(
            attributes_phrase(&[A::new("a"), A::new("b"), A::bit("S4")], r),
            "the attributes \"a\" and \"b\", and the S4 bit"
        );
        assert_eq!(
            attributes_phrase(&[A::of("names", "dimnames")], r),
            "the attribute \"names\" of \"dimnames\""
        );
    }

    /// A value found that names a zone, a unit, or names writes each as a
    /// string literal of the syntax that prints it: R's escapes in R, the
    /// host-neutral escapes otherwise.
    #[test]
    fn a_zone_a_unit_and_names_found_are_literals_of_each_syntax() {
        let (r, n) = (&RSyntax as &dyn Syntax, &Neutral as &dyn Syntax);
        let odd = Shown::Zone(Some("a\"b\u{1}".to_string()));
        assert_eq!(r.shown(&odd), "a date-time in the zone \"a\\\"b\\001\"");
        assert_eq!(n.shown(&odd), "a date-time in the zone \"a\\\"b\\u0001\"");
        assert_eq!(
            r.shown(&Shown::Zone(None)),
            "a date-time whose zone is unset"
        );
        let zones = Shown::Zones(Box::new([Some("UTC".to_string()), None]));
        for s in [r, n] {
            assert_eq!(
                s.shown(&zones),
                "date-times in the zone \"UTC\" and in an unset zone"
            );
        }
        let unit = Shown::Unit("c\u{7}m".to_string());
        assert_eq!(r.shown(&unit), "a column in \"c\\am\"");
        assert_eq!(n.shown(&unit), "a column in \"c\\u0007m\"");
        for x in [&odd, &zones, &unit, &Shown::MissingName(0)] {
            assert!(x.is_description());
        }
        assert!(!Shown::number(1.5).is_description());
        assert_eq!(
            Problem::Zone(Some("a\"b\u{1}".to_string()))
                .expected(None, r)
                .as_deref(),
            Some(r.shown(&odd).as_str())
        );
    }

    /// Where values are hidden, a value shown by its content is written by its
    /// kind, and a length, dimensions, a kind, a zone, a unit, and an absence
    /// stay; every other method, and `shown()` where values are shown, is the
    /// syntax's own.
    #[test]
    fn a_hidden_value_is_written_by_its_kind_and_a_description_stays() {
        let hidden = [
            (Shown::number(1234.0), "a number"),
            (Shown::Position(1234), "a position"),
            (Shown::Bool(true), "a logical"),
            (Shown::string("id-1234"), "a string"),
            (Shown::Date("1234-01-01".into()), "a date"),
            (
                Shown::DateTime("1234-01-01T00:00:00.000000Z".into()),
                "a date-time",
            ),
        ];
        let zone = || Some("Europe/Paris".to_string());
        let stay = [
            Shown::Zone(zone()),
            Shown::Zones(Box::new([zone(), None])),
            Shown::Unit("cm".into()),
            Shown::Length(3),
            Shown::Dim(vec![2, 3]),
            Shown::Sensitive,
            Shown::Absent,
            Shown::Missing,
            Shown::Kind("a list".into()),
            Shown::MissingName(1),
            Shown::BitLength(80),
            Shown::Class("int".into()),
            Shown::Other,
        ];
        let at = [Segment::Field("f".into())];
        let bound = Problem::AtLeast(Lit::Num(0.0));
        for syntax in [&RSyntax as &dyn Syntax, &Neutral, &R8Syntax, &PythonSyntax] {
            let h = ValuesHidden {
                syntax,
                hidden: true,
            };
            let v = ValuesHidden {
                syntax,
                hidden: false,
            };
            let bare = bound.sentence(&at, None, None, None, syntax);
            for (x, noun) in &hidden {
                assert_eq!((h.shown(x).as_str(), h.hides(x)), (*noun, true));
                assert_eq!((v.shown(x), v.hides(x)), (syntax.shown(x), false));
                assert_eq!(bound.sentence(&at, Some(x), None, None, &h), bare);
            }
            for x in &stay {
                assert_eq!((h.shown(x), h.hides(x)), (syntax.shown(x), false));
            }
            // A description that quotes the content stays without it.
            let x = Shown::content("<demo::P> n = 1234".into(), "a value of `demo::P`");
            assert_eq!(
                (h.shown(&x).as_str(), h.hides(&x)),
                ("a value of `demo::P`", false)
            );
            assert_eq!(v.shown(&x), "<demo::P> n = 1234");
            // A column's type keeps the host's word of its missing value, and
            // its levels show where neither the column nor the option
            // withholds them.
            let arm = |sensitive| {
                let ty = crate::ir::FieldType::Factor {
                    levels: ["u".into(), "v".into()].into(),
                    ordered: false,
                    missing: true,
                };
                Shown::ColumnType(Box::new((ty, sensitive)))
            };
            let na = syntax.missing_value();
            let stated = match syntax.has_type_text() {
                true => "categorical(levels = [\"u\", \"v\"], allow_missing = true)".to_string(),
                false => format!("factor {{\"u\", \"v\"}} or {na}"),
            };
            assert_eq!(v.shown(&arm(false)), stated);
            for text in [v.shown(&arm(true)), h.shown(&arm(false))] {
                let withheld = match syntax.has_type_text() {
                    true => "categorical(allow_missing = true) of 2 levels".to_string(),
                    false => format!("factor of 2 levels or {na}"),
                };
                assert_eq!(text, withheld);
            }
            assert!(!h.hides(&arm(false)));
            assert_eq!(h.path(&at), syntax.path(&at));
            assert_eq!(h.base(), syntax.base());
            let one = (
                crate::ir::Literal::Integer(1),
                crate::ir::FieldType::Position,
            );
            let none: NamedText<'_> = &|_, _| None;
            assert_eq!(
                h.literal(&one.0, &one.1, none, false),
                syntax.literal(&one.0, &one.1, none, false)
            );
        }
    }

    /// A sentence writes the remedy that its problem decides in each syntax,
    /// the nearest zone of the database, the nearest allowed value, and the
    /// action that the validator decides, each after `; `; an action is no
    /// nearest value.
    #[test]
    fn a_sentence_states_its_remedy_its_nearest_value_and_its_action() {
        let at = [Segment::Field("f".into())];
        let code = Problem::PresentCode;
        assert_eq!(
            code.sentence(&at, None, None, None, &RSyntax),
            "`f` must be a value; admit a missing code with `allow_missing = TRUE` in the factor type."
        );
        assert_eq!(
            code.sentence(&at, None, None, None, &Neutral),
            "`/f` must be a value; admit a missing code with `allow_missing = true` in the factor type."
        );
        // The nearest zone is the problem's; a nearest value given beside it
        // is no zone of the database.
        let zone = Problem::KnownZone {
            nearest: Some("Europe/Paris".into()),
        };
        let text = zone.sentence(&at, None, Some("x"), None, &Neutral);
        assert!(
            text.ends_with(" names, or in an unset zone; the nearest zone is \"Europe/Paris\"."),
            "{text}"
        );
        let level = Problem::Level {
            levels: vec![Lit::Str("lo".into())],
            total: 1,
        };
        let text = level.sentence(&at, None, Some("lo"), None, &Neutral);
        assert!(text.ends_with("; the nearest value is \"lo\"."), "{text}");
        let omit = crate::diagnostic::Suggestion::words("omit `f` to take its default");
        assert_eq!(
            Problem::Present(Box::new(crate::ir::FieldType::Logical)).sentence(
                &at,
                None,
                None,
                Some(&omit),
                &Neutral
            ),
            "`/f` must be a value; omit `f` to take its default."
        );
    }
}
