//! R's syntax of a message: paths, literals, values shown, names, and calls,
//! as R code writes them, so that R's parser reads each back to the same path,
//! value, name, or call.
//!
//! - A name is bare where it is a syntactic name of R in ASCII and not one of
//!   R's reserved words ([`crate::name::is_syntactic_r_name`]), and in
//!   backticks otherwise: `age`, `` `Sepal Length` ``, `` `if` ``.
//! - A string is in double quotes, in the form of R's `print()`: R's escapes
//!   of a quote, a backslash, and the C0 controls, and `\u` or `\U{...}` for a
//!   fixed set of code points that print nothing ([`r_string`]).
//! - A path is an R expression: `kernel$gamma`, `w[[3]]`, `params[["key"]]`
//!   ([`r_path`]).
//! - A function of R8 is named as R names it: `type_` and the name
//!   for a field type, the name for a type, a declaring function, `new_*`, and
//!   `arg_*`, and `r8` and the name otherwise ([`r_function`]);
//!   [`qualified_name`] gives the qualified name of R's name.
//! - A kind of value is named by the class of R's object that holds it: "a
//!   numeric vector", "a POSIXct", "a data frame" (`form_noun()`).

use super::kind::ValueKind;
use super::{Held, Lit, Segment, Syntax};
use crate::diagnostic::call::{CallExpr, Writer, is_scalar};
use crate::diagnostic::messages::declaration::GenericRefused;
use crate::duration::DurationUnit;
use crate::ir::Logic;
use crate::ir::build::KnownAs;
use crate::rules::Shown;
use std::borrow::Cow;
use std::sync::LazyLock;

/// How R writes the parts of a message and the calls of a suggestion.
#[derive(Debug)]
pub struct RSyntax;

/// The namespace of the functions that R names by R8's rules.
const NAMESPACE: &str = "R8";

/// The field types of R8 whose R constructor is `type_` and the name, but for
/// `option`, which R names `optional`.
pub const FIELD_TYPES: [&str; 30] = [
    "logical",
    "integer",
    "position",
    "double",
    "character",
    "raw",
    "date",
    "posixct",
    "posixct_open",
    "civil_datetime",
    "factor",
    "factor_open",
    "semi_structured",
    "matrix",
    "array",
    "sparse_matrix",
    "file",
    "directory",
    "table",
    "vec",
    "option",
    "index_map",
    "btree_map",
    "dyn",
    "subtype",
    "r_logical",
    "r_integer",
    "r_double",
    "r_character",
    "r_date",
];

/// The functions that give the value of a path, by their names in Python.
pub(super) const FILE_VALUES: [&str; 2] = ["File", "Directory"];

/// The functions of R8 that declare, whose R name is the name itself;
/// every other function of theirs in lower case is `r8` and the name in R.
pub const DECLARING: [&str; 23] = [
    "arg",
    "calc",
    "calcs",
    "column",
    "each",
    "field",
    "generic",
    "host_class",
    "impl",
    "impl_method",
    "implement",
    "implement<-",
    "limits",
    "output_directory",
    "output_file",
    "params",
    "program",
    "question",
    "rule",
    "rust",
    "trait_method",
    "val",
    "variant",
];

/// R8's generics of a standard trait's method, open to every class, which R
/// names without the prefix `r8`.
const TRAIT_GENERICS: [&str; 1] = ["format_line"];

/// A function of R that R8 knows by its identity.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct KnownFunction {
    /// The package that exports it.
    pub package: &'static str,
    /// Its name in the package.
    pub name: &'static str,
    /// What R8 makes of it as a generic.
    pub known_as: KnownAs,
}

const fn known(package: &'static str, name: &'static str, known_as: KnownAs) -> KnownFunction {
    KnownFunction {
        package,
        name,
        known_as,
    }
}

/// The generic `name` of `package`, which the trait `trait_name` maps to its
/// method of the same name.
const fn method(
    package: &'static str,
    name: &'static str,
    trait_name: &'static str,
) -> KnownFunction {
    let method = name;
    known(package, name, KnownAs::Method { trait_name, method })
}

const fn refused(package: &'static str, name: &'static str, why: GenericRefused) -> KnownFunction {
    known(package, name, KnownAs::Refused(why))
}

/// The functions of R that `implement()` reads by their identity
/// ([`crate::ir::build::generic_target`]): the generics that a standard trait
/// maps, those whose methods R8 holds for itself, the functions of
/// conversions, and those that follow `dim()`. The binding compares the
/// function given with each.
pub const KNOWN_FUNCTIONS: [KnownFunction; 42] = [
    method("base", "format", "R8::Display"),
    method("R8", "format_line", "R8::Display"),
    method("utils", "str", "R8::Debug"),
    method("base", "dim", "R8::Shape"),
    method("base", "print", "R8::Print"),
    refused("base", "$", GenericRefused::Read),
    refused("base", "[[", GenericRefused::Read),
    refused("base", "@", GenericRefused::Read),
    refused("base", "as.list", GenericRefused::Read),
    refused("base", "$<-", GenericRefused::Write),
    refused("base", "[[<-", GenericRefused::Write),
    refused("base", "[<-", GenericRefused::Write),
    refused("base", "@<-", GenericRefused::Write),
    refused("base", "names<-", GenericRefused::Write),
    refused("base", "length<-", GenericRefused::Write),
    refused("base", "dim<-", GenericRefused::Write),
    refused("base", "levels<-", GenericRefused::Write),
    refused("base", "==", GenericRefused::Equality),
    refused("base", "!=", GenericRefused::Equality),
    refused("base", "<", GenericRefused::Order),
    refused("base", "<=", GenericRefused::Order),
    refused("base", ">", GenericRefused::Order),
    refused("base", ">=", GenericRefused::Order),
    refused("base", "+", GenericRefused::Operator),
    refused("base", "-", GenericRefused::Operator),
    refused("base", "*", GenericRefused::Operator),
    refused("base", "/", GenericRefused::Operator),
    refused("base", "^", GenericRefused::Operator),
    refused("base", "%%", GenericRefused::Operator),
    refused("base", "%/%", GenericRefused::Operator),
    refused("base", "&", GenericRefused::Operator),
    refused("base", "|", GenericRefused::Operator),
    refused("base", "!", GenericRefused::Operator),
    refused("base", "%*%", GenericRefused::Operator),
    refused("methods", "Ops", GenericRefused::Operator),
    refused("methods", "Arith", GenericRefused::Operator),
    refused("methods", "Compare", GenericRefused::Operator),
    refused("methods", "Logic", GenericRefused::Operator),
    known("R8", "r8convert", KnownAs::Convert),
    known("R8", "r8converter", KnownAs::Convert),
    known("base", "nrow", KnownAs::FollowsDim),
    known("base", "ncol", KnownAs::FollowsDim),
];

/// A name as R code writes it: bare where it is a syntactic name of R and not
/// a reserved word, and in backticks otherwise, a backtick and a backslash in
/// it escaped with a backslash, and a control character of ASCII as
/// [`r_string`] writes it, so that a name takes one line and R's parser reads
/// it back. A character that reorders the text after it (U+202A to U+202E, and
/// U+2066 to U+2069) is an escape as well, `\u202e`, so that a message shows the
/// name's characters in their order; R's parser takes such a character in a
/// string alone, and refuses a name in backticks that holds it.
pub fn r_name(n: &str) -> String {
    if crate::name::is_syntactic_r_name(n) {
        n.to_string()
    } else {
        let mut out = n.replace('\\', "\\\\").replace('`', "\\`");
        let reorders = |c: &char| !c.is_control() && crate::text::is_escaped(*c);
        for c in (n.chars()).filter(|c| c.is_ascii_control() || reorders(c)) {
            out = out.replace(c, r_string(&c.to_string()).trim_matches('"'));
        }
        format!("`{out}`")
    }
}

/// R's operators and keywords whose call binds less tightly than `$` and
/// `[[`, as R's `?Syntax` orders them: a member of such a call is written with
/// the call in parentheses, `(a + b)$site`.
const LOOSER_THAN_MEMBER: &[&str] = &[
    "^", "-", "+", "!", ":", "*", "/", "<", ">", "<=", ">=", "==", "!=", "&", "&&", "|", "||", "~",
    "?", "<-", "<<-", "=", ":=", "if", "for", "while", "repeat", "function",
];

/// `object`, the caller's code of a member's object, and `head`, the name of
/// the function at its head in R -> the code in parentheses where `head` is
/// one of R's operators (`%in%` included) or keywords, which R's grammar
/// binds less tightly than the member, `(if (flag) tys else tys)$site`, as
/// R's `deparse()` writes it; otherwise `object` as it stands.
pub fn r_member_object(object: CallExpr, head: Option<&str>) -> CallExpr {
    let looser = |h: &str| {
        LOOSER_THAN_MEMBER.contains(&h) || (h.len() > 1 && h.starts_with('%') && h.ends_with('%'))
    };
    match (object, head) {
        (CallExpr::Source(code), Some(h)) if looser(h) => CallExpr::Source(format!("({code})")),
        (object, _) => object,
    }
}

/// What R's source cannot spell of a constant of a rule's expression, which
/// the generation of R's source refuses (`rule_constant_unspellable`,
/// [`crate::ir::check_r_source`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Unspellable {
    /// An array that holds an array: R's `c()` of vectors is one flat vector.
    NestedArray,
    /// An array that holds `missing`: R's `c(1, NA)` is refused as a rule's
    /// constant (`rule_array_na`).
    NullInArray,
    /// A string that holds U+0000, which no R string holds.
    NulInString,
}

impl Unspellable {
    /// The noun of the constant in a message.
    pub(crate) fn noun(self) -> &'static str {
        match self {
            Unspellable::NestedArray => "an array that holds an array",
            Unspellable::NullInArray => "an array that holds `missing`",
            Unspellable::NulInString => "a string that holds U+0000",
        }
    }
}

/// The refusal of the string `s` where it holds U+0000, which no R string
/// holds: the sentence that a writer of R's objects gives in place of the
/// string, since R's `mkChar()` raises an R error for it. `None` for every
/// other string.
pub fn r_string_refusal(s: &str) -> Option<String> {
    s.contains('\0').then(|| {
        format!(
            "{} is {}, which no R string holds",
            crate::rules::text::text_in(&Logic::String(s.into()), &super::Neutral),
            Unspellable::NulInString.noun()
        )
    })
}

/// `integer -> double`: the whole double that R holds the integer `n` as,
/// exact up to 2^53 in magnitude, and beyond it the refusal that a writer of
/// R's objects gives, since a double there may stand for a neighbor of `n`.
pub fn r_whole(n: i128) -> Result<f64, String> {
    if n.unsigned_abs() <= u128::from(crate::ir::EXACT_DOUBLE) {
        Ok(n as f64)
    } else {
        Err(format!(
            "{n} is beyond 2^53, up to which R holds every integer exactly"
        ))
    }
}

/// The first constant of `e`, in the order of its operands, that R's source
/// cannot spell: its JSON Pointer below `e`, the constant, and what R cannot
/// spell of it. An array is the constant of an array or a `null` that it
/// holds, and a string is its own.
pub(crate) fn unspellable(e: &Logic) -> Option<(String, &Logic, Unspellable)> {
    let is_nul = |s: &str| s.contains('\0');
    match e {
        Logic::String(s) if is_nul(s) => Some((String::new(), e, Unspellable::NulInString)),
        Logic::Array(items) => {
            if let Some(cause) = items.iter().find_map(|item| match item {
                Logic::Array(_) => Some(Unspellable::NestedArray),
                Logic::Null => Some(Unspellable::NullInArray),
                _ => None,
            }) {
                return Some((String::new(), e, cause));
            }
            items.iter().enumerate().find_map(|(i, item)| {
                unspellable(item).map(|(at, c, cause)| (format!("/{i}{at}"), c, cause))
            })
        }
        Logic::Call { op, args } => args.iter().enumerate().find_map(|(i, a)| {
            unspellable(a).map(|(at, c, cause)| {
                (
                    format!("/{}/{i}{at}", super::pointer_token(op.as_str())),
                    c,
                    cause,
                )
            })
        }),
        Logic::Closure(c) => unspellable(c.body())
            .map(|(at, c, cause)| (format!("{}{at}", crate::ir::CLOSURE_BODY), c, cause)),
        Logic::Null
        | Logic::Bool(_)
        | Logic::Integer(_)
        | Logic::Double(_)
        | Logic::String(_)
        | Logic::Path(_)
        | Logic::Element(_)
        | Logic::Source(_) => None,
    }
}

/// A string as an R literal, in the form of R's `print()` and `deparse()`: in
/// double quotes; `"`, `\`, a newline, a carriage return, a tab, a bell, a
/// backspace, a form feed, and a vertical tab as `\"`, `\\`, `\n`, `\r`, `\t`,
/// `\a`, `\b`, `\f`, and `\v`; a code point of the fixed set of `escaped()`
/// as `\u` and four lowercase hexadecimal digits, `\u200b`, or above U+FFFF
/// as `\U{...}` and six, `\U{10ffff}`; the other C0 controls and DEL in three
/// octal digits, `\001`, or as `\u0001` in a literal that holds a `\u` or
/// `\U` escape, since R's parser refuses a literal that mixes octal and
/// Unicode escapes; and every other character as it is. R's parser reads the
/// literal back to `s`. U+0000 is `\000`, which R's parser refuses, since no R
/// string holds it.
pub fn r_string(s: &str) -> String {
    use std::fmt::Write as _;
    let unicode = s.chars().any(|c| !c.is_ascii() && escaped(c));
    let mut out = String::with_capacity(s.len() + 2);
    out.push('"');
    for c in s.chars() {
        let _ = match c {
            '"' => out.write_str("\\\""),
            '\\' => out.write_str("\\\\"),
            '\n' => out.write_str("\\n"),
            '\r' => out.write_str("\\r"),
            '\t' => out.write_str("\\t"),
            '\u{7}' => out.write_str("\\a"),
            '\u{8}' => out.write_str("\\b"),
            '\u{c}' => out.write_str("\\f"),
            '\u{b}' => out.write_str("\\v"),
            c if (c < ' ' || c == '\u{7f}') && unicode => write!(out, "\\u{:04x}", u32::from(c)),
            c if c < ' ' || c == '\u{7f}' => write!(out, "\\{:03o}", u32::from(c)),
            c if u32::from(c) > 0xFFFF && escaped(c) => write!(out, "\\U{{{:06x}}}", u32::from(c)),
            c if escaped(c) => write!(out, "\\u{:04x}", u32::from(c)),
            c => out.write_char(c),
        };
    }
    out.push('"');
    out
}

/// Whether an R string literal writes the character `c`, outside ASCII, as an
/// escape: a C1 control, U+2028 or U+2029, a zero-width character (U+200B to
/// U+200D, U+2060, and U+FEFF), a character that embeds, overrides, or
/// isolates a direction (U+202A to U+202E, and U+2066 to U+2069), or a code
/// point that Unicode leaves unassigned. The marks of direction U+200E, U+200F,
/// and U+061C are written as they are, as in every text that R8 shows
/// ([`crate::text::escape_controls`]). The set is fixed, so that every machine
/// writes the same literal: R's own `print()` reads its set from the session's
/// locale.
fn escaped(c: char) -> bool {
    static UNASSIGNED: LazyLock<regex::Regex> =
        LazyLock::new(|| regex::Regex::new(r"^\p{Cn}$").expect("a class of Unicode"));
    matches!(
        c,
        '\u{80}'..='\u{9f}'
            | '\u{200b}'..='\u{200d}'
            | '\u{2028}'..='\u{202e}'
            | '\u{2060}'
            | '\u{2066}'..='\u{2069}'
            | '\u{feff}'
    ) || (!c.is_ascii() && UNASSIGNED.is_match(c.encode_utf8(&mut [0; 4])))
}

/// A problem's path as an R expression, positions from 1: `kernel$gamma`; an
/// element of an atomic vector `w[3]`, `levels(g)[2]`, `dim(m)[1]`, and
/// `names(m)[4]`; an element of a list `ps[[2]]`; a map's value
/// `params[["key"]]`, which reads the element of a named vector and of a
/// named list alike, as a map is given as either; `""` for the value itself. An entry of a table's `$columns` or `$facts`, at any
/// depth, is the column it names: `/$columns/t/inner/zone` is `t`. The parts
/// of a value's JSON form that R does not spell, such as an enum's tag, are
/// skipped.
pub fn r_path(segments: &[Segment]) -> String {
    let mut out = String::new();
    let mut i = 0;
    while i < segments.len() {
        match &segments[i] {
            Segment::Field(k) | Segment::Column(k) => out = member(&out, k),
            Segment::Key(k, _) => out = format!("{out}[[{}]]", r_string(k)),
            Segment::Element(n, held) => {
                // An ordered map's item: its name or its value.
                match segments.get(i + 1) {
                    Some(Segment::Form(f)) if f == "/name" => {
                        out = format!("names({out})[{}]", n + 1);
                        i += 1;
                    }
                    Some(Segment::Form(f)) if f == "/value" => {
                        out = format!("{out}[[{}]]", n + 1);
                        i += 1;
                    }
                    _ => match held {
                        Held::Unboxed => out = format!("{out}[{}]", n + 1),
                        Held::Boxed => out = format!("{out}[[{}]]", n + 1),
                    },
                }
            }
            Segment::Form(f) => match f.as_str() {
                "/levels" => out = format!("levels({out})"),
                "/shape" => out = format!("dim({out})"),
                f => {
                    if let Some(k) = listed_column(f) {
                        out = member(&out, &k);
                    }
                }
            },
        }
        i += 1;
    }
    out
}

/// The member `k` of the value at `out`: `k` alone at the value itself.
fn member(out: &str, k: &str) -> String {
    if out.is_empty() {
        r_name(k)
    } else {
        format!("{out}${}", r_name(k))
    }
}

/// The column that a JSON Pointer suffix under a table's `$columns` or
/// `$facts` names, unescaped: `t` in `/$columns/t/inner/zone`.
fn listed_column(suffix: &str) -> Option<String> {
    let rest = suffix
        .strip_prefix("/$columns/")
        .or_else(|| suffix.strip_prefix("/$facts/"))?;
    let token = rest.split('/').next()?;
    Some(token.replace("~1", "/").replace("~0", "~"))
}

/// A scalar value shown in a message as R writes it: a number in its shortest
/// exact form, a position from 1, `TRUE` or `FALSE`, a quoted string, a cut string ending with
/// `..."`, a date, `NULL` for an absent value, `NA` for a missing one, and
/// `<sensitive>`; `None` for a value shown by its size or not shown.
pub fn shown_value(s: &Shown) -> Option<String> {
    Some(match s {
        Shown::Number(t) | Shown::Date(t) | Shown::DateTime(t) => t.clone(),
        Shown::Position(p) => (p + RSyntax.base() as i64).to_string(),
        Shown::Bool(b) => (if *b { "TRUE" } else { "FALSE" }).to_string(),
        Shown::String { text, cut } => {
            let q = r_string(text);
            if *cut {
                format!("{}...\"", &q[..q.len() - 1])
            } else {
                q
            }
        }
        Shown::Sensitive => "<sensitive>".to_string(),
        Shown::Absent => "NULL".to_string(),
        Shown::Missing => "NA".to_string(),
        Shown::Kind(k) => k.clone(),
        Shown::Values(x) => x.1.clone(),
        Shown::Content(x) => x[0].clone(),
        Shown::ColumnType(t) => crate::ir::notation::column_notation(&t.0, t.1, &RSyntax),
        Shown::MissingName(p) => format!("a list whose name {} is NA", p + RSyntax.base() as i64),
        Shown::BitLength(_) | Shown::Class(_) | Shown::Cells(_) => return s.neutral_phrase(),
        Shown::Zone(_) | Shown::Zones(_) | Shown::Unit(_) => super::found_phrase(s, &RSyntax),
        Shown::Length(_) | Shown::Dim(_) | Shown::Other => return None,
    })
}

/// R's name of the function `qualified`: `optional` for `R8::option`; for
/// another function of R8, `type_` and the name for a field type, the name for a declaring function and a generic of a standard trait's
/// method, `new_*`, `arg_*`, and a name with a capital letter, and `r8` and
/// the name otherwise, in lower case for a value of a file or of a directory: `r8file` for
/// `R8::File`; for a function of another namespace, its name.
pub fn r_function(qualified: &str) -> String {
    let (ns, name) = qualified.rsplit_once("::").unwrap_or(("", qualified));
    if ns != NAMESPACE {
        return name.to_string();
    }
    if qualified == "R8::option" {
        "optional".to_string()
    } else if FILE_VALUES.contains(&name) {
        format!("r8{}", name.to_ascii_lowercase())
    } else if FIELD_TYPES.contains(&name) {
        format!("type_{name}")
    } else if DECLARING.contains(&name)
        || TRAIT_GENERICS.contains(&name)
        || name.starts_with("new_")
        || name.starts_with("arg_")
        || name.starts_with('.')
        || name.chars().next().is_some_and(|c| c.is_ascii_uppercase())
    {
        name.to_string()
    } else {
        format!("r8{name}")
    }
}

/// The qualified name of the function that R names `name` in the namespace
/// `namespace`, the inverse of [`r_function`]: `r8upcast` in `R8` is
/// `R8::upcast`, `type_double` is `R8::double`, and `impl` is `R8::impl`; in
/// a namespace other than R8's, `name` is the name within it. A
/// name that holds `::` is qualified already.
pub fn qualified_name(namespace: &str, name: &str) -> String {
    if name.contains("::") {
        return name.to_string();
    }
    if namespace != NAMESPACE {
        return format!("{namespace}::{name}");
    }
    let short = match name.strip_prefix("type_") {
        _ if name == "optional" => "option",
        _ if name == "r8file" => "File",
        _ if name == "r8directory" => "Directory",
        Some(t) if FIELD_TYPES.contains(&t) => t,
        _ => name
            .strip_prefix("r8")
            .filter(|s| !s.is_empty())
            .unwrap_or(name),
    };
    format!("{namespace}::{short}")
}

/// The namespace of R's function of the word `word` of the rule dialect:
/// `stats` for `median`, `sd`, `var`, and `quantile`, and `base` for every
/// other word. The dialect reads a call qualified by that namespace, or by
/// `R8`, as the bare word: `stats::median(d)` and `base::sum(d)` are
/// `median(d)` and `sum(d)`.
pub fn word_namespace(word: &str) -> &'static str {
    match word {
        "median" | "sd" | "var" | "quantile" => "stats",
        _ => "base",
    }
}

/// The noun of `kind` in an R object, by the class of R's object that holds
/// it, `None` for a kind that R's view does not read. A date-time for which a
/// civil date-time is given, and the reverse, name the call that converts the
/// value found in a zone.
pub(super) fn form_noun(kind: ValueKind) -> Option<Cow<'static, str>> {
    Some(Cow::Borrowed(match kind {
        ValueKind::Logical => "a logical vector",
        ValueKind::Integer => "an integer vector",
        ValueKind::Position => "an integer vector of positions",
        ValueKind::Double => "a numeric vector",
        ValueKind::Character => "a character vector",
        ValueKind::Date => "a Date",
        ValueKind::Datetime { civil_given: false } => "a POSIXct",
        ValueKind::Datetime { civil_given: true } => {
            "a POSIXct; `r8as_instant(x, zone)` gives the instants of civil date-times in a zone"
        }
        ValueKind::CivilDatetime {
            instant_given: false,
        } => "an r8_civil_datetime",
        ValueKind::CivilDatetime {
            instant_given: true,
        } => {
            "an r8_civil_datetime; `r8as_civil(x, zone = zone)` gives the civil date-times of instants in a zone"
        }
        ValueKind::ZoneAttribute => "a POSIXct whose `tzone` is one zone name, `\"\"`, or absent",
        ValueKind::Atomic => "an atomic vector",
        ValueKind::Raw => "a raw vector",
        ValueKind::Vec => "a vector",
        ValueKind::UnnamedList => "an unnamed list",
        ValueKind::Map { .. } => "a named list or a named vector, or `list()` for the empty map",
        ValueKind::NamedList => "a named list, or `list()` for the empty map",
        ValueKind::Factor { ordered: None } => "a factor",
        ValueKind::Factor {
            ordered: Some(true),
        } => "an ordered factor",
        ValueKind::Factor {
            ordered: Some(false),
        } => "an unordered factor",
        ValueKind::Dense => "a matrix or an array",
        ValueKind::Sparse => "a dgCMatrix (package Matrix)",
        ValueKind::Table => "a data frame",
        ValueKind::Value => "a value",
        ValueKind::SemiStructured
        | ValueKind::MapKey
        | ValueKind::Level
        | ValueKind::DenseItems
        | ValueKind::DenseDims(_)
        | ValueKind::Record
        | ValueKind::Column(_)
        | ValueKind::Cells
        | ValueKind::Extensions => return None,
    }))
}

/// `(items, zone) -> source`: the R source of a `POSIXct` vector of the
/// instants `items`, each the source of a UTC text ([`datetime_source()`]),
/// whose `tzone` is `zone`: the instants read in UTC, and `tzone` set to the
/// zone, to `""`, or removed (`None`), so that the source gives the vector's
/// zone as well as its instants.
pub fn posixct_source(items: &str, zone: Option<&str>) -> String {
    let read = format!("as.POSIXct({items}, tz = \"UTC\")");
    match zone {
        Some("UTC") => read,
        Some(z) => format!("structure({read}, tzone = {})", r_string(z)),
        None => format!("structure({read}, tzone = NULL)"),
    }
}

/// `text -> text`: a date-time of R8's canonical form,
/// `YYYY-MM-DDTHH:MM:SS.ffffffZ`, as `as.POSIXct()` reads it: `YYYY-MM-DD
/// HH:MM:SS`, with the fraction of a second where it is not zero.
pub fn datetime_source(x: &str) -> String {
    let x = x.strip_suffix('Z').unwrap_or(x).replacen('T', " ", 1);
    match x.split_once('.') {
        Some((whole, frac)) => {
            let frac = frac.trim_end_matches('0');
            if frac.is_empty() {
                whole.to_string()
            } else {
                format!("{whole}.{frac}")
            }
        }
        None => x,
    }
}

/// `double -> source`: `x` as R source that R's parser reads back to the same
/// double on every platform, and the same text on every machine. A finite
/// number is the shortest decimal of at most 15 significant digits whose
/// exponent, applied to those digits as a whole number, is within ±22, so
/// that R's reader computes it by one exact product or quotient: fixed for a
/// decimal exponent from -6 to 14 (`0.000001`, `2147483648`), and otherwise
/// scientific with a signed exponent (`1e-7`, `1e+20`), the text of
/// [`crate::problem::number_text`] for every such number below 10^15. Any other
/// finite number is R's hexadecimal form, `0x1.3333333333334p-2`; a
/// subnormal number is `0x0.0000000000001p-1022`, which R reads exactly,
/// where R on aarch64 misreads the text `0x1p-1074` of R's `%a`. Zero keeps
/// its sign (`-0`), and the others are `NaN`, `Inf`, and `-Inf`.
pub fn r_double(x: f64) -> String {
    if x.is_nan() {
        return "NaN".to_string();
    }
    if x.is_infinite() {
        return if x > 0.0 { "Inf" } else { "-Inf" }.to_string();
    }
    let sign = if x.is_sign_negative() { "-" } else { "" };
    let a = x.abs();
    if a == 0.0 {
        return format!("{sign}0");
    }
    match short_decimal(a) {
        Some(d) => format!("{sign}{d}"),
        None => format!("{sign}{}", hex_double(a)),
    }
}

/// `double -> text`: `x` as a message writes it, the text of [`r_double`]
/// where that is a decimal, and otherwise `x` rounded to 15 significant
/// digits, as R's `format(x, digits = 15)` rounds it: `0.3` for `0.1 + 0.2`
/// and `0.333333333333333` for `1 / 3`.
pub fn r_double_shown(x: f64) -> String {
    let a = x.abs();
    if a == 0.0 || !a.is_finite() || short_decimal(a).is_some() {
        return r_double(x);
    }
    let rounded = format!("{a:.14e}");
    let (m, e) = rounded.split_once('e').unwrap_or((&rounded, "0"));
    let digits = m.replace('.', "");
    let sign = if x.is_sign_negative() { "-" } else { "" };
    let text = decimal(digits.trim_end_matches('0'), e.parse().unwrap_or(0));
    format!("{sign}{text}")
}

/// `positive finite double -> decimal`: the shortest decimal of at most 15
/// significant digits that reads back to `a`, in [`r_double`]'s form; `None`
/// where it needs more digits or its exponent, applied to its digits as a
/// whole number, lies outside ±22.
fn short_decimal(a: f64) -> Option<String> {
    let (digits, k) = (0..15usize).find_map(|p| {
        let s = format!("{a:.p$e}");
        if s.parse::<f64>().ok()? != a {
            return None;
        }
        let (m, e) = s.split_once('e')?;
        Some((m.replace('.', ""), e.parse::<i32>().ok()?))
    })?;
    let n = i32::try_from(digits.len()).ok()?;
    (-22..=22)
        .contains(&(k - (n - 1)))
        .then(|| decimal(&digits, k))
}

/// `(digits, exponent) -> decimal`: the number whose first digit stands at
/// `10^k`, fixed for `k` from -6 to 14 and otherwise scientific with a signed
/// exponent.
pub(crate) fn decimal(digits: &str, k: i32) -> String {
    let zeros = |n: i32| "0".repeat(usize::try_from(n).unwrap_or(0));
    let n = i32::try_from(digits.len()).unwrap_or(i32::MAX);
    if (-6..15).contains(&k) {
        if k < 0 {
            format!("0.{}{digits}", zeros(-k - 1))
        } else if k + 1 >= n {
            format!("{digits}{}", zeros(k + 1 - n))
        } else {
            let (whole, frac) = digits.split_at(usize::try_from(k + 1).unwrap_or(0));
            format!("{whole}.{frac}")
        }
    } else {
        let (first, rest) = digits.split_at(1);
        let dot = if rest.is_empty() { "" } else { "." };
        let esign = if k < 0 { '-' } else { '+' };
        format!("{first}{dot}{rest}e{esign}{}", k.unsigned_abs())
    }
}

/// `positive finite double -> hexadecimal`: `a` in R's hexadecimal form, the
/// 52 bits of its fraction in hexadecimal digits without trailing zeros:
/// `0x1.<digits>p<exponent>` for a normal number and
/// `0x0.<digits>p-1022` for a subnormal one.
fn hex_double(a: f64) -> String {
    let bits = a.to_bits();
    let field = i32::try_from((bits >> 52) & 0x7ff).unwrap_or(0);
    let frac = format!("{:013x}", bits & ((1u64 << 52) - 1));
    let frac = frac.trim_end_matches('0');
    let dot = if frac.is_empty() { "" } else { "." };
    if field == 0 {
        format!("0x0{dot}{frac}p-1022")
    } else {
        let e = field - 1023;
        let esign = if e < 0 { '-' } else { '+' };
        format!("0x1{dot}{frac}p{esign}{}", e.unsigned_abs())
    }
}

/// `type -> type`: `t` under its options, the type of the R form that holds
/// a value of `t` or its missing value.
fn bare(t: &crate::ir::FieldType) -> &crate::ir::FieldType {
    match t {
        crate::ir::FieldType::Option { inner } => bare(inner),
        t => t,
    }
}

/// The writer of a double in a literal: [`r_double`] in the source of a
/// declaration, and [`r_double_shown`] in a message and a print.
type DoubleText = fn(f64) -> String;

/// `(literal, type, present, double) -> source`: one item of a vector of the
/// scalar type `ty` as R source inside the vector: `TRUE` or `FALSE`, an integer
/// with `L`, a double as `double` writes it, a position from 1 with `L`,
/// a string in R's print form, and of a date, a date-time, or a civil
/// date-time the string that its reader takes. A missing item is `NA` where the vector holds an item that
/// is `present`, and the typed `NA` of the vector's storage otherwise, as
/// R's `deparse()` writes it. `None` for an item of another kind.
fn r_item(
    l: &crate::ir::Literal,
    ty: &crate::ir::FieldType,
    present: bool,
    double: DoubleText,
) -> Option<String> {
    use crate::canonical::{civil_datetime_text, date_text, datetime_text};
    use crate::ir::{FieldType as T, Literal as L};
    Some(match (ty, l) {
        (_, L::Null) if present => "NA".to_string(),
        (T::Logical, L::Null) => "NA".to_string(),
        (T::Integer(_) | T::Position, L::Null) => "NA_integer_".to_string(),
        (T::Double(_), L::Null) => "NA_real_".to_string(),
        (
            T::Character(_)
            | T::Date
            | T::Posixct { .. }
            | T::PosixctOpen { .. }
            | T::CivilDatetime,
            L::Null,
        ) => "NA_character_".to_string(),
        (T::Logical, L::Logical(b)) => if *b { "TRUE" } else { "FALSE" }.to_string(),
        (T::Integer(_), L::Integer(i)) => format!("{i}L"),
        (T::Double(_), L::Double(x)) => double(x.get()),
        (T::Position, L::Integer(p)) => format!("{}L", i64::from(*p) + 1),
        (T::Character(_), L::Character(s)) => r_string(s),
        (T::Date, L::Date(days)) => r_string(&date_text(i64::from(*days))),
        (T::Posixct { .. } | T::PosixctOpen { .. }, L::Datetime { micros, .. }) => {
            r_string(&datetime_source(&datetime_text(*micros)))
        }
        (T::CivilDatetime, L::CivilDatetime(micros)) => {
            r_string(&datetime_source(&civil_datetime_text(*micros)))
        }
        _ => return None,
    })
}

/// `(items, names, empty) -> source`: the item alone for one item without a
/// name, `empty` for none, and `c(...)` otherwise, each named item
/// `name = item`.
fn r_combine(items: Vec<String>, names: Option<&[Option<&str>]>, empty: &str) -> String {
    match (items.len(), names) {
        (0, _) => empty.to_string(),
        (1, None) => items.into_iter().next().unwrap_or_default(),
        (_, None) => format!("c({})", items.join(", ")),
        (_, Some(names)) => {
            let items: Vec<String> = (items.into_iter().zip(names))
                .map(|(item, n)| format!("{} = {item}", r_name(n.unwrap_or("NA"))))
                .collect();
            format!("c({})", items.join(", "))
        }
    }
}

/// `(items, zone, names) -> source`: the R source of a `POSIXct` vector of the
/// date-times `items`, each named by `names` where it is given, whose `tzone`
/// is `zone` ([`posixct_source()`]): the zone's name, `""`, or no `tzone`
/// (`None`). `None` where an item is no date-time.
pub fn datetimes_source(
    items: &[crate::ir::Literal],
    zone: Option<&str>,
    names: Option<&[Option<&str>]>,
) -> Option<String> {
    let ty = crate::ir::FieldType::PosixctOpen {
        round_to_microsecond: false,
    };
    let present = items.iter().any(|x| !matches!(x, crate::ir::Literal::Null));
    let texts = (items.iter())
        .map(|x| r_item(x, &ty, present, r_double))
        .collect::<Option<Vec<_>>>()?;
    Some(posixct_source(
        &r_combine(texts, names, "character(0)"),
        zone,
    ))
}

/// `(items, element, names) -> source`: the R source of an atomic vector of
/// the scalar type `element` (under its options) whose items are `items`,
/// each named by `names` where it is given, which R reads back to the stored
/// R form of the vector: `c(...)`, one item alone, or the empty vector of the
/// storage (`logical(0)`, `integer(0)`, `numeric(0)`, `character(0)`); a
/// date in `as.Date()`, a civil date-time in `r8as_civil()`, and a date-time
/// in `as.POSIXct()` with the type's zone, or of `type_posixct_open()` the
/// zone of its first item that states one, an unset zone `""`. `None` for
/// another element type or an item of another kind.
pub fn vector_source(
    items: &[crate::ir::Literal],
    element: &crate::ir::FieldType,
    names: Option<&[Option<&str>]>,
) -> Option<String> {
    vector_text(items, element, names, r_double)
}

/// [`vector_source`] as a print writes it, each double by [`r_double_shown`].
pub fn vector_shown(
    items: &[crate::ir::Literal],
    element: &crate::ir::FieldType,
    names: Option<&[Option<&str>]>,
) -> Option<String> {
    vector_text(items, element, names, r_double_shown)
}

/// [`vector_source`], each double by `double`.
fn vector_text(
    items: &[crate::ir::Literal],
    element: &crate::ir::FieldType,
    names: Option<&[Option<&str>]>,
    double: DoubleText,
) -> Option<String> {
    use crate::ir::{FieldType as T, Literal as L};
    let element = bare(element);
    if let T::Posixct { zone, .. } = element {
        return datetimes_source(items, Some(zone.as_deref().unwrap_or("")), names);
    }
    if let T::PosixctOpen { .. } = element {
        let zone = items.iter().find_map(|x| match x {
            L::Datetime { zone, .. } => zone.as_deref(),
            _ => None,
        });
        return datetimes_source(items, Some(zone.unwrap_or("")), names);
    }
    let present = items.iter().any(|x| !matches!(x, L::Null));
    let texts = (items.iter())
        .map(|x| r_item(x, element, present, double))
        .collect::<Option<Vec<_>>>()?;
    Some(match element {
        T::Logical => r_combine(texts, names, "logical(0)"),
        T::Integer(_) | T::Position => r_combine(texts, names, "integer(0)"),
        T::Double(_) => r_combine(texts, names, "numeric(0)"),
        T::Character(_) => r_combine(texts, names, "character(0)"),
        T::Date => format!("as.Date({})", r_combine(texts, names, "character(0)")),
        T::CivilDatetime => {
            let x = format!("r8as_civil({})", r_combine(texts, None, "character(0)"));
            match names {
                Some(n) if !items.is_empty() => {
                    let n = n.iter().map(|n| n.map(r_string).unwrap_or("NA".into()));
                    format!(
                        "structure({x}, names = {})",
                        r_combine(n.collect(), None, "")
                    )
                }
                _ => x,
            }
        }
        _ => return None,
    })
}

/// `(cells, levels, ordered) -> source`: the R source of a factor whose
/// cells are `cells`, each the level it names or [`Literal::Null`] for a
/// missing cell, over the `levels` in order: `factor(cells, levels = )`,
/// with `ordered = TRUE` for an ordered factor. `None` where a cell is no
/// string.
///
/// [`Literal::Null`]: crate::ir::Literal::Null
pub fn factor_source(
    cells: &[crate::ir::Literal],
    levels: &[Box<str>],
    ordered: bool,
) -> Option<String> {
    use crate::ir::{CharacterType, FieldType as T, Literal as L};
    let character = T::Character(CharacterType::default());
    let levels: Vec<L> = levels.iter().map(|l| L::Character(l.clone())).collect();
    Some(format!(
        "factor({}, levels = {}{})",
        vector_source(cells, &character, None)?,
        vector_source(&levels, &character, None)?,
        if ordered { ", ordered = TRUE" } else { "" }
    ))
}

/// `(items, names) -> source`: `list(...)` of the sources `items`, each named
/// by `names` where it is given. An empty list with names is
/// `structure(list(), names = character(0))`, since a map without entries
/// keeps its names in R.
fn list_source(items: Vec<String>, names: Option<&[Option<&str>]>) -> String {
    match names {
        Some([]) => empty_named("list()"),
        Some(names) => {
            let items = (items.iter().zip(names))
                .map(|(x, n)| format!("{} = {x}", r_name(n.unwrap_or("NA"))));
            format!("list({})", items.collect::<Vec<_>>().join(", "))
        }
        None => format!("list({})", items.join(", ")),
    }
}

/// The R source of the empty vector or list `empty` with names.
fn empty_named(empty: &str) -> String {
    format!("structure({empty}, names = character(0))")
}

/// `value -> source`: the R source of a value without a declared type, of
/// `type_semi_structured()` or of an extension, which R reads back to its
/// stored form: `NULL`, `TRUE`, `1L`, a double by [`r_double`], a string by
/// [`r_string`], and a list or a map as `list(...)` of its items; `None` for
/// a value of another kind.
pub fn untyped_source(l: &crate::ir::Literal) -> Option<String> {
    untyped_text(l, r_double)
}

/// [`untyped_source`], each double by `double`.
fn untyped_text(l: &crate::ir::Literal, double: DoubleText) -> Option<String> {
    use crate::ir::Literal as L;
    Some(match l {
        L::Null => "NULL".to_string(),
        L::Logical(b) => if *b { "TRUE" } else { "FALSE" }.to_string(),
        L::Integer(i) => format!("{i}L"),
        L::Double(x) => double(x.get()),
        L::Character(t) => r_string(t),
        L::List(items) => list_source(
            (items.iter())
                .map(|x| untyped_text(x, double))
                .collect::<Option<_>>()?,
            None,
        ),
        L::Map(members) | L::Record(members) => {
            let names: Vec<_> = members.iter().map(|(k, _)| Some(&**k)).collect();
            let items = members.iter().map(|(_, x)| untyped_text(x, double));
            list_source(items.collect::<Option<_>>()?, Some(&names))
        }
        _ => return None,
    })
}

/// `(items, element, shape, dimnames, matrix, double) -> source`: the R
/// source of a dense matrix or array, its `items` of the scalar type `element` in
/// column-major order: `matrix(c(...), nrow = 2)`, with `ncol = ` where it
/// holds no item, which `nrow` leaves open; `array(c(...), dim = c(2, 2, 2))`;
/// and `structure(..., dim = )` for dates and date-times, whose class
/// `matrix()` and `array()` drop. `dimnames = list(...)` follows where the
/// value has names. `None` for an item of another kind.
fn dense_source(
    items: &[crate::ir::Literal],
    element: &crate::ir::FieldType,
    shape: &[u64],
    dimnames: Option<&[crate::ir::Literal]>,
    matrix: bool,
    double: DoubleText,
) -> Option<String> {
    use crate::ir::{CharacterType, FieldType as T, Literal as L};
    let mut args = vec![vector_text(items, element, None, double)?];
    let extents = || r_combine(shape.iter().map(u64::to_string).collect(), None, "");
    let function = match (bare(element), shape) {
        (T::Date | T::Posixct { .. } | T::PosixctOpen { .. } | T::CivilDatetime, _) => {
            args.push(format!("dim = {}", extents()));
            "structure"
        }
        (_, [rows, columns]) if matrix => {
            args.push(format!("nrow = {rows}"));
            if items.is_empty() {
                args.push(format!("ncol = {columns}"));
            }
            "matrix"
        }
        _ => {
            args.push(format!("dim = {}", extents()));
            "array"
        }
    };
    if let Some(names) = dimnames {
        let character = T::Character(CharacterType::default());
        let names = (names.iter())
            .map(|d| match d {
                L::List(names) => vector_source(names, &character, None),
                _ => Some("NULL".to_string()),
            })
            .collect::<Option<_>>()?;
        args.push(format!("dimnames = {}", list_source(names, None)));
    }
    Some(format!("{function}({})", args.join(", ")))
}

impl Syntax for RSyntax {
    fn path(&self, segments: &[Segment]) -> String {
        format!("`{}`", r_path(segments))
    }
    /// R's source of a literal, which R reads back to the stored R form of
    /// the value (`r/src/rust/src/literal.rs`): a scalar (`TRUE`, `1L`,
    /// `0.5`, `"a"`), a position from 1, `as.Date("...")`,
    /// `r8as_civil("...")`, the source of a `POSIXct` with its zone
    /// ([`posixct_source()`]), a vector of a scalar type
    /// ([`vector_source()`]), a factor ([`factor_source()`]), raw as
    /// `as.raw(c(0x01, 0xff))`, a sorted map of a scalar type as its vector
    /// with names, a matrix or an array (`dense_source()`), a
    /// semi-structured value ([`untyped_source()`]), and any other vector or
    /// map as `list(...)` of its items. `None` for a value of a named type
    /// that `named` does not write, and for a value that holds one.
    fn literal(
        &self,
        l: &crate::ir::Literal,
        ty: &crate::ir::FieldType,
        named: super::NamedText<'_>,
        is_source: bool,
    ) -> Option<String> {
        use crate::ir::{FieldType as T, Literal as L};
        let ty = bare(ty);
        let double: DoubleText = if is_source { r_double } else { r_double_shown };
        // The missing value of an item of a list is `NA` at a scalar type and
        // `NULL` at another.
        let items = |items: &[&L], element: &T| -> Option<Vec<String>> {
            (items.iter())
                .map(|x| match x {
                    L::Null if !bare(element).is_scalar() => Some("NULL".to_string()),
                    x => self.literal(x, element, named, is_source),
                })
                .collect()
        };
        match (ty, l) {
            (T::SemiStructured, l) => untyped_text(l, double),
            (T::Raw, L::Raw(bytes)) => Some(match bytes.len() {
                0 => "raw(0)".to_string(),
                _ => {
                    let bytes = bytes.iter().map(|b| format!("0x{b:02x}")).collect();
                    format!("as.raw({})", r_combine(bytes, None, ""))
                }
            }),
            (T::Vec { element, .. }, L::List(xs)) if bare(element).is_scalar() => {
                vector_text(xs, element, None, double)
            }
            (T::Vec { element, .. }, L::List(xs)) => {
                let xs: Vec<&L> = xs.iter().collect();
                Some(list_source(items(&xs, element)?, None))
            }
            (T::BtreeMap { value, .. }, L::Map(m)) if bare(value).is_scalar() => {
                let names: Vec<_> = m.iter().map(|(k, _)| Some(&**k)).collect();
                let xs: Vec<L> = m.iter().map(|(_, x)| x.clone()).collect();
                let text = vector_text(&xs, value, Some(&names), double)?;
                Some(if m.is_empty() {
                    empty_named(&text)
                } else {
                    text
                })
            }
            (T::BtreeMap { value, .. } | T::IndexMap { value, .. }, L::Map(m)) => {
                let names: Vec<_> = m.iter().map(|(k, _)| Some(&**k)).collect();
                let xs: Vec<&L> = m.iter().map(|(_, x)| x).collect();
                Some(list_source(items(&xs, value)?, Some(&names)))
            }
            (
                T::Matrix { element, .. } | T::Array { element, .. },
                L::Dense {
                    shape,
                    data,
                    dimnames,
                },
            ) => dense_source(
                data,
                element,
                shape,
                dimnames.as_deref(),
                matches!(ty, T::Matrix { .. }),
                double,
            ),
            (
                T::Factor {
                    levels, ordered, ..
                },
                L::List(cells),
            ) => factor_source(cells, levels, *ordered),
            (T::FactorOpen { ordered, .. }, L::Factor { levels, codes }) => {
                let cells: Vec<L> = (codes.iter())
                    .map(|&c| match c {
                        crate::access::MISSING_CODE => Some(L::Null),
                        c => (usize::try_from(c).ok())
                            .and_then(|c| levels.get(c.checked_sub(1)?))
                            .map(|l| L::Character(l.clone())),
                    })
                    .collect::<Option<_>>()?;
                factor_source(&cells, levels, *ordered)
            }
            (t, l) if t.is_scalar() => vector_text(std::slice::from_ref(l), t, None, double),
            (t, l) => named(l, t),
        }
    }
    fn lit(&self, x: &Lit) -> String {
        match x {
            Lit::Num(n) => super::number_text(*n),
            Lit::Str(t) => r_string(t),
        }
    }
    fn shown(&self, x: &Shown) -> String {
        match x {
            Shown::Length(n) => format!("length {n}"),
            Shown::Dim(d) => d.iter().map(u64::to_string).collect::<Vec<_>>().join(" x "),
            Shown::Other => "a value of another kind".to_string(),
            _ => shown_value(x).unwrap_or_default(),
        }
    }
    fn name(&self, n: &str) -> String {
        format!("`{}`", r_name(n))
    }
    fn base(&self) -> u64 {
        1
    }
    fn call(&self, e: &CallExpr) -> String {
        Writer::write(self, e)
    }
    fn call_line(&self, e: &CallExpr) -> String {
        Writer::write_line(self, e)
    }
    fn function(&self, qualified: &str) -> String {
        match qualified.rsplit_once("::") {
            Some(("base", name)) => format!("{name}()"),
            Some((ns, _)) if ns != NAMESPACE => format!("{qualified}()"),
            _ => format!("{}()", r_function(qualified)),
        }
    }
    /// R's code of each action: `as.list()`, which keeps each item's kind and
    /// the vector's names; `r8map(split(x, x[[key]]), f)`; `x[c("a")]` and
    /// `x[, c("a")]` for columns by name; and the statements and the code of
    /// the methods below.
    fn action(&self, a: &super::action::HostAction) -> Option<String> {
        use super::action::HostAction as A;
        match a {
            A::VectorAsList { .. } => Some("as.list()".to_string()),
            A::IntegerAsDouble { .. } => Some("as.double()".to_string()),
            A::MapOverGroups => Some("r8map(split(x, x[[key]]), f)".to_string()),
            A::RemoveAttributes { found } => self.attributes_removal(found),
            A::ParquetReadExcept { file, left_out } => self.parquet_read_except(file, left_out),
            A::FactorLabels => Some("as.character()".to_string()),
            A::Unorder => Some("factor(x, ordered = FALSE)".to_string()),
            A::Order => Some("as.ordered()".to_string()),
            A::PlainDataFrame => Some("as.data.frame(x)".to_string()),
            A::FactorOfLevels {
                levels: Some(levels),
            } => {
                let items: Vec<String> = levels.iter().map(|l| self.lit(l)).collect();
                Some(format!("factor(x, levels = c({}))", items.join(", ")))
            }
            A::FactorOfLevels { levels: None } => Some("factor(x, levels = )".to_string()),
            A::NanToNa => Some("x[is.nan(x)] <- NA".to_string()),
            A::OneZone => Some(".POSIXct(unlist(x), tz = attr(x[[1]], \"tzone\"))".to_string()),
            // R's `round()` rounds half to even, as the permission
            // `round_to_microsecond` and the type's flag do
            // (`crate::access::micros_nearest()`), so the three give the same
            // instants.
            A::RoundMicroseconds => {
                Some(".POSIXct(round(unclass(x) * 1e6) / 1e6, tz = attr(x, \"tzone\"))".to_string())
            }
            A::IndexByNames { names, matrix } => {
                let names = self.call(&crate::diagnostic::call::CallExpr::from(names.as_slice()));
                Some(if *matrix {
                    format!("x[, {names}]")
                } else {
                    format!("x[{names}]")
                })
            }
            A::ColumnNamesAt { of, index } => {
                let index = (index.as_deref())
                    .map(|i| self.call(i))
                    .filter(|i| i.chars().count() <= 40);
                Some(format!("names({of})[{}]", index.as_deref().unwrap_or("i")))
            }
        }
    }
    /// `1L`, which R reads back as an integer.
    fn integer(&self, i: i32) -> String {
        format!("{i}L")
    }
    fn double(&self, x: f64) -> String {
        r_double_shown(x)
    }
    fn source_double(&self, x: f64) -> String {
        r_double(x)
    }
    fn string(&self, s: &str) -> String {
        r_string(s)
    }
    /// A syntactic R name other than `...` and `..1`, `..2`, and so on, which
    /// R reads as the arguments of a function's `...`.
    fn is_identifier(&self, name: &str) -> bool {
        let dots = name
            .strip_prefix("..")
            .is_some_and(|n| n == "." || (!n.is_empty() && n.bytes().all(|b| b.is_ascii_digit())));
        crate::name::is_syntactic_r_name(name) && !dots
    }
    fn spelling(
        &self,
        op: crate::ir::Operator,
        form: crate::rules::spelling::Form,
    ) -> Option<&'static str> {
        use crate::rules::spelling::{Form, VARIADIC, r_spelling};
        match VARIADIC.iter().find(|v| v.0 == op) {
            Some(v) if form == Form::Function => Some(v.1),
            _ => r_spelling(op, form),
        }
    }
    fn missing_value(&self) -> &'static str {
        "NA"
    }
    fn missing_word(&self) -> &'static str {
        "`NA`"
    }
    fn notation(&self) -> super::Notation {
        super::Notation::R
    }
    fn host(&self) -> &'static str {
        "R"
    }
    fn function_example(&self) -> Option<&'static str> {
        Some("function(x = arg(type_double())) x")
    }
}

impl RSyntax {
    /// The statements, on one line, that remove the attributes and the bits
    /// `found` from the value `x`, in place, joined by `; `: `unname(x)` for
    /// names, `rownames(x) <- NULL` for a data frame's row names,
    /// `attr(x, "label") <- NULL` for another attribute,
    /// `attributes(x)[c("a", "b")] <- NULL` for several,
    /// `names(dimnames(x)) <- NULL` for the names of a matrix's `dimnames`,
    /// `attr(attr(x, "a"), "b") <- NULL` for another
    /// attribute of an attribute, and `x <- asS3(x)` for the S4 bit; `None`
    /// where `found` holds none of them. `attr<-` and `attributes<-` are
    /// primitives that no method of R8's values intercepts.
    fn attributes_removal(&self, found: &[crate::access::HostAttribute]) -> Option<String> {
        let own: Vec<&str> = found
            .iter()
            .filter(|a| !a.bit && a.of.is_none())
            .map(|a| a.name.as_str())
            .collect();
        let mut out = match own.as_slice() {
            [] => Vec::new(),
            ["names"] => vec!["unname(x)".to_string()],
            ["row.names"] => vec!["rownames(x) <- NULL".to_string()],
            [a] => vec![format!("attr(x, {}) <- NULL", r_string(a))],
            _ => {
                let quoted: Vec<String> = own.iter().map(|a| r_string(a)).collect();
                vec![format!("attributes(x)[c({})] <- NULL", quoted.join(", "))]
            }
        };
        for a in found {
            match (&a.of, a.bit) {
                (Some(of), false) if of == "dimnames" && a.name == "names" => {
                    out.push("names(dimnames(x)) <- NULL".to_string());
                }
                (Some(of), false) => out.push(format!(
                    "attr(attr(x, {}), {}) <- NULL",
                    r_string(of),
                    r_string(&a.name)
                )),
                (None, true) if a.name == "S4" => out.push("x <- asS3(x)".to_string()),
                _ => {}
            }
        }
        (!out.is_empty()).then(|| out.join("; "))
    }
    /// arrow's reader of the file, and `r8set_types()`. Where no column is
    /// left out: `x <- arrow::read_parquet("f.parquet"); r8set_types(x, types
    /// = )`. Otherwise arrow's dataset, which selects by name, with the
    /// columns other than `left_out`: `d <- arrow::open_dataset("f.parquet");
    /// x <- as.data.frame(d[, setdiff(names(d), c("s", "l"))]); r8set_types(x,
    /// types = )`. More than [`PARQUET_NAMED`] columns left out are selected
    /// by a test of each field's Arrow type (`arrow_type_test()`), so that
    /// the code is bounded for a wide file. arrow's `read_parquet(col_select =
    /// )` reads the positions of the fields it selects as positions of leaf
    /// columns, so that a nested column before a selected one shifts the
    /// selection (arrow 26.0.1).
    fn parquet_read_except(
        &self,
        file: &str,
        left_out: &[(String, super::ArrowType)],
    ) -> Option<String> {
        let file = r_string(file);
        if left_out.is_empty() {
            return Some(format!(
                "x <- arrow::read_parquet({file}); r8set_types(x, types = )"
            ));
        }
        let kept = match arrow_type_test(left_out) {
            Some(test) if left_out.len() > PARQUET_NAMED => {
                format!("names(d)[vapply(d$schema$fields, function(f) {test}, NA)]")
            }
            _ => {
                let names: Vec<String> = left_out.iter().map(|(n, _)| r_string(n)).collect();
                format!("setdiff(names(d), c({}))", names.join(", "))
            }
        };
        Some(format!(
            "d <- arrow::open_dataset({file}); x <- as.data.frame(d[, {kept}]); \
             r8set_types(x, types = )"
        ))
    }
}

/// The most columns that R's code of a read of a Parquet file without some of
/// its columns names (`RSyntax::parquet_read_except()`); more are selected by
/// their Arrow types.
pub const PARQUET_NAMED: usize = 10;

/// R's test of an arrow field `f` that is true for every Arrow type outside
/// the groups of `left_out`: `f$type$num_fields == 0L` leaves out a nested
/// type, and `!inherits(f$type, c("Time32", "Time64"))` the classes of arrow's
/// R package for a time and bytes (`Binary`, `LargeBinary`, `FixedSizeBinary`).
/// None where a column of `left_out` is of [`super::ArrowType::Other`], which no test of
/// its group selects.
fn arrow_type_test(left_out: &[(String, super::ArrowType)]) -> Option<String> {
    use super::ArrowType;
    let has = |t: ArrowType| left_out.iter().any(|(_, a)| *a == t);
    if has(ArrowType::Other) {
        return None;
    }
    let mut tests = Vec::new();
    if has(ArrowType::Nested) {
        tests.push("f$type$num_fields == 0L".to_string());
    }
    let mut classes: Vec<&str> = Vec::new();
    if has(ArrowType::Time) {
        classes.extend(["Time32", "Time64"]);
    }
    if has(ArrowType::Binary) {
        classes.extend(["Binary", "LargeBinary", "FixedSizeBinary"]);
    }
    if !classes.is_empty() {
        let quoted: Vec<String> = classes.iter().map(|c| r_string(c)).collect();
        tests.push(format!("!inherits(f$type, c({}))", quoted.join(", ")));
    }
    if tests.is_empty() {
        return None;
    }
    Some(tests.join(" && "))
}

/// R's spelling of a call document: `r8to_raven(x, types = list(ratio =
/// type_double(min = 0, allow_missing = TRUE)))`. A function is named by
/// [`r_function`]; a vector of scalars is `c()`, with the names of its elements
/// in double quotes, and consecutive whole numbers `a:b`; any other vector or
/// record is `list()`; a hole is an empty argument, `c("<0.3" = )`; a
/// spliced list is `do.call(f, x)`; and a typed function is the assignment of
/// `new_function()`, each parameter `arg()` of its type and its default.
impl Writer for RSyntax {
    fn expression(&self, e: &crate::ir::Logic) -> String {
        crate::rules::text::text_in(e, self)
    }
    fn function(&self, qualified: &str) -> String {
        r_function(qualified)
    }
    fn symbol(&self, name: &str) -> String {
        r_name(name)
    }
    fn string(&self, s: &str) -> String {
        r_string(s)
    }
    fn boolean(&self, b: bool) -> String {
        (if b { "TRUE" } else { "FALSE" }).to_string()
    }
    fn nothing(&self) -> String {
        "NULL".to_string()
    }
    fn hole(&self, _what: &str) -> String {
        String::new()
    }
    /// `as.difftime(1.5, units = "days")`, in the units of R's `difftime`
    /// (`"secs"`, `"mins"`, `"hours"`, `"days"`, `"weeks"`); a duration of
    /// microseconds, which R's `difftime` has no unit for, as seconds.
    fn duration(&self, value: f64, unit: DurationUnit) -> String {
        let (value, units) = match unit {
            DurationUnit::Microseconds => (value / 1e6, "secs"),
            DurationUnit::Seconds => (value, "secs"),
            DurationUnit::Minutes => (value, "mins"),
            DurationUnit::Hours => (value, "hours"),
            DurationUnit::Days => (value, "days"),
            DurationUnit::Weeks => (value, "weeks"),
        };
        format!(
            "as.difftime({}, units = {})",
            self.number(value),
            r_string(units)
        )
    }
    fn array(&self, items: &[CallExpr], line: bool) -> String {
        // The range `a:b` is checked over every item, so that a long range
        // stays whole in the one-line text.
        let whole: Option<Vec<i64>> = items
            .iter()
            .map(|v| match v {
                CallExpr::Integer(n) => Some(*n),
                CallExpr::Double(f) if f.fract() == 0.0 && f.abs() < 1e15 => Some(*f as i64),
                _ => None,
            })
            .collect();
        if let Some(w) = whole.filter(|w| w.len() >= 2 && w.windows(2).all(|p| p[1] == p[0] + 1)) {
            return format!("{}:{}", w[0], w[w.len() - 1]);
        }
        let written = crate::diagnostic::call::listed(items, line, |v| self.written(v, line));
        if items.iter().all(is_scalar) {
            format!("c({})", written.join(", "))
        } else {
            format!("list({})", written.join(", "))
        }
    }
    fn record(&self, members: &[(String, CallExpr)], more: bool, line: bool) -> String {
        let scalars = members.iter().all(|(_, v)| is_scalar(v));
        let mut written: Vec<String> = members
            .iter()
            .map(|(k, v)| {
                if scalars {
                    format!("{} = {}", r_string(k), self.written(v, line))
                } else {
                    format!("{} = {}", r_name(k), self.written(v, line))
                }
            })
            .collect();
        if more {
            written.push("...".to_string());
        }
        if scalars && (!members.is_empty() || more) {
            format!("c({})", written.join(", "))
        } else {
            format!("list({})", written.join(", "))
        }
    }
    fn splice(&self, function: &str, list: &str) -> String {
        format!("do.call({function}, {list})")
    }
    /// `tys$site`, and `` tys$`a b` `` for a name that is not syntactic.
    fn member(&self, object: &str, name: &str) -> String {
        format!("{object}${}", r_name(name))
    }
    /// `0L`, which R reads back as an integer; beyond R's integers, from
    /// -2147483647 to 2147483647, the double's text, since R reads
    /// `3000000000L` as a double with a warning.
    fn integer(&self, n: i64) -> String {
        if n.unsigned_abs() <= i32::MAX as u64 {
            format!("{n}L")
        } else {
            self.number(n as f64)
        }
    }
    /// `function(x, n = 1L) body`.
    fn function_literal(&self, parameters: &[(String, Option<String>)], body: &str) -> String {
        let parameters: Vec<String> = parameters
            .iter()
            .map(|(p, d)| match d {
                Some(d) => format!("{} = {d}", r_name(p)),
                None => r_name(p),
            })
            .collect();
        format!("function({}) {body}", parameters.join(", "))
    }
    /// `implement(f, T) <- function(x) ...`, the replacement form of
    /// `implement()`.
    fn method(&self, generic: &str, types: &[String], function: &str) -> String {
        let mut args = vec![generic.to_string()];
        args.extend(types.iter().cloned());
        format!("implement({}) <- {function}", args.join(", "))
    }
    fn assign(&self, name: &str, value: &str) -> String {
        format!("{} <- {value}", r_name(name))
    }
    fn typed_function(
        &self,
        name: &str,
        parameters: &[(String, String, Option<String>)],
        body: &str,
        return_type: &str,
    ) -> String {
        let parameters: Vec<String> = parameters
            .iter()
            .map(|(p, t, d)| match d {
                Some(d) => format!("{} = arg({t}, default = {d})", r_name(p)),
                None => format!("{} = arg({t})", r_name(p)),
            })
            .collect();
        format!(
            "{} <- new_function({}, function({}) {body}, return_type = {return_type})",
            r_name(name),
            r_string(name),
            parameters.join(", ")
        )
    }
}

/// `strings -> text`: a `POSIXct` whose `tzone` states no zone, as the line
/// Received writes it: `strings` is the number of its strings, `None` for an
/// attribute that is no character vector; one string is `NA`.
pub fn tzone_found(strings: Option<u64>) -> String {
    match strings {
        None => "a POSIXct whose `tzone` is not text".to_string(),
        Some(1) => "a POSIXct whose `tzone` is NA".to_string(),
        Some(n) => format!(
            "a POSIXct whose `tzone` holds {}",
            crate::message::pluralize(n, "string", "strings")
        ),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A `tzone` that states no zone reads as what it holds.
    #[test]
    fn a_tzone_without_a_zone_reads_as_what_it_holds() {
        let of = |n: Option<u64>| tzone_found(n).replace("a POSIXct whose `tzone` ", "");
        assert_eq!(of(None), "is not text");
        assert_eq!(of(Some(1)), "is NA");
        assert_eq!(of(Some(3)), "holds 3 strings");
        assert_eq!(of(Some(0)), "holds 0 strings");
    }

    /// R's literal of each kind of a declaration's default, and none for an
    /// empty vector or a kind without one; the host-neutral syntax has none.
    #[test]
    fn each_literal_is_r_source() {
        use crate::ir::{CharacterType, DoubleType, FieldType as T, IntegerType, Literal as L};
        let d = |x: f64| L::Double(crate::ir::Double::value(x));
        let int = T::Integer(IntegerType::default());
        let vec_of = |element: T| T::Vec {
            element: Box::new(element),
            min_length: None,
            max_length: None,
            unique: false,
        };
        let cases: Vec<(L, T, Option<&str>)> = vec![
            (L::Logical(true), T::Logical, Some("TRUE")),
            (L::Integer(3), int.clone(), Some("3L")),
            (d(0.5), T::Double(DoubleType::default()), Some("0.5")),
            (
                d(f64::NEG_INFINITY),
                T::Double(DoubleType::default()),
                Some("-Inf"),
            ),
            (d(f64::NAN), T::Double(DoubleType::default()), Some("NaN")),
            (L::Integer(0), T::Position, Some("1L")),
            (
                L::Character("a\"b".into()),
                T::Character(CharacterType::default()),
                Some("\"a\\\"b\""),
            ),
            (L::Date(0), T::Date, Some("as.Date(\"1970-01-01\")")),
            (
                L::CivilDatetime(1_500_000),
                T::CivilDatetime,
                Some("r8as_civil(\"1970-01-01 00:00:01.5\")"),
            ),
            (
                L::Datetime {
                    micros: 0,
                    zone: None,
                },
                T::Posixct {
                    zone: Some("Europe/Paris".into()),
                    round_to_microsecond: false,
                },
                Some(
                    "structure(as.POSIXct(\"1970-01-01 00:00:00\", tz = \"UTC\"), tzone = \"Europe/Paris\")",
                ),
            ),
            (
                L::Datetime {
                    micros: 0,
                    zone: Some("UTC".into()),
                },
                T::PosixctOpen {
                    round_to_microsecond: false,
                },
                Some("as.POSIXct(\"1970-01-01 00:00:00\", tz = \"UTC\")"),
            ),
            (
                L::List(vec![L::Integer(1)].into()),
                vec_of(int.clone()),
                Some("1L"),
            ),
            (
                L::List(vec![L::Integer(1), L::Integer(2)].into()),
                vec_of(int.clone()),
                Some("c(1L, 2L)"),
            ),
            (
                L::List(vec![].into()),
                vec_of(int.clone()),
                Some("integer(0)"),
            ),
            (
                L::List(vec![].into()),
                vec_of(T::Date),
                Some("as.Date(character(0))"),
            ),
            (
                L::List(vec![L::Date(0), L::Null].into()),
                vec_of(T::Option {
                    inner: Box::new(T::Date),
                }),
                Some("as.Date(c(\"1970-01-01\", NA))"),
            ),
            (
                L::List(vec![L::Null].into()),
                vec_of(T::Option {
                    inner: Box::new(T::Double(DoubleType::default())),
                }),
                Some("NA_real_"),
            ),
            (
                L::List(vec![L::Integer(1), L::Null].into()),
                vec_of(T::Option {
                    inner: Box::new(int.clone()),
                }),
                Some("c(1L, NA)"),
            ),
            (
                L::List(vec![L::Null, L::Null].into()),
                vec_of(T::Option {
                    inner: Box::new(T::Character(CharacterType::default())),
                }),
                Some("c(NA_character_, NA_character_)"),
            ),
            (
                L::List(vec![L::CivilDatetime(0)].into()),
                vec_of(T::CivilDatetime),
                Some("r8as_civil(\"1970-01-01 00:00:00\")"),
            ),
            (
                L::List(
                    vec![
                        L::Datetime {
                            micros: 0,
                            zone: None,
                        },
                        L::Null,
                    ]
                    .into(),
                ),
                vec_of(T::Option {
                    inner: Box::new(T::Posixct {
                        zone: None,
                        round_to_microsecond: false,
                    }),
                }),
                Some(
                    "structure(as.POSIXct(c(\"1970-01-01 00:00:00\", NA), tz = \"UTC\"), tzone = \"\")",
                ),
            ),
            (
                L::List(vec![L::Character("a".into()), L::Null].into()),
                T::Factor {
                    levels: vec!["a".into(), "b".into()].into(),
                    ordered: true,
                    missing: true,
                },
                Some("factor(c(\"a\", NA), levels = c(\"a\", \"b\"), ordered = TRUE)"),
            ),
            (
                L::Factor {
                    levels: vec!["x".into()].into(),
                    codes: vec![1, crate::access::MISSING_CODE].into(),
                },
                T::FactorOpen {
                    ordered: false,
                    missing: true,
                },
                Some("factor(c(\"x\", NA), levels = \"x\")"),
            ),
            (
                L::Factor {
                    levels: vec!["x".into()].into(),
                    codes: vec![2].into(),
                },
                T::FactorOpen {
                    ordered: false,
                    missing: false,
                },
                None,
            ),
            (
                L::List(vec![L::List(vec![d(1.0), d(2.0)].into()), L::List(vec![].into())].into()),
                vec_of(vec_of(T::Double(DoubleType::default()))),
                Some("list(c(1, 2), numeric(0))"),
            ),
            (
                L::List(vec![].into()),
                vec_of(vec_of(int.clone())),
                Some("list()"),
            ),
            (
                L::List(vec![L::Raw(vec![1].into())].into()),
                vec_of(T::Raw),
                Some("list(as.raw(0x01))"),
            ),
            (
                L::Integer(1),
                T::Option {
                    inner: Box::new(int.clone()),
                },
                Some("1L"),
            ),
            (
                L::Raw(vec![1, 255].into()),
                T::Raw,
                Some("as.raw(c(0x01, 0xff))"),
            ),
        ];
        for (l, ty, text) in cases {
            assert_eq!(
                RSyntax.literal(&l, &ty, &|_, _| None, true).as_deref(),
                text,
                "{l:?}"
            );
            assert_eq!(
                super::super::Neutral.literal(&l, &ty, &|_, _| None, true),
                None
            );
        }
        // A print writes each double of a literal at 15 digits.
        let shown = |l: &L, ty: &T| RSyntax.literal(l, ty, &|_, _| None, false);
        let doubles = vec_of(T::Double(DoubleType::default()));
        let l = L::List([d(1.0), d(0.1 + 0.2), d(1e300)].into());
        assert_eq!(shown(&l, &doubles).as_deref(), Some("c(1, 0.3, 1e+300)"));
        let l = L::List([d(1.0 / 3.0)].into());
        let text = shown(&l, &T::SemiStructured);
        assert_eq!(text.as_deref(), Some("list(0.333333333333333)"));
        let names = [Some("a"), Some("b c"), None];
        assert_eq!(
            vector_source(
                &[d(1.0 / 3.0), L::Null, d(2.0)],
                &T::Double(DoubleType::default()),
                Some(&names)
            )
            .as_deref(),
            Some("c(a = 0x1.5555555555555p-2, `b c` = NA, `NA` = 2)")
        );
        assert_eq!(
            datetimes_source(&[L::Null], None, None).as_deref(),
            Some("structure(as.POSIXct(NA_character_, tz = \"UTC\"), tzone = NULL)")
        );
    }
    use crate::diagnostic::call::{CallExpr, call, hole, reference, splice, type_object};

    /// A member of the caller's code writes the code in parentheses where its
    /// head is an operator or a keyword, as R's `deparse()` does, and as it
    /// stands for a call, a name, braces, and a member.
    #[test]
    fn a_member_s_object_takes_parentheses_where_it_binds_less_tightly() {
        use crate::diagnostic::call::{member, source, variable};
        let of = |code: &str, head: Option<&str>| {
            RSyntax.write(&member(r_member_object(source(code), head), "site"))
        };
        assert_eq!(
            of("if (flag) tys else tys", Some("if")),
            "(if (flag) tys else tys)$site"
        );
        assert_eq!(of("a + b", Some("+")), "(a + b)$site");
        assert_eq!(of("-a", Some("-")), "(-a)$site");
        assert_eq!(of("a^b", Some("^")), "(a^b)$site");
        assert_eq!(of("a %||% b", Some("%||%")), "(a %||% b)$site");
        assert_eq!(of("make_types()", Some("make_types")), "make_types()$site");
        assert_eq!(of("`my f`(1)", Some("my f")), "`my f`(1)$site");
        assert_eq!(of("{\n    tys\n}", Some("{")), "{\n    tys\n}$site");
        assert_eq!(of("R8::tys", Some("::")), "R8::tys$site");
        assert_eq!(of("f()(1)", None), "f()(1)$site");
        assert_eq!(r_member_object(variable("tys"), Some("+")), variable("tys"));
    }

    /// R's statements that remove attributes and bits: R's own replacement
    /// function for names, row names, and the names of the
    /// `dimnames`, `attr()` or `attributes()` for the others, and `asS3()` for
    /// the S4 bit.
    #[test]
    fn attributes_are_removed_by_r_s_own_statements() {
        use crate::access::HostAttribute as A;
        let removal = |found: Vec<A>| {
            RSyntax.action(&super::super::action::HostAction::RemoveAttributes { found })
        };
        let cases = [
            (vec![A::new("label")], "attr(x, \"label\") <- NULL"),
            (vec![A::new("names")], "unname(x)"),
            (vec![A::new("row.names")], "rownames(x) <- NULL"),
            (
                vec![A::of("names", "dimnames")],
                "names(dimnames(x)) <- NULL",
            ),
            (vec![A::of("b", "a")], "attr(attr(x, \"a\"), \"b\") <- NULL"),
            (vec![A::bit("S4")], "x <- asS3(x)"),
            (
                vec![A::new("a"), A::new("b"), A::bit("S4")],
                "attributes(x)[c(\"a\", \"b\")] <- NULL; x <- asS3(x)",
            ),
            (
                vec![A::new("a"), A::of("names", "dimnames")],
                "attr(x, \"a\") <- NULL; names(dimnames(x)) <- NULL",
            ),
        ];
        for (found, code) in cases {
            assert_eq!(removal(found).as_deref(), Some(code));
        }
        assert_eq!(removal(Vec::new()), None);
        let r = RSyntax;
        let assigned =
            crate::diagnostic::call::assign("x", crate::diagnostic::call::source("f(x)"));
        assert_eq!(Syntax::call(&r, &assigned), "x <- f(x)");
    }

    #[test]
    fn a_function_in_a_sentence_is_named_as_r_calls_it() {
        let r: &dyn Syntax = &RSyntax;
        for (q, written) in [
            ("R8::params", "params()"),
            ("R8::dyn", "type_dyn()"),
            ("R8::register", "r8register()"),
            ("R8::new_trait", "new_trait()"),
            ("R8::read", "r8read()"),
            ("base::c", "c()"),
            ("S7::new_class", "S7::new_class()"),
            ("demo::clip", "demo::clip()"),
        ] {
            assert_eq!(r.function(q), written, "{q}");
        }
        let neutral: &dyn Syntax = &crate::problem::Neutral;
        assert_eq!(neutral.function("R8::dyn"), "R8::dyn()");
    }

    #[test]
    fn a_word_of_the_dialect_has_the_namespace_of_r_s_function() {
        for w in ["median", "sd", "var", "quantile"] {
            assert_eq!(word_namespace(w), "stats");
        }
        for w in ["sum", "mean", "is.na", "n_distinct"] {
            assert_eq!(word_namespace(w), "base");
        }
    }

    #[test]
    fn writes_a_name_bare_where_r_reads_it_as_a_symbol() {
        for bare in ["age", "Sepal.Length", "a_b", ".x", "._", ".", "...", "..1"] {
            assert_eq!(r_name(bare), bare);
        }
        for (n, quoted) in [
            ("if", "`if`"),
            ("TRUE", "`TRUE`"),
            ("function", "`function`"),
            ("NA_real_", "`NA_real_`"),
            ("in", "`in`"),
            (".1a", "`.1a`"),
            ("_a", "`_a`"),
            ("1a", "`1a`"),
            ("Sepal Length", "`Sepal Length`"),
            ("größe", "`größe`"),
            ("a`b", "`a\\`b`"),
            ("a\\b", "`a\\\\b`"),
            ("a\u{202e}\u{200e}b", "`a\\u202e\u{200e}b`"),
            ("", "``"),
        ] {
            assert_eq!(r_name(n), quoted, "{n}");
        }
    }

    #[test]
    fn writes_a_string_as_r_prints_it() {
        assert_eq!(r_string("agee"), "\"agee\"");
        assert_eq!(r_string("a\"b\\c'd"), "\"a\\\"b\\\\c'd\"");
        assert_eq!(
            r_string("\n\t\r\u{7}\u{8}\u{c}\u{b}"),
            "\"\\n\\t\\r\\a\\b\\f\\v\""
        );
        // The other C0 controls and DEL in octal, as R's `print("\001")`.
        assert_eq!(r_string("\u{1}\u{1b}\u{7f}"), "\"\\001\\033\\177\"");
        assert_eq!(r_string("a\0b"), "\"a\\000b\"");
        // Text outside ASCII as it is: a combining mark, a vowel sign, a
        // soft hyphen, a private use, and a tag character print as R prints
        // them.
        for t in [
            "größe 😀 é",
            "e\u{301}",
            "हिंदी",
            "a\u{ad}b",
            "\u{e000}",
            "\u{e0001}",
        ] {
            assert_eq!(r_string(t), format!("\"{t}\""), "{t}");
        }
        // The fixed set: C1 controls, the separators of lines and paragraphs,
        // zero-width characters, the characters that reorder a text, and
        // unassigned code points, as R's `print()` writes them.
        assert_eq!(
            r_string("\u{80}\u{9f}\u{2028}\u{2029}\u{200b}\u{200d}\u{2060}\u{feff}"),
            "\"\\u0080\\u009f\\u2028\\u2029\\u200b\\u200d\\u2060\\ufeff\""
        );
        assert_eq!(
            r_string("\u{202a}\u{202e}\u{2066}\u{2069}\u{378}"),
            "\"\\u202a\\u202e\\u2066\\u2069\\u0378\""
        );
        // The marks of direction are written as they are.
        assert_eq!(
            r_string("a\u{61c}\u{200e}\u{200f}"),
            "\"a\u{61c}\u{200e}\u{200f}\""
        );
        // A literal that holds a Unicode escape writes a C0 control as one
        // too, since R's parser refuses a literal that mixes octal and Unicode
        // escapes.
        assert_eq!(
            r_string("a\u{1}\u{7f}\n\u{202e}"),
            "\"a\\u0001\\u007f\\n\\u202e\""
        );
        // Above U+FFFF, R writes six digits in braces.
        assert_eq!(
            r_string("\u{2fffe}\u{10ffff}"),
            "\"\\U{02fffe}\\U{10ffff}\""
        );
    }

    #[test]
    fn writes_a_path_as_an_r_expression() {
        use super::Held::{Boxed, Unboxed};
        use Segment::{Column, Element, Field, Form, Key};
        assert_eq!(
            r_path(&[Field("kernel".into()), Field("gamma".into())]),
            "kernel$gamma"
        );
        assert_eq!(r_path(&[Field("w".into()), Element(2, Unboxed)]), "w[3]");
        assert_eq!(r_path(&[Field("ps".into()), Element(1, Boxed)]), "ps[[2]]");
        assert_eq!(
            r_path(&[Field("v".into()), Element(0, Boxed), Element(1, Unboxed)]),
            "v[[1]][2]"
        );
        assert_eq!(
            r_path(&[Field("params".into()), Key("k\"ey".into(), None)]),
            "params[[\"k\\\"ey\"]]"
        );
        assert_eq!(
            r_path(&[Column("Sepal Length".into()), Element(0, Unboxed)]),
            "`Sepal Length`[1]"
        );
        assert_eq!(r_path(&[Field("if".into())]), "`if`");
        assert_eq!(
            r_path(&[
                Field("g".into()),
                Form("/levels".into()),
                Element(1, Unboxed)
            ]),
            "levels(g)[2]"
        );
        assert_eq!(
            r_path(&[Field("m".into()), Element(3, Boxed), Form("/name".into())]),
            "names(m)[4]"
        );
        assert_eq!(
            r_path(&[Field("m".into()), Element(3, Boxed), Form("/value".into())]),
            "m[[4]]"
        );
        assert_eq!(r_path(&[]), "");
        // An entry of `$columns` or `$facts` is the column it names.
        assert_eq!(r_path(&[Form("/$columns/t/inner/zone".into())]), "t");
        assert_eq!(
            r_path(&[Field("trial".into()), Form("/$facts/a~1b/unit".into())]),
            "trial$`a/b`"
        );
        assert_eq!(r_path(&[Form("/$columns".into())]), "");
    }

    /// `hexadecimal text -> double`: the reading of [`hex_double`]'s form,
    /// for the round trip of [`r_double`].
    fn read_hex(t: &str) -> f64 {
        let (neg, t) = t.strip_prefix('-').map_or((false, t), |t| (true, t));
        let (m, e) = t.strip_prefix("0x").unwrap().split_once('p').unwrap();
        let (lead, frac) = m.split_once('.').unwrap_or((m, ""));
        let frac = u64::from_str_radix(&format!("{frac:0<13}"), 16).unwrap();
        let e: i32 = e.parse().unwrap();
        let bits = if lead == "0" {
            assert_eq!(e, -1022);
            frac
        } else {
            (u64::try_from(e + 1023).unwrap() << 52) | frac
        };
        let x = f64::from_bits(bits);
        if neg { -x } else { x }
    }

    #[test]
    fn writes_doubles_that_read_back() {
        let cases: [(f64, &str); 34] = [
            (0.0, "0"),
            (-0.0, "-0"),
            (0.1, "0.1"),
            (-2.5, "-2.5"),
            (100.0, "100"),
            (0.0001, "0.0001"),
            (1e-6, "0.000001"),
            (1e-7, "1e-7"),
            (1e14, "100000000000000"),
            (1e15, "1e+15"),
            (1e20, "1e+20"),
            (1e22, "1e+22"),
            (1e23, "0x1.52d02c7e14af6p+76"),
            (1e-22, "1e-22"),
            (1.5e-21, "1.5e-21"),
            (1.5e-22, "0x1.6aad80c11872cp-73"),
            (1e300, "0x1.7e43c8800759cp+996"),
            (0.123_456_789_012_345, "0.123456789012345"),
            (0.123_456_789_012_345_6, "0x1.f9add3746f659p-4"),
            (123_456_789_012_345e-22, "1.23456789012345e-8"),
            (0.1 + 0.2, "0x1.3333333333334p-2"),
            (2_147_483_647.0, "2147483647"),
            (2_147_483_648.0, "2147483648"),
            (9_007_199_254_740_991.0, "0x1.fffffffffffffp+52"),
            (9_007_199_254_740_992.0, "0x1p+53"),
            (f64::MAX, "0x1.fffffffffffffp+1023"),
            (f64::MIN_POSITIVE, "0x1p-1022"),
            (f64::from_bits(1), "0x0.0000000000001p-1022"),
            (f64::from_bits(1 << 51), "0x0.8p-1022"),
            (-f64::from_bits(1), "-0x0.0000000000001p-1022"),
            (
                f64::from_bits(0x000f_ffff_ffff_ffff),
                "0x0.fffffffffffffp-1022",
            ),
            (f64::NAN, "NaN"),
            (f64::INFINITY, "Inf"),
            (f64::NEG_INFINITY, "-Inf"),
        ];
        for (x, text) in cases {
            assert_eq!(r_double(x), text, "{x:e}");
        }
        // Every finite text reads back to its double's bits, the sign of zero
        // included: a decimal by Rust's reader, which rounds correctly, and
        // the hexadecimal form by its definition.
        let mut state = 0x2545_f491_4f6c_dd1d_u64;
        for _ in 0..20_000 {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            let x = f64::from_bits(state);
            if !x.is_finite() {
                continue;
            }
            let t = r_double(x);
            let back = if t.contains("0x") {
                read_hex(&t)
            } else {
                t.parse().unwrap()
            };
            assert_eq!(back.to_bits(), x.to_bits(), "{t}");
        }
        for i in [1.0, 0.5, 3.25, 12.0, 1e-3, 65_536.0] {
            assert!(!r_double(i).contains("0x"), "{i}");
        }
    }

    #[test]
    fn a_message_writes_a_double_at_15_digits() {
        for (x, text) in [
            (0.1 + 0.2, "0.3"),
            (0.7 / 3.0, "0.233333333333333"),
            (-1.0 / 3.0, "-0.333333333333333"),
            (200.0 / 3.0, "66.6666666666667"),
            (1.0 / 3e9, "3.33333333333333e-10"),
            (9_007_199_254_740_991.0, "9.00719925474099e+15"),
            (1e300, "1e+300"),
            (f64::from_bits(1), "4.94065645841247e-324"),
            (100.0, "100"),
            (-0.0, "-0"),
            (f64::INFINITY, "Inf"),
        ] {
            assert_eq!(r_double_shown(x), text, "{x:e}");
        }
    }

    #[test]
    fn writes_literals_and_values_shown() {
        let s = RSyntax;
        assert_eq!(s.lit(&Lit::Num(0.5)), "0.5");
        assert_eq!(s.lit(&Lit::Str("a\u{2fffe}".into())), "\"a\\U{02fffe}\"");
        assert_eq!(s.shown(&Shown::Bool(true)), "TRUE");
        assert_eq!(s.shown(&Shown::Missing), "NA");
        assert_eq!(s.shown(&Shown::Absent), "NULL");
        assert_eq!(s.shown(&Shown::Length(3)), "length 3");
        assert_eq!(
            s.shown(&Shown::String {
                text: "abc".into(),
                cut: true
            }),
            "\"abc...\""
        );
        assert_eq!(s.name("Sepal Length"), "``Sepal Length``");
        assert_eq!(s.name("age"), "`age`");
    }

    #[test]
    fn names_the_functions_of_r8_as_r_does() {
        for (q, r) in [
            ("R8::to_raven", "r8to_raven"),
            ("R8::double", "type_double"),
            ("R8::table", "type_table"),
            ("R8::option", "optional"),
            ("R8::vec", "type_vec"),
            ("R8::Raven", "Raven"),
            ("R8::new_struct", "new_struct"),
            ("R8::arg", "arg"),
            ("R8::.tabular_columns", ".tabular_columns"),
            ("R8::read_table", "r8read_table"),
            ("R8::limits", "limits"),
            ("demo::Vitals", "Vitals"),
            ("as.data.frame", "as.data.frame"),
        ] {
            assert_eq!(r_function(q), r, "{q}");
        }
        for (ns, r, q) in [
            ("R8", "r8upcast", "R8::upcast"),
            ("R8", "type_double", "R8::double"),
            ("R8", "impl", "R8::impl"),
            ("R8", "Raven", "R8::Raven"),
            ("R8", "new_struct", "R8::new_struct"),
            ("R8", "r8infer", "R8::infer"),
            ("R8", "demo::Vitals", "demo::Vitals"),
            ("demo", "r8helper", "demo::r8helper"),
            ("R8", "calcs", "R8::calcs"),
            ("R8", "trait_method", "R8::trait_method"),
            ("R8", "implement<-", "R8::implement<-"),
            ("R8", "type_r_double", "R8::r_double"),
        ] {
            assert_eq!(qualified_name(ns, r), q, "{r}");
            assert_eq!(
                r_function(&qualified_name(ns, r)),
                r.rsplit("::").next().unwrap()
            );
        }
        for (q, host, name) in [
            ("R8::map", "R", "r8map"),
            ("R8::map", "python", "map"),
            ("demo::spread", "R", "spread"),
            ("spread", "python", "spread"),
        ] {
            assert_eq!(crate::problem::function_as(q, host), name, "{q} in {host}");
        }
    }

    #[test]
    fn writes_calls_in_r() {
        let s = RSyntax;
        let doc = call(
            "R8::to_raven",
            &[
                ("x", reference("x")),
                (
                    "types",
                    CallExpr::record([(
                        "ratio",
                        call(
                            "R8::double",
                            &[("min", 0.0.into()), ("allow_missing", true.into())],
                        ),
                    )]),
                ),
            ],
        );
        assert_eq!(
            s.call(&doc),
            "r8to_raven(x, types = list(ratio = type_double(min = 0, allow_missing = TRUE)))"
        );
        assert_eq!(
            s.call(&call("R8::Raven", &[("a", vec![1, 2].into())])),
            "Raven(a = 1:2)"
        );
        assert_eq!(s.call(&vec![1, 3].into()), "c(1L, 3L)");
        assert_eq!(
            s.call(&vec![3_000_000_000_i64, -2_147_483_648].into()),
            "c(3000000000, -2147483648)"
        );
        assert_eq!(
            s.call(&CallExpr::Vector(vec!["a".into(), CallExpr::Nothing])),
            "c(\"a\", NULL)"
        );
        assert_eq!(
            s.call(&CallExpr::Vector(vec![vec![1].into(), "a".into()])),
            "list(c(1L), \"a\")"
        );
        assert_eq!(
            s.call(&splice("R8::Raven", reference("x"))),
            "do.call(Raven, x)"
        );
        assert_eq!(
            s.call(&call(
                "R8::convert",
                &[("x", reference("x")), ("type", type_object("demo::Vitals"))]
            )),
            "r8convert(x, type = Vitals)"
        );
        // A record of scalars names its elements in double quotes, and a hole is
        // an empty argument; any other record is a list of R names.
        assert_eq!(
            s.call(&CallExpr::record([(
                "crp",
                CallExpr::Record {
                    members: vec![("<0.3".into(), hole("value")), ("if".into(), hole("value")),],
                    more: true,
                },
            )])),
            "list(crp = c(\"<0.3\" = , \"if\" = , ...))"
        );
        assert_eq!(
            s.call(&CallExpr::record([
                ("if", CallExpr::record([("a", 1.into())])),
                ("Sepal Length", CallExpr::record([("b", 2.into())])),
            ])),
            "list(`if` = c(\"a\" = 1L), `Sepal Length` = c(\"b\" = 2L))"
        );
        assert_eq!(s.call(&reference("if")), "`if`");
        assert_eq!(s.call(&"\u{1}\u{2fffe}".into()), "\"\\u0001\\U{02fffe}\"");
    }

    /// A string that holds U+0000 is refused with the core's sentence, the
    /// string in r8's notation; every other string passes.
    #[test]
    fn a_string_that_holds_u0000_is_refused() {
        assert_eq!(
            r_string_refusal("a\0b").as_deref(),
            Some("\"a\\0b\" is a string that holds U+0000, which no R string holds")
        );
        assert_eq!(r_string_refusal("a\u{1}b"), None);
    }

    /// R holds an integer as a whole double up to 2^53 in magnitude.
    #[test]
    fn an_integer_beyond_the_exact_doubles_is_refused() {
        for n in [0, 1 << 31, (1 << 32) - 1, 1 << 53, -(1 << 53)] {
            assert_eq!(r_whole(n).map(|d| d as i128), Ok(n));
        }
        assert_eq!(
            r_whole((1 << 53) + 1),
            Err(
                "9007199254740993 is beyond 2^53, up to which R holds every integer exactly".into()
            )
        );
        assert!(r_whole(u64::MAX.into()).is_err() && r_whole(i64::MIN.into()).is_err());
    }
}
