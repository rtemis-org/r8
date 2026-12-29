//! The message of the changes that a call made to the values given to it,
//! one per call, of the severity `info` and the kind `conversion`, whose
//! condition class `r8_conversion` every such message shares:
//!
//! ```text
//! Converted 2 values given to `demo::Visit`. [converted]
//!   `age`: 3 whole doubles stored as integers [stored_as_integer]
//!   `sex`: levels "male", "female" reordered to "female", "male" [levels_reordered]
//! ```
//!
//! A host collects a call's changes ([`crate::validate::Change`]) in
//! [`Conversions`], by the type or function each was given to or returned
//! by, and raises the message once the call's work is done. The message
//! groups the changes by their kind, the changes that a permission argument
//! asked for first ([`Change::is_permitted()`]): a kind of one change states it
//! on its line, and a kind of several names their paths, the first
//! [`LISTED`](crate::problem::LISTED) of them, and states what each became:
//!
//! ```text
//! Converted 4 values given to `demo::Visit`. [converted]
//!   `sex`: levels "male", "female" reordered to "female", "male" [levels_reordered]
//!   `age`, `n`, and `k`: whole doubles stored as integers [stored_as_integer]
//! ```
//!
//! At a host's higher verbosity, each change has a line of its own
//! ([`Conversions::record()`]). The message's condition carries every change
//! as data ([`Conversions::rows()`]).
//!
//! Every call signals its message, so that every handler of the host sees
//! every change. A message that no handler takes prints when one of its
//! changes is new to the host's current command, such as a top-level
//! expression of R, and is counted otherwise ([`Throttle`]), a change known
//! by its subject and its code, so that a loop that converts another column
//! at each call prints once; when the command ends, one message states the
//! counted calls:
//!
//! ```text
//! Converted values given to `demo::Point` in 10,999 further calls. [converted_repeated]
//!   `x`: 10,999 integers stored as doubles [stored_as_double]
//! ```

use std::hash::BuildHasher;

use hashbrown::{DefaultHashBuilder, HashTable};

use super::{Diagnostic, Kind, Severity};
use crate::message::group_digits;
use crate::metadata::factor_words;
use crate::name_index::{SCAN_LEN, SCANS};
use crate::problem::{Lit, NameOrder, Syntax, levels_text, listed_values, series};
use crate::validate::{Change, Converted, Items};

/// The phrase of one, such as `an integer`, for `n` 1, and otherwise `n` and the
/// noun of several, such as `3 integers`.
fn article_or_count(n: u64, one: &str, many: &str) -> String {
    if n == 1 {
        one.to_string()
    } else {
        format!("{} {many}", group_digits(n))
    }
}

/// The levels of a factor as a message lists them.
fn levels(items: &[String], ordered: bool, s: &dyn Syntax) -> String {
    let (shown, total) = listed_values(items);
    let shown: Vec<Lit> = shown.into_iter().map(Lit::Str).collect();
    levels_text(&shown, total, ordered, &|x| s.lit(x))
}

/// What a change makes of the value given: "3 whole doubles stored as
/// integers".
pub fn what(c: &Converted, s: &dyn Syntax) -> String {
    match c {
        Converted::Integers { count } => format!(
            "{} stored as {}",
            article_or_count(*count, "a whole double", "whole doubles"),
            if *count == 1 {
                "an integer"
            } else {
                "integers"
            }
        ),
        Converted::Doubles {
            count,
            of: Items::Numbers,
        } => format!(
            "{} stored as {}",
            article_or_count(*count, "an integer", "integers"),
            if *count == 1 { "a double" } else { "doubles" }
        ),
        Converted::Doubles { count, of } => {
            let (one, many) = item_nouns(*of);
            if *count == 1 {
                format!("{one} held as an integer, stored as a double")
            } else {
                format!(
                    "{} {many} held as integers, stored as doubles",
                    group_digits(*count)
                )
            }
        }
        Converted::Missing { count } => format!(
            "{} stored as missing",
            article_or_count(*count, "a NaN", "NaN values")
        ),
        Converted::Factor { count } => format!(
            "{} stored as {} of {}",
            article_or_count(*count, "a string", "strings"),
            if *count == 1 { "a level" } else { "levels" },
            factor_words(false, true, s)
        ),
        Converted::Map {
            from_list: true, ..
        } => "a named list stored as a named vector".to_string(),
        Converted::Map {
            from_list: false, ..
        } => "a named vector stored as a named list".to_string(),
        Converted::Rounded { count } => format!(
            "{} to the nearest microsecond",
            article_or_count(*count, "a date-time rounded", "date-times rounded")
        ),
        Converted::Levels {
            given,
            declared,
            ordered,
        } => format!(
            "levels {} reordered to {}",
            levels(given, *ordered, s),
            levels(declared, *ordered, s)
        ),
        Converted::Zone { given, declared } => format!(
            "date-times in {} converted to {}, their instants kept",
            zone_text(given.as_deref(), s),
            zone_text(declared.as_deref(), s)
        ),
        Converted::Attributes { attributes } => format!(
            "{} removed",
            crate::problem::attributes_phrase(attributes, s)
        ),
        Converted::Member => "a member that is not a field, dropped".to_string(),
        Converted::Sorted(order) => format!("names sorted by {}", order.unit()),
        Converted::DataFrame(t) => {
            let mut out = format!("{} stored as a data frame", article(&t.form));
            let dropped: Vec<String> = t.dropped.iter().map(|m| table_meta(m, s)).collect();
            if !dropped.is_empty() {
                out.push_str(&format!(", {} dropped", series(&dropped, "and")));
            }
            out
        }
        // "2 dates of class "IDate", "Date" held as integers, stored as doubles
        // of class "Date"".
        Converted::Class {
            count,
            of,
            class,
            integers,
        } => {
            let (one, many) = item_nouns(*of);
            let items = article_or_count(*count, one, many);
            let (given, stored) = (classes(&class.given, s), classes(&class.stored, s));
            if *integers {
                let (held, as_) = if *count == 1 {
                    ("an integer", "a double")
                } else {
                    ("integers", "doubles")
                };
                format!(
                    "{items} of class {given} held as {held}, stored as {as_} of class {stored}"
                )
            } else {
                format!("{items} of class {given}, stored as class {stored}")
            }
        }
    }
}

/// A zone with its noun: `the zone "UTC"`, or "an unset zone".
fn zone_text(zone: Option<&str>, s: &dyn Syntax) -> String {
    match zone {
        Some(z) => format!("the zone {}", s.lit(&Lit::Str(z.to_string()))),
        None => "an unset zone".to_string(),
    }
}

/// The nouns of one and of several items of a kind.
fn item_nouns(of: Items) -> (&'static str, &'static str) {
    match of {
        Items::Numbers => ("a number", "numbers"),
        Items::Dates => ("a date", "dates"),
        Items::CivilDateTimes => ("a civil date-time", "civil date-times"),
        Items::DateTimes => ("a date-time", "date-times"),
    }
}

/// A host's classes as a message lists them: `"IDate", "Date"`.
fn classes(names: &[String], s: &dyn Syntax) -> String {
    names
        .iter()
        .map(|c| s.lit(&Lit::Str(c.clone())))
        .collect::<Vec<String>>()
        .join(", ")
}

/// A noun phrase with its indefinite article: "a tibble", "a data.table".
fn article(noun: &str) -> String {
    format!("{} {noun}", indefinite_article(noun))
}

/// `noun -> article`: "an" before a noun that begins with a vowel's letter,
/// "a" before another, as a message writes a class: "an `int`".
pub(crate) fn indefinite_article(noun: &str) -> &'static str {
    let vowel = noun
        .chars()
        .next()
        .is_some_and(|c| "aeiouAEIOU".contains(c));
    if vowel { "an" } else { "a" }
}

/// A table's declaration over its columns, as the message of its drop names
/// it: "its groups by `arm`", "its key on `id` and `t`".
fn table_meta(m: &crate::access::TableMeta, s: &dyn Syntax) -> String {
    let names = |c: &[String]| series(&c.iter().map(|n| s.name(n)).collect::<Vec<String>>(), "and");
    match m {
        crate::access::TableMeta::Groups(c) if c.is_empty() => "its groups".to_string(),
        crate::access::TableMeta::Groups(c) => format!("its groups by {}", names(c)),
        crate::access::TableMeta::Key(c) => format!("its key on {}", names(c)),
    }
}

/// What changes of one kind make of the values given, on the line that
/// groups them: "whole doubles stored as integers".
pub fn kind_text(c: &Converted) -> &'static str {
    match c {
        Converted::Integers { .. } => "whole doubles stored as integers",
        Converted::Doubles {
            of: Items::Numbers, ..
        } => "integers stored as doubles",
        Converted::Doubles {
            of: Items::Dates, ..
        } => "dates held as integers, stored as doubles",
        Converted::Doubles {
            of: Items::CivilDateTimes,
            ..
        } => "civil date-times held as integers, stored as doubles",
        Converted::Doubles { .. } => "date-times held as integers, stored as doubles",
        Converted::Missing { .. } => "NaN values stored as missing",
        Converted::Factor { .. } => "strings stored as levels of factors",
        Converted::Map {
            from_list: true, ..
        } => "named lists stored as named vectors",
        Converted::Map {
            from_list: false, ..
        } => "named vectors stored as named lists",
        Converted::Rounded { .. } => "date-times rounded to the nearest microsecond",
        Converted::Levels { .. } => "levels reordered to the declared order",
        Converted::Zone { .. } => "date-times converted to the zone of their type",
        Converted::Attributes { .. } => "attributes removed",
        Converted::Member => "members that are not fields, dropped",
        Converted::Sorted(NameOrder::CodePoint) => "names of maps sorted by code point",
        Converted::DataFrame(_) => "tables stored as data frames",
        Converted::Class { class, .. } if class.is_reordered() => {
            "dates or date-times stored with their classes in their stored order"
        }
        Converted::Class { .. } => "dates or date-times stored without their subclasses",
    }
}

/// The storage or the form that a change converts from and to: `double` to
/// `integer`, a factor's levels given to its declared levels, the names of the
/// attributes removed to `none`, `member` to `none`, or names in `another
/// order` to the type's order, `code point order`.
pub fn from_to(c: &Converted, s: &dyn Syntax) -> (String, String) {
    let pair = |a: &str, b: &str| (a.to_string(), b.to_string());
    match c {
        Converted::Integers { .. } => pair("double", "integer"),
        Converted::Doubles { .. } => pair("integer", "double"),
        Converted::Missing { .. } => pair("NaN", "missing"),
        Converted::Factor { .. } => pair("character", "factor"),
        Converted::Map {
            from_list: true, ..
        } => pair("list", "vector"),
        Converted::Map {
            from_list: false, ..
        } => pair("vector", "list"),
        Converted::Rounded { .. } => pair("below the microsecond", "whole microseconds"),
        Converted::Levels {
            given,
            declared,
            ordered,
        } => (levels(given, *ordered, s), levels(declared, *ordered, s)),
        Converted::Zone { given, declared } => {
            let zone = |z: &Option<String>| z.clone().unwrap_or_else(|| "unset".to_string());
            (zone(given), zone(declared))
        }
        Converted::Attributes { attributes } => (
            attributes
                .iter()
                .map(|a| match &a.of {
                    _ if a.bit => format!("{} bit", a.name),
                    Some(of) => format!("{} of {of}", a.name),
                    None => a.name.clone(),
                })
                .collect::<Vec<String>>()
                .join(", "),
            "none".to_string(),
        ),
        Converted::Member => pair("member", "none"),
        Converted::Sorted(order) => pair("another order", &format!("{} order", order.unit())),
        Converted::DataFrame(t) => (t.form.clone(), "data frame".to_string()),
        Converted::Class { class, .. } => (class.given.join(", "), class.stored.join(", ")),
    }
}

/// One change of a call as data, which the condition of the call's message
/// carries.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Row {
    /// The type or the function, as the host writes it ([`Named::text`]).
    pub subject: String,
    /// Whether the change is to the value that the function returned.
    pub returned: bool,
    /// The path of the value changed as typed segments, empty for the value
    /// itself, from which a host writes its JSON Pointer
    /// ([`crate::problem::pointer`]) and its path in the host's syntax.
    pub segments: Vec<crate::problem::Segment>,
    /// The change's code.
    pub code: &'static str,
    /// The number of items changed, `None` for a change of a factor's
    /// levels, of attributes, of members, or of the order of a map's names
    /// ([`Converted::items`]).
    pub count: Option<u64>,
    /// What the value held ([`from_to()`]).
    pub from: String,
    /// What the value stores.
    pub to: String,
}

/// The type or the function that a call's changes concern, which each host
/// writes in its own syntax ([`Named::text`]).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Named {
    /// A declared type, by its qualified name, such as `demo::Visit`.
    Type(String),
    /// A variant of a declared enum: the enum's qualified name and the
    /// variant's name.
    Variant {
        /// The enum's qualified name, such as `demo::Shape`.
        ty: String,
        /// The variant's name, such as `Circle`.
        variant: String,
    },
    /// A function, by its qualified name, such as `R8::pivot` or `demo::fit`,
    /// or by its name alone, such as the method of a trait.
    Function(String),
    /// A step of a workflow, whose constants are given to the function
    /// `function`, a qualified name or that of a type, whose constructor the
    /// step calls.
    Step {
        /// The step's name.
        step: String,
        /// The function.
        function: String,
    },
}

impl Named {
    /// The name as a message writes it, quoted as code: a type by its
    /// qualified name, `` `demo::Visit` ``; a variant as R8's messages write
    /// it, `` `demo::Shape@Circle` ``; and a function by the name that the
    /// host's users call it by, with its parentheses, `` `r8pivot()` `` in R
    /// ([`crate::problem::function_as`]).
    pub fn text(&self, s: &dyn Syntax) -> String {
        match self {
            Named::Type(q) => format!("`{q}`"),
            Named::Variant { ty, variant } => format!("`{ty}@{variant}`"),
            Named::Function(q) => format!("`{}()`", crate::problem::function_as(q, s.host())),
            Named::Step { step, function } => {
                let call = s.call(&super::call::call(function, &[]));
                format!("`{call}` in step {}", s.name(step))
            }
        }
    }
}

/// What a call's changes were made to: a value given to `name`, such as a
/// type's constructor or a function's argument, or the value that `name`
/// returned.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Subject {
    /// The type or the function.
    pub name: Named,
    /// Whether the changes are to the value that the function returned.
    pub returned: bool,
}

impl Subject {
    /// Whether the values were given to a raven.
    fn is_raven(&self) -> bool {
        !self.returned && matches!(&self.name, Named::Type(q) if q == super::facts::RAVEN)
    }

    /// The values given to `name`.
    pub fn given_values(name: Named) -> Subject {
        Subject {
            name,
            returned: false,
        }
    }

    /// The value that `name` returned.
    pub fn return_value(name: Named) -> Subject {
        Subject {
            name,
            returned: true,
        }
    }

    /// "given to `demo::Visit`", "given to the raven", or "returned by
    /// `fit()`".
    fn phrase(&self, s: &dyn Syntax) -> String {
        if self.is_raven() {
            "given to the raven".to_string()
        } else if self.returned {
            format!("returned by {}", self.name.text(s))
        } else {
            format!("given to {}", self.name.text(s))
        }
    }
}

/// The changes that one call made, by their subjects in the order of the
/// first change of each. A change whose subject, code, and path a change
/// before it has adds its count to that change, so that a function called
/// once for each group of a table has one line for each of its arguments.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Conversions {
    subjects: Vec<(Subject, Vec<Change>)>,
}

/// `c` merged into `into`, a change of the same code, path, and kind: the
/// counts add, and a change without a count is the same change.
fn merge(into: &mut Change, c: &Change) -> bool {
    if into.code != c.code || into.path != c.path {
        return false;
    }
    match (&mut into.converted, &c.converted) {
        (Converted::Integers { count: a }, Converted::Integers { count: b })
        | (Converted::Rounded { count: a }, Converted::Rounded { count: b })
        | (Converted::Missing { count: a }, Converted::Missing { count: b })
        | (Converted::Factor { count: a }, Converted::Factor { count: b }) => {
            *a += b;
            true
        }
        (Converted::Doubles { count: a, of: x }, Converted::Doubles { count: b, of: y })
            if x == y =>
        {
            *a += b;
            true
        }
        (
            Converted::Map {
                count: a,
                from_list: x,
            },
            Converted::Map {
                count: b,
                from_list: y,
            },
        ) if x == y => {
            *a += b;
            true
        }
        (
            Converted::Class {
                count: a,
                of: x,
                class: p,
                integers: i,
            },
            Converted::Class {
                count: b,
                of: y,
                class: q,
                integers: j,
            },
        ) if x == y && p == q && i == j => {
            *a += b;
            true
        }
        (a, b) => a == b,
    }
}

/// Adds `changes` to `list`, each merged by `merge` into the change of the
/// list that it repeats, or placed last. A list of more than [`SCAN_LEN`]
/// changes is indexed by its paths after [`SCANS`] scans, so that the changes
/// of a call on many columns are added in time linear in them.
fn absorb(
    list: &mut Vec<Change>,
    changes: impl Iterator<Item = Change>,
    merge: impl Fn(&mut Change, &Change) -> bool,
) {
    let hasher = DefaultHashBuilder::default();
    let mut scans = 0;
    let mut by_path: Option<HashTable<usize>> = None;
    for c in changes {
        if by_path.is_none() && list.len() > SCAN_LEN {
            scans += 1;
            if scans > SCANS {
                let mut t = HashTable::with_capacity(2 * list.len());
                for (i, x) in list.iter().enumerate() {
                    t.insert_unique(hasher.hash_one(&x.path), i, |&i: &usize| {
                        hasher.hash_one(&list[i].path)
                    });
                }
                by_path = Some(t);
            }
        }
        let Some(t) = &mut by_path else {
            if !list.iter_mut().any(|x| merge(x, &c)) {
                list.push(c);
            }
            continue;
        };
        let hash = hasher.hash_one(&c.path);
        if t.find(hash, |&i| merge(&mut list[i], &c)).is_none() {
            t.insert_unique(hash, list.len(), |&i| hasher.hash_one(&list[i].path));
            list.push(c);
        }
    }
}

impl Conversions {
    /// Adds the changes `changes` of the subject `subject`, other than a
    /// change of no item ([`Converted::items`]), which converts no value.
    pub fn add(&mut self, subject: Subject, changes: impl IntoIterator<Item = Change>) {
        let at = match self.subjects.iter().position(|(s, _)| *s == subject) {
            Some(at) => at,
            None => {
                self.subjects.push((subject, Vec::new()));
                self.subjects.len() - 1
            }
        };
        let list = &mut self.subjects[at].1;
        let changes = changes
            .into_iter()
            .filter(|c| c.converted.items() != Some(0));
        absorb(list, changes, merge);
        if list.is_empty() {
            self.subjects.remove(at);
        }
    }

    /// Adds the changes of `other`, of a later call.
    pub fn append(&mut self, other: Conversions) {
        for (subject, changes) in other.subjects {
            self.add(subject, changes);
        }
    }

    /// Whether the call made no change.
    pub fn is_empty(&self) -> bool {
        self.subjects.is_empty()
    }

    /// The number of the changes, one for each line of the message at a
    /// host's higher verbosity.
    pub fn len(&self) -> usize {
        self.subjects.iter().map(|(_, c)| c.len()).sum()
    }

    /// The number of the values changed: a value of two changes counts once.
    fn values(&self) -> usize {
        self.subjects
            .iter()
            .map(|(_, c)| {
                let paths: std::collections::HashSet<&str> =
                    c.iter().map(|c| c.path.as_str()).collect();
                paths.len()
            })
            .sum()
    }

    /// The message of the call's changes, `None` for a call that made none.
    /// A call of one subject names it in the headline; the lines group the
    /// changes by kind ([`Conversions`]), or, with `each`, give each change a
    /// line:
    ///
    /// ```text
    /// Converted 1 value given to `fit()`. [converted]
    ///   `cost`: a whole double stored as an integer [stored_as_integer]
    /// ```
    ///
    /// A call of several subjects names each on its lines:
    ///
    /// ```text
    /// Converted 2 values. [converted]
    ///   `x` given to `mean_of()`: 40 integers stored as doubles [stored_as_double]
    ///   The value returned by `count_of()`: a whole double stored as an integer [stored_as_integer]
    /// ```
    pub fn record(&self, s: &dyn Syntax, each: bool) -> Option<Diagnostic> {
        let n = self.values();
        if n == 0 {
            return None;
        }
        let values = if n == 1 { "value" } else { "values" };
        let n = group_digits(n as u64);
        let headline = match self.subjects.as_slice() {
            // Each change is of a column, and none of the table as a whole.
            [(subject, changes)]
                if subject.is_raven() && changes.iter().all(|c| !c.segments.is_empty()) =>
            {
                let columns = if n == "1" { "column" } else { "columns" };
                format!("Converted {n} {columns} of the table.")
            }
            [(subject, _)] => format!("Converted {n} {values} {}.", subject.phrase(s)),
            _ => format!("Converted {n} {values}."),
        };
        let lines = if each {
            self.lines(s)
        } else {
            self.grouped_lines(s)
        };
        Some(message("converted", headline, lines))
    }

    /// Where a change of `subject` was made, as its line names it: its path,
    /// or the value or the result, with the subject where the call has
    /// several.
    fn at(subject: &Subject, c: &Change, one: bool, s: &dyn Syntax) -> String {
        match (c.segments.is_empty(), one) {
            (true, true) if subject.returned => "The result".to_string(),
            (true, true) => "The value".to_string(),
            (true, false) => format!("The value {}", subject.phrase(s)),
            (false, true) => s.path(&c.segments),
            (false, false) => format!("{} {}", s.path(&c.segments), subject.phrase(s)),
        }
    }

    /// One line for each change: its subject as the host writes its path,
    /// what was given and what is stored, and its code. A call of several
    /// subjects names the subject on each line.
    fn lines(&self, s: &dyn Syntax) -> Vec<String> {
        let one = self.subjects.len() == 1;
        self.subjects
            .iter()
            .flat_map(|(subject, changes)| {
                changes.iter().map(move |c| {
                    format!(
                        "  {}: {} [{}]",
                        Self::at(subject, c, one, s),
                        what(&c.converted, s),
                        c.code
                    )
                })
            })
            .collect()
    }

    /// One line for each kind of change of each subject, the kinds that a
    /// permission argument asked for first, then the others in the order of
    /// their first change: a kind of one change as [`Conversions::lines()`]
    /// writes it, and a kind of several as the paths, the first [`LISTED`]
    /// of them, and what each became.
    fn grouped_lines(&self, s: &dyn Syntax) -> Vec<String> {
        let one = self.subjects.len() == 1;
        let mut groups: Vec<(&Subject, &'static str, &'static str, Vec<&Change>)> = Vec::new();
        for (subject, changes) in &self.subjects {
            for c in changes {
                let text = kind_text(&c.converted);
                match groups
                    .iter_mut()
                    .find(|(g, code, t, _)| *g == subject && *code == c.code && *t == text)
                {
                    Some(g) => g.3.push(c),
                    None => groups.push((subject, c.code, text, vec![c])),
                }
            }
        }
        // A stable sort: the permitted kinds first, each part in its order.
        groups.sort_by_key(|(_, _, _, changes)| !changes[0].is_permitted());
        // The kinds of one change that a value has share its line.
        let mut of_value: Vec<(&Subject, &str, usize)> = Vec::new();
        let mut lines: Vec<String> = Vec::new();
        for (subject, code, text, changes) in groups {
            let line = match changes.as_slice() {
                [c] => {
                    let change = format!("{} [{code}]", what(&c.converted, s));
                    if let Some((.., k)) =
                        (of_value.iter()).find(|(g, p, _)| *g == subject && *p == c.path)
                    {
                        lines[*k].push_str(&format!("; {change}"));
                        continue;
                    }
                    of_value.push((subject, &c.path, lines.len()));
                    format!("  {}: {change}", Self::at(subject, c, one, s))
                }
                _ => {
                    // Each path once: the changes of one path that differ,
                    // such as tables of two forms in the calls of a loop.
                    let mut paths: Vec<String> = Vec::new();
                    for c in &changes {
                        let p = s.path(&c.segments);
                        if !paths.contains(&p) {
                            paths.push(p);
                        }
                    }
                    let (mut shown, total) = listed_values(&paths);
                    if total > shown.len() {
                        shown.push(format!(
                            "{} more",
                            group_digits((total - shown.len()) as u64)
                        ));
                    }
                    let whose = if one {
                        String::new()
                    } else {
                        format!(" {}", subject.phrase(s))
                    };
                    format!("  {}{whose}: {text} [{code}]", series(&shown, "and"))
                }
            };
            lines.push(line);
        }
        lines
    }

    /// Every change as data, in the order of the changes of each subject.
    pub fn rows(&self, s: &dyn Syntax) -> Vec<Row> {
        self.subjects
            .iter()
            .flat_map(|(subject, changes)| {
                changes.iter().map(move |c| {
                    let (from, to) = from_to(&c.converted, s);
                    Row {
                        subject: subject.name.text(s),
                        returned: subject.returned,
                        segments: c.segments.clone(),
                        code: c.code,
                        count: c.converted.items(),
                        from,
                        to,
                    }
                })
            })
            .collect()
    }

    /// The subject and the code of each change: what a message that printed
    /// covers in [`Throttle`], whatever the paths of its changes.
    fn keys(&self) -> impl Iterator<Item = (&Subject, &'static str)> {
        self.subjects
            .iter()
            .flat_map(|(subject, changes)| changes.iter().map(move |c| (subject, c.code)))
    }
}

/// The message of the code `code`, of the severity `info` and the kind
/// `conversion`.
fn message(code: &str, headline: String, lines: Vec<String>) -> Diagnostic {
    Diagnostic {
        detail: Some(lines.join("\n")),
        ..Diagnostic::new(code.to_string(), Kind::Conversion, Severity::Info, headline)
    }
    .checked()
}

/// The messages of one command of the host, such as one top-level expression
/// of R, that no handler took. The message of a call one of whose changes
/// (its subject and its code) no message of the command has printed prints;
/// a call whose changes have all printed is counted, its changes
/// added to those of the other counted calls. When the command ends, one
/// message states the counted calls ([`Throttle::end`]). The state starts
/// empty at each command, so that a script prints the same messages at each
/// run.
///
/// A host signals each call's message before it asks: a handler that takes
/// the message, such as R's `suppressMessages()`, leaves the throttle
/// unchanged.
#[derive(Debug, Clone, Default)]
pub struct Throttle {
    /// The subject and the code of each change that a message of the
    /// command printed.
    printed: Vec<(Subject, &'static str)>,
    /// The changes of the counted calls, their counts added.
    repeats: Conversions,
    /// The number of the counted calls.
    calls: u64,
}

impl Throttle {
    /// Whether the host prints the message of the changes `c` of a call,
    /// which no handler took: `true` when one of its changes is new to the
    /// command, which then covers each of them; `false` when the command
    /// has printed each, and the call is counted.
    pub fn print(&mut self, c: &Conversions) -> bool {
        if self.has_printed(c) {
            self.count(c.clone());
            return false;
        }
        for (subject, code) in c.keys() {
            if !self.printed.iter().any(|(s, k)| s == subject && *k == code) {
                self.printed.push((subject.clone(), code));
            }
        }
        true
    }

    /// Whether the command has printed each change of `c`, so that a call
    /// of them that no handler takes is counted.
    pub fn has_printed(&self, c: &Conversions) -> bool {
        c.keys()
            .all(|(subject, code)| self.printed.iter().any(|(s, k)| s == subject && *k == code))
    }

    /// Counts a call of the changes `c`, each of which the command has
    /// printed ([`Throttle::has_printed()`]), which no handler took.
    pub fn count(&mut self, c: Conversions) {
        self.repeats.append(c);
        self.calls += 1;
    }

    /// Ends the command: the message of its counted calls, `None` when it
    /// counted none, and the throttle empty for the next command.
    ///
    /// ```text
    /// Converted values given to `demo::Point` in 10,999 further calls. [converted_repeated]
    ///   `x`: 10,999 integers stored as doubles [stored_as_double]
    /// ```
    pub fn end(&mut self, s: &dyn Syntax, each: bool) -> Option<Diagnostic> {
        let done = std::mem::take(self);
        if done.calls == 0 || done.repeats.is_empty() {
            return None;
        }
        let calls = if done.calls == 1 {
            "1 further call".to_string()
        } else {
            format!("{} further calls", group_digits(done.calls))
        };
        let headline = match done.repeats.subjects.as_slice() {
            [(subject, _)] => format!("Converted values {} in {calls}.", subject.phrase(s)),
            _ => format!("Converted values in {calls}."),
        };
        let lines = if each {
            done.repeats.lines(s)
        } else {
            done.repeats.grouped_lines(s)
        };
        Some(message("converted_repeated", headline, lines))
    }

    /// Whether the command has printed no message, so that it has no state
    /// to end.
    pub fn is_empty(&self) -> bool {
        self.printed.is_empty() && self.calls == 0
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::access::HostAttribute;
    use crate::problem::{Neutral, Segment};

    fn change(code: &'static str, field: &str, converted: Converted) -> Change {
        Change {
            code,
            path: format!("/{field}"),
            segments: vec![Segment::Field(field.to_string())],
            converted,
        }
    }

    #[test]
    fn the_changes_of_many_columns_are_added_in_time_linear_in_them() {
        let of = |n: usize, count| {
            (0..n).map(move |i| {
                let c = Converted::Integers { count };
                change("stored_as_integer", &format!("c{i}"), c)
            })
        };
        crate::wide::assert_linear_at(|n| {
            let merged = std::cell::Cell::new(0);
            let mut list = Vec::new();
            absorb(&mut list, of(n, 1).chain(of(n, 2)), |x, c| {
                merged.set(merged.get() + 1);
                merge(x, c)
            });
            assert!(list.into_iter().eq(of(n, 3)));
            merged.get()
        });
    }

    #[test]
    fn a_call_states_each_change_on_a_line_of_its_own() {
        let mut c = Conversions::default();
        c.add(
            Subject::given_values(Named::Type("demo::Visit".into())),
            [
                change("stored_as_integer", "age", Converted::Integers { count: 3 }),
                change(
                    "levels_reordered",
                    "sex",
                    Converted::Levels {
                        given: vec!["male".into(), "female".into()],
                        declared: vec!["female".into(), "male".into()],
                        ordered: false,
                    },
                ),
                change(
                    "stored_as_double",
                    "seen",
                    Converted::Doubles {
                        count: 1,
                        of: Items::DateTimes,
                    },
                ),
            ],
        );
        let d = c.record(&Neutral, true).unwrap();
        assert_eq!(d.severity, Severity::Info);
        assert_eq!(d.kind.classes(d.severity), &["r8_conversion"]);
        assert_eq!(
            d.render(&Neutral),
            "Converted 3 values given to `demo::Visit`. [converted]\n  \
             `/age`: 3 whole doubles stored as integers [stored_as_integer]\n  \
             `/sex`: levels \"male\", \"female\" reordered to \"female\", \"male\" [levels_reordered]\n  \
             `/seen`: a date-time held as an integer, stored as a double [stored_as_double]"
        );
        // Grouped by kind, the change that a permission asked for first.
        assert_eq!(
            c.record(&Neutral, false).unwrap().render(&Neutral),
            "Converted 3 values given to `demo::Visit`. [converted]\n  \
             `/sex`: levels \"male\", \"female\" reordered to \"female\", \"male\" [levels_reordered]\n  \
             `/age`: 3 whole doubles stored as integers [stored_as_integer]\n  \
             `/seen`: a date-time held as an integer, stored as a double [stored_as_double]"
        );
    }

    #[test]
    fn removed_attributes_and_dropped_members_name_what_was_discarded() {
        let mut c = Conversions::default();
        c.add(
            Subject::given_values(Named::Type("demo::Visit".into())),
            [
                change(
                    "attributes_removed",
                    "w",
                    Converted::Attributes {
                        attributes: vec![HostAttribute::new("names")],
                    },
                ),
                change("members_dropped", "sitee", Converted::Member),
                change(
                    "attributes_removed",
                    "v",
                    Converted::Attributes {
                        attributes: vec![
                            HostAttribute::new("names"),
                            HostAttribute::of("names", "dimnames"),
                        ],
                    },
                ),
            ],
        );
        assert!(c.subjects[0].1.iter().all(Change::is_permitted));
        assert_eq!(
            c.record(&Neutral, true).unwrap().render(&Neutral),
            "Converted 3 values given to `demo::Visit`. [converted]\n  \
             `/w`: the attribute \"names\" removed [attributes_removed]\n  \
             `/sitee`: a member that is not a field, dropped [members_dropped]\n  \
             `/v`: the attributes \"names\" and \"names\" of \"dimnames\" removed [attributes_removed]"
        );
        assert_eq!(
            c.record(&Neutral, false).unwrap().render(&Neutral),
            "Converted 3 values given to `demo::Visit`. [converted]\n  \
             `/w` and `/v`: attributes removed [attributes_removed]\n  \
             `/sitee`: a member that is not a field, dropped [members_dropped]"
        );
        let rows = c.rows(&Neutral);
        assert_eq!(
            (rows[2].from.as_str(), rows[2].to.as_str(), rows[2].count),
            ("names, names of dimnames", "none", None)
        );
        assert_eq!(
            (rows[1].from.as_str(), rows[1].to.as_str()),
            ("member", "none")
        );
    }

    #[test]
    fn a_sort_of_a_maps_names_keeps_every_value() {
        let sorted = change("names_sorted", "m", Converted::Sorted(NameOrder::CodePoint));
        assert!(!sorted.is_permitted());
        assert_eq!(sorted.converted.items(), None);
        let mut c = Conversions::default();
        c.add(
            Subject::given_values(Named::Type("demo::Counts".into())),
            [
                sorted,
                change("names_sorted", "n", Converted::Sorted(NameOrder::CodePoint)),
            ],
        );
        assert_eq!(
            c.record(&Neutral, true).unwrap().render(&Neutral),
            "Converted 2 values given to `demo::Counts`. [converted]\n  \
             `/m`: names sorted by code point [names_sorted]\n  \
             `/n`: names sorted by code point [names_sorted]"
        );
        assert_eq!(
            c.record(&Neutral, false).unwrap().render(&Neutral),
            "Converted 2 values given to `demo::Counts`. [converted]\n  \
             `/m` and `/n`: names of maps sorted by code point [names_sorted]"
        );
        let rows = c.rows(&Neutral);
        assert_eq!(
            (rows[0].from.as_str(), rows[0].to.as_str(), rows[0].count),
            ("another order", "code point order", None)
        );
    }

    #[test]
    fn the_maps_of_a_semi_structured_value_sort_as_maps_do() {
        let mut c = Conversions::default();
        c.add(
            Subject::given_values(Named::Type("demo::Doc".into())),
            [
                change("names_sorted", "m", Converted::Sorted(NameOrder::CodePoint)),
                change("names_sorted", "j", Converted::Sorted(NameOrder::CodePoint)),
                change("names_sorted", "k", Converted::Sorted(NameOrder::CodePoint)),
            ],
        );
        assert_eq!(
            c.record(&Neutral, false).unwrap().render(&Neutral),
            "Converted 3 values given to `demo::Doc`. [converted]\n  \
             `/m`, `/j`, and `/k`: names of maps sorted by code point [names_sorted]"
        );
        let rows = c.rows(&Neutral);
        assert_eq!(
            (rows[1].from.as_str(), rows[1].to.as_str()),
            ("another order", "code point order")
        );
    }

    #[test]
    fn a_table_of_another_form_is_stored_as_a_data_frame() {
        use crate::access::{HostTable, TableMeta};
        let table = |form: &str, dropped: Vec<TableMeta>| {
            Converted::DataFrame(HostTable {
                form: form.into(),
                dropped,
            })
        };
        let grouped = change(
            "stored_as_data_frame",
            "t",
            table(
                "grouped tibble",
                vec![TableMeta::Groups(vec!["arm".into()])],
            ),
        );
        assert!(!grouped.is_permitted());
        assert_eq!(grouped.converted.items(), None);
        let mut c = Conversions::default();
        c.add(
            Subject::given_values(Named::Type("demo::Trial".into())),
            [
                grouped,
                change(
                    "stored_as_data_frame",
                    "u",
                    table(
                        "data.table",
                        vec![TableMeta::Key(vec!["id".into(), "t".into()])],
                    ),
                ),
                change(
                    "stored_as_data_frame",
                    "v",
                    table("rowwise tibble", vec![TableMeta::Groups(vec![])]),
                ),
                change("stored_as_data_frame", "w", table("tibble", vec![])),
            ],
        );
        assert_eq!(
            c.record(&Neutral, true).unwrap().render(&Neutral),
            "Converted 4 values given to `demo::Trial`. [converted]\n  \
             `/t`: a grouped tibble stored as a data frame, its groups by `arm` dropped [stored_as_data_frame]\n  \
             `/u`: a data.table stored as a data frame, its key on `id` and `t` dropped [stored_as_data_frame]\n  \
             `/v`: a rowwise tibble stored as a data frame, its groups dropped [stored_as_data_frame]\n  \
             `/w`: a tibble stored as a data frame [stored_as_data_frame]"
        );
        let rows = c.rows(&Neutral);
        assert_eq!(
            (rows[1].from.as_str(), rows[1].to.as_str(), rows[1].count),
            ("data.table", "data frame", None)
        );
        // The changes of one path in two forms name the path once.
        let mut c = Conversions::default();
        c.add(
            Subject::given_values(Named::Type("demo::Trial".into())),
            [
                change("stored_as_data_frame", "t", table("tibble", vec![])),
                change("stored_as_data_frame", "t", table("data.table", vec![])),
            ],
        );
        assert_eq!(
            c.record(&Neutral, false).unwrap().render(&Neutral),
            "Converted 1 value given to `demo::Trial`. [converted]\n  \
             `/t`: tables stored as data frames [stored_as_data_frame]"
        );
    }

    #[test]
    fn a_kind_of_several_changes_names_their_paths_on_one_line() {
        let mut c = Conversions::default();
        let fields = ["a", "b", "c", "d", "e", "f", "g"];
        c.add(
            Subject::given_values(Named::Type("demo::Wide".into())),
            fields
                .iter()
                .map(|f| change("stored_as_integer", f, Converted::Integers { count: 2 }))
                .chain([change(
                    "stored_as_double",
                    "x",
                    Converted::Doubles {
                        count: 1,
                        of: Items::Numbers,
                    },
                )])
                .chain(
                    ["r", "s"]
                        .iter()
                        .map(|f| change("datetime_rounded", f, Converted::Rounded { count: 1 })),
                ),
        );
        assert_eq!(
            c.record(&Neutral, false).unwrap().render(&Neutral),
            "Converted 10 values given to `demo::Wide`. [converted]\n  \
             `/r` and `/s`: date-times rounded to the nearest microsecond [datetime_rounded]\n  \
             `/a`, `/b`, `/c`, `/d`, `/e`, and 2 more: whole doubles stored as integers \
             [stored_as_integer]\n  \
             `/x`: an integer stored as a double [stored_as_double]"
        );
        assert_eq!(
            c.record(&Neutral, true)
                .unwrap()
                .detail
                .unwrap()
                .lines()
                .count(),
            10
        );
        let rows = c.rows(&Neutral);
        assert_eq!(rows.len(), 10);
        assert_eq!(
            rows[0],
            Row {
                subject: "`demo::Wide`".into(),
                returned: false,
                segments: vec![crate::problem::Segment::Field("a".into())],
                code: "stored_as_integer",
                count: Some(2),
                from: "double".into(),
                to: "integer".into(),
            }
        );
        assert_eq!(
            (rows[9].from.as_str(), rows[9].to.as_str()),
            ("below the microsecond", "whole microseconds")
        );
    }

    #[test]
    fn a_loop_that_converts_another_column_at_each_call_prints_once() {
        let mut t = Throttle::default();
        assert!(t.print(&point("x", 1)));
        assert!(!t.print(&point("y", 1)));
        assert!(!t.print(&point("z", 2)));
        assert_eq!(
            t.end(&Neutral, false).unwrap().render(&Neutral),
            "Converted values given to `demo::Point` in 2 further calls. [converted_repeated]\n  \
             `/y` and `/z`: integers stored as doubles [stored_as_double]"
        );
    }

    #[test]
    fn a_change_repeated_adds_its_count_and_several_subjects_name_each_line() {
        let mut c = Conversions::default();
        let doubles = |count| Converted::Doubles {
            count,
            of: Items::Numbers,
        };
        for _ in 0..4 {
            c.add(
                Subject::given_values(Named::Function("demo::mean_of".into())),
                [change("stored_as_double", "x", doubles(10))],
            );
        }
        c.add(
            Subject::return_value(Named::Function("demo::count_of".into())),
            [Change {
                code: "stored_as_integer",
                path: String::new(),
                segments: Vec::new(),
                converted: Converted::Integers { count: 1 },
            }],
        );
        c.add(
            Subject::given_values(Named::Function("demo::none".into())),
            [],
        );
        assert_eq!(c.len(), 2);
        assert_eq!(
            c.record(&Neutral, true).unwrap().render(&Neutral),
            "Converted 2 values. [converted]\n  \
             `/x` given to `mean_of()`: 40 integers stored as doubles [stored_as_double]\n  \
             The value returned by `count_of()`: a whole double stored as an integer \
             [stored_as_integer]"
        );
        assert!(Conversions::default().record(&Neutral, true).is_none());
    }

    #[test]
    fn a_nan_stored_without_its_reason_is_stated_with_its_count() {
        for (count, text) in [
            (1, "a NaN stored as missing"),
            (1200, "1,200 NaN values stored as missing"),
        ] {
            let c = change("stored_as_missing", "age", Converted::Missing { count });
            assert!(c.is_permitted() && what(&c.converted, &Neutral) == text);
        }
    }

    #[test]
    fn a_change_of_no_item_converts_no_value() {
        let mut c = Conversions::default();
        let map = |count| Converted::Map {
            count,
            from_list: true,
        };
        c.add(
            Subject::given_values(Named::Type("demo::M".into())),
            [
                change("stored_as_map", "h", map(0)),
                change("stored_as_integer", "n", Converted::Integers { count: 0 }),
            ],
        );
        assert!(c.is_empty());
        for _ in 0..2 {
            c.add(
                Subject::given_values(Named::Type("demo::M".into())),
                [change("stored_as_map", "h", map(2))],
            );
        }
        assert_eq!(
            c.record(&Neutral, true).unwrap().render(&Neutral),
            "Converted 1 value given to `demo::M`. [converted]\n  \
             `/h`: a named list stored as a named vector [stored_as_map]"
        );
    }

    fn point(field: &str, count: u64) -> Conversions {
        let mut c = Conversions::default();
        c.add(
            Subject::given_values(Named::Type("demo::Point".into())),
            [change(
                "stored_as_double",
                field,
                Converted::Doubles {
                    count,
                    of: Items::Numbers,
                },
            )],
        );
        c
    }

    #[test]
    fn a_command_prints_a_change_once_and_counts_its_repeats() {
        let mut t = Throttle::default();
        assert!(t.is_empty());
        assert!(t.print(&point("x", 1)));
        for count in [1, 2, 3] {
            assert!(!t.print(&point("x", count)));
        }
        // A call with a change new to the command prints in full.
        let mut both = point("x", 1);
        both.add(
            Subject::given_values(Named::Type("demo::Point".into())),
            [change(
                "stored_as_integer",
                "n",
                Converted::Integers { count: 1 },
            )],
        );
        assert!(t.print(&both));
        assert!(!t.print(&both));
        assert_eq!(
            t.end(&Neutral, true).unwrap().render(&Neutral),
            "Converted values given to `demo::Point` in 4 further calls. [converted_repeated]\n  \
             `/x`: 7 integers stored as doubles [stored_as_double]\n  \
             `/n`: a whole double stored as an integer [stored_as_integer]"
        );
        // The next command starts empty.
        assert!(t.is_empty());
        assert!(t.print(&point("x", 1)));
        assert!(t.end(&Neutral, true).is_none());
    }

    #[test]
    fn a_host_counts_a_printed_change_without_its_message() {
        // A host that knows no handler takes the message counts the call
        // without building it, as print() counts a call no handler took.
        let mut t = Throttle::default();
        assert!(!t.has_printed(&point("x", 1)));
        assert!(t.print(&point("x", 1)));
        assert!(t.has_printed(&point("x", 2)));
        t.count(point("x", 2));
        assert!(!t.print(&point("x", 3)));
        assert_eq!(
            t.end(&Neutral, true).unwrap().render(&Neutral),
            "Converted values given to `demo::Point` in 2 further calls. [converted_repeated]\n  \
             `/x`: 5 integers stored as doubles [stored_as_double]"
        );
    }

    #[test]
    fn the_summary_of_one_call_and_of_several_subjects() {
        let mut t = Throttle::default();
        let mut c = point("x", 2);
        c.add(
            Subject::return_value(Named::Function("demo::fit".into())),
            [Change {
                code: "stored_as_integer",
                path: String::new(),
                segments: Vec::new(),
                converted: Converted::Integers { count: 1 },
            }],
        );
        assert!(t.print(&c));
        assert!(!t.print(&c));
        assert_eq!(
            t.end(&Neutral, true).unwrap().render(&Neutral),
            "Converted values in 1 further call. [converted_repeated]\n  \
             `/x` given to `demo::Point`: 2 integers stored as doubles [stored_as_double]\n  \
             The value returned by `fit()`: a whole double stored as an integer \
             [stored_as_integer]"
        );
    }

    #[test]
    fn a_result_is_named_the_result() {
        let mut c = Conversions::default();
        c.add(
            Subject::return_value(Named::Function("demo::fit".into())),
            [Change {
                code: "stored_as_integer",
                path: String::new(),
                segments: Vec::new(),
                converted: Converted::Integers { count: 1 },
            }],
        );
        assert_eq!(
            c.record(&Neutral, true).unwrap().render(&Neutral),
            "Converted 1 value returned by `fit()`. [converted]\n  \
             The result: a whole double stored as an integer [stored_as_integer]"
        );
    }

    #[test]
    fn an_ordered_factor_shows_its_order_relation() {
        let c = Converted::Levels {
            given: vec!["hi".into(), "lo".into()],
            declared: vec!["lo".into(), "hi".into()],
            ordered: true,
        };
        assert_eq!(
            what(&c, &Neutral),
            r#"levels "hi" < "lo" reordered to "lo" < "hi""#
        );
    }
}
