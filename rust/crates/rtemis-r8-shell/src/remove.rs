//! `remove()`, which takes names out of the session and frees their values, and what r8 writes
//! for the removal of a value as R and Python write it.

use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use rtemis_r8::ir::Logic;
use rtemis_r8::name::is_identifier;
use rtemis_r8::problem::{Syntax, and_list};
use rtemis_r8::rules::Phrase;
use rtemis_r8_lang::{Call, SourceSpan, Value as Written, ValueKind};
use rtemis_r8_parser::ParsedExprKind;

use crate::calculation::needless_mark;
use crate::habits::columns_in;
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Run, Session};
use crate::value::Value;

/// The name of the function.
pub(crate) const REMOVE: &str = "remove";

/// The words that begin the removal of a value in other languages, as in `del labs`.
const WORDS: [&str; 4] = ["del", "delete", REMOVE, "rm"];

/// A name that a statement removed, with the line of that statement, from 1, in a text whose
/// lines the user sees.
pub(crate) type Removed = (Box<str>, Option<usize>);

/// What a statement `remove(labs, high)` states.
pub(crate) struct Removal {
    pub names: Vec<Box<str>>,
    /// Whether the statement tells what it removed.
    pub is_told: bool,
}

impl Message for Removal {
    fn key(&self) -> &'static str {
        "info_value_removed"
    }

    fn text(&self, _: &dyn Syntax) -> String {
        let names: Vec<_> = self.names.iter().map(|n| format!("`{n}`")).collect();
        format!("Removed {}.", and_list(&names))
    }
}

/// The name that `v` is, `labs`, or the text of a string.
fn name_of(v: &Written) -> Option<(&str, bool)> {
    let ValueKind::Expression(e) = v.kind() else {
        return None;
    };
    match e.kind() {
        ParsedExprKind::Path(names) => match &**names {
            [(name, _)] => Some((name, true)),
            _ => None,
        },
        ParsedExprKind::String(s) => Some((s, false)),
        _ => None,
    }
}

fn range(at: SourceSpan) -> std::ops::Range<usize> {
    at.start as usize..at.end as usize
}

/// The suggestion of a call whose names are not told.
pub(crate) fn example() -> Phrase {
    refuse::write_as_in("write it as in ", "remove(labs)")
}

impl Session {
    /// `(value, run) -> removal`: what `v`, a statement, removes where it is a call of
    /// `remove()`; `None` for any other. It takes names alone, and each of them holds a value:
    /// the first that holds none refuses the statement, which then removes nothing.
    pub(crate) fn removal(
        &self,
        v: &Written,
        run: &mut Run<'_>,
    ) -> Result<Option<Removal>, Refusal> {
        let ValueKind::Call(c) = v.kind() else {
            return Ok(None);
        };
        if c.name().name() != REMOVE || c.namespace().is_some() {
            return Ok(None);
        }
        let mut removal = Removal {
            names: Vec::new(),
            is_told: true,
        };
        for a in c.arguments() {
            let at = a.value().span();
            if let ValueKind::Expression(e) = a.value().kind()
                && let Some(refused) = needless_mark(e, self, run.text)
            {
                return Err(refused);
            }
            match a.name().map(|n| n.name()) {
                Some("verbosity") => match self.value(a.value(), run)? {
                    Value::Constant(Logic::Integer(n)) if n >= 0 => removal.is_told = n > 0,
                    _ => return Err(refuse::verbosity(at)),
                },
                Some(_) => return Err(self.misused(c, None, at, run)),
                None => match name_of(a.value()) {
                    Some((name, true)) if self.get(name).is_none() => {
                        return Err(refuse::unknown_name(name, at, false, self));
                    }
                    Some((name, true)) if removal.names.iter().any(|n| **n == *name) => {}
                    Some((name, true)) => removal.names.push(name.into()),
                    _ => return Err(self.misused(c, None, at, run)),
                },
            }
        }
        if removal.names.is_empty() {
            return Err(self.misused(c, None, c.span(), run));
        }
        run.reads.extend(removal.names.iter().cloned());
        Ok(Some(removal))
    }

    /// The refusal at `at` of `c`, a call of `remove()` that takes no names alone or, where
    /// `at` is the function's name, stands inside a statement; a pipeline gives its first
    /// argument at `piped`. Where the call leaves out columns of a table, it means `drop()`.
    pub(crate) fn misused(
        &self,
        c: &Call,
        piped: Option<SourceSpan>,
        at: SourceSpan,
        run: &Run<'_>,
    ) -> Refusal {
        let name = c.name().span();
        let instead = self.removal_of(c, piped, run);
        if instead.is_none()
            && let Some(drop) = self.dropped(c, piped, run)
        {
            return refuse::word_of_removal(REMOVE, name, "a column", "drop()", drop);
        }
        let instead = instead.unwrap_or_else(example);
        let argument = c.arguments().iter().find(|a| a.value().span() == at);
        match argument.map(|a| (a.name(), name_of(a.value()))) {
            _ if at == name => refuse::removal_inside(at, instead),
            Some((None, Some((_, false)))) => refuse::name_in_quotes(at, instead),
            Some(_) => refuse::not_a_name(at, &run.text[range(at)], instead),
            None => refuse::no_name(at, instead),
        }
    }

    /// `remove(labs)` in place of `c`, a call that removes, whose first argument a pipeline
    /// gives at `piped`; `None` where an argument is no name that holds a value.
    pub(crate) fn removal_of(
        &self,
        c: &Call,
        piped: Option<SourceSpan>,
        run: &Run<'_>,
    ) -> Option<Phrase> {
        let names = c.arguments().iter().filter(|a| a.name().is_none());
        let names = names.map(|a| name_of(a.value()).map(|(n, _)| n));
        let piped = piped.map(|at| Some(&run.text[range(at)]));
        self.removes(&piped.into_iter().chain(names).collect::<Option<Vec<_>>>()?)
    }

    /// `drop()` in place of `c`, a call of `remove()` that names columns.
    fn dropped(&self, c: &Call, piped: Option<SourceSpan>, run: &Run<'_>) -> Option<Phrase> {
        let drop = self.rewritten(c, ("drop", None), piped.is_some(), run.text)?;
        let drop = match piped {
            Some(at) => format!("{} |> {drop}", &run.text[range(at)]),
            None => drop,
        };
        self.runs(&drop).then(|| refuse::write(&drop))
    }

    /// The suggestion to remove `names`, where each of them holds a value.
    fn removes(&self, names: &[&str]) -> Option<Phrase> {
        let are_held = !names.is_empty() && names.iter().all(|n| self.get(n).is_some());
        are_held.then(|| refuse::write(&format!("{REMOVE}({})", names.join(", "))))
    }

    /// Takes each of `names` out of the session, as the statement on `line` does.
    pub(crate) fn take_out(&mut self, names: &[Box<str>], line: Option<usize>) {
        for name in names {
            self.remove(name);
            self.removed.push((name.clone(), line));
        }
    }

    /// The refusal of a read of `written`, a name with its mark `@` or without, that a
    /// statement removed; `None` for any other.
    pub(crate) fn removed_name(&self, written: &str, at: SourceSpan) -> Option<Refusal> {
        let name = written.trim_start_matches('@');
        let (_, line) = self.removed.iter().find(|(n, _)| **n == *name)?;
        let line = line.map_or(String::new(), |n| format!(" on line {n}"));
        let sentence = format!("`{name}` was removed{line}.");
        let code = "session_value_unknown";
        let mut error = Diagnostic::new(code, Kind::Syntax, Severity::Error, sentence);
        error.suggestions = vec![Suggestion::words("give the name a value again")];
        let error = Box::new(error);
        Some(Refusal::Record { error, at })
    }

    /// The refusal of `del labs`, a statement of `text` that the parser stops in at the byte
    /// `at`, where the names begin; `None` for another text.
    pub(crate) fn deleted(&self, text: &str, at: usize) -> Option<Refusal> {
        let line = text[..at].rfind('\n').map_or(0, |i| i + 1);
        let word = text[line..at].trim();
        let names = text[at..].lines().next().unwrap_or_default();
        let names = names.split('#').next().unwrap_or_default().trim();
        if !WORDS.contains(&word) {
            return None;
        }
        let start = at - text[line..at].trim_start().len();
        let at = SourceSpan {
            start: start as u32,
            end: (start + word.len()) as u32,
        };
        // `del labs["crp"]` and `del labs[["crp", "age"]]` leave out columns.
        if let Some((table, columns)) = names.strip_suffix(']').and_then(|n| n.split_once('['))
            && let Some(Value::Table(_)) = self.get(table)
        {
            let instead = format!("{table} |> drop({})", columns_in(columns)?);
            let instead = self.runs(&instead).then(|| refuse::write(&instead))?;
            return Some(refuse::word_of_removal(
                word, at, "a column", "drop()", instead,
            ));
        }
        let names: Vec<_> = names.split(',').map(str::trim).collect();
        let are_names = names.iter().all(|n| is_identifier(n));
        let instead = are_names.then(|| self.removes(&names).unwrap_or_else(example))?;
        Some(refuse::word_of_removal(
            word, at, "a value", "remove()", instead,
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Transcript, message_text};

    fn session() -> Session {
        let mut session = Session::new();
        let place = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files/labs.csv");
        let place = crate::tests::path_text(place);
        ran(
            &mut session,
            &format!("labs = read_table(\"{place}\")\nhigh = 2\nlow = 3"),
        );
        session
    }

    fn ran(session: &mut Session, text: &str) -> String {
        let mut out = Transcript::default();
        let ran = session.run(text, &mut out);
        ran.unwrap_or_else(|f| panic!("{text}: {}", message_text(&f.error)));
        out.text()
    }

    fn refused(session: &mut Session, text: &str) -> String {
        let ran = session.run(text, &mut Transcript::default());
        message_text(&ran.expect_err(text).error)
    }

    #[test]
    fn a_removal_checks_every_name_first() {
        let mut session = session();
        for (text, expected) in [
            ("remove(labs, hihg)", "write `high`"),
            (
                "remove(patients)",
                "give the name a value on a line before this one",
            ),
            ("remove()", "write it as in `remove(labs)`"),
            ("remove(1 + 1)", "write it as in `remove(labs)`"),
            ("remove(\"labs\", high)", "write `remove(labs, high)`"),
            ("remove(names = labs)", "write it as in `remove(labs)`"),
            ("remove(labs, \"crp\")", "write `drop(labs, crp)`"),
            ("x = remove(labs)", "write `remove(labs)`"),
            ("labs |> remove()", "write `remove(labs)`"),
            ("labs |> remove(\"crp\")", "write `labs |> drop(crp)`"),
            ("type_of(remove(labs, high))", "write `remove(labs, high)`"),
        ] {
            let message = refused(&mut session, text);
            assert!(message.ends_with(expected), "{text}: {message}");
            assert_eq!(session.names().count(), 3, "{text}");
        }
        let told = ran(&mut session, "remove(labs, high, labs)");
        assert_eq!(told, "Removed `labs` and `high`.\n");
        assert_eq!(session.names().collect::<Vec<_>>(), ["low"]);
        assert!(ran(&mut session, "remove(low, verbosity = 0)").is_empty());
        let message = refused(&mut session, "low + 1");
        assert!(message.starts_with("`low` was removed. "), "{message}");
        ran(&mut session, "low = 1\nlow + 1");
    }

    /// The log holds the removal, and what makes a value again needs none.
    #[test]
    fn a_removal_is_an_entry_that_reads_the_names() {
        let mut session = session();
        ran(&mut session, "sum = high + low\nremove(high, sum)");
        let entries = session.log().entries();
        assert_eq!(
            (entries[4].text(), entries[4].name()),
            ("remove(high, sum)", None)
        );
        assert_eq!(entries[4].reads(), [1, 3]);
        assert_eq!(session.log().needed_by("sum"), Some(vec![1, 2, 3]));
    }

    #[test]
    fn a_read_after_a_removal_names_its_line() {
        let text = "a = 1\nremove(a)\nb = a\na = 2\nc = a\nremove(a)\na\n";
        let mut followed = Session::following();
        let statements = rtemis_r8_lang::statements(text);
        let of = statements
            .iter()
            .filter_map(|s| followed.follow(s, text).failure);
        let of: Vec<_> = of.map(|f| f.error.headline).collect();
        assert_eq!(
            of,
            ["`a` was removed on line 2.", "`a` was removed on line 6."]
        );
        let message = refused(&mut Session::of_file(), text);
        assert!(
            message.starts_with("`a` was removed on line 2."),
            "{message}"
        );
        assert_eq!(followed.names().collect::<Vec<_>>(), ["b", "c"]);
    }

    #[test]
    fn a_removal_completes_the_names_that_it_lacks() {
        let session = session();
        let found = |text: &str| -> Vec<String> {
            let found = session.completions(text, text.len());
            found.into_iter().map(|c| c.text).collect()
        };
        assert_eq!(found("remove("), ["labs", "high", "low", "verbosity = "]);
        assert_eq!(found("remove(labs, "), ["high", "low", "verbosity = "]);
        assert_eq!(found("remove(labs, l"), ["low"]);
        assert!(!found("labs |> re").contains(&"remove(".to_string()));
    }

    #[test]
    fn a_removal_of_another_language_is_corrected() {
        for (text, expected) in [
            ("rm(labs)", "write `remove(labs)`"),
            ("rm(\"labs\", high)", "write `remove(labs, high)`"),
            ("del labs", "write `remove(labs)`"),
            ("delete labs, high # both", "write `remove(labs, high)`"),
            ("del labs[\"crp\"]", "write `labs |> drop(crp)`"),
            ("rm(lbas)", "write it as in `remove(labs)`"),
            ("rm(list = ls())", "write it as in `remove(labs)`"),
        ] {
            let message = refused(&mut session(), text);
            assert!(message.ends_with(expected), "{message}");
        }
    }
}
