//! The refusals of a statement whose form is right and that the session does
//! not run.

use rtemis_r8::diagnostic::call::{CallExpr, source};
use rtemis_r8::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use rtemis_r8::ir::{FieldType, Logic, Operator};
use rtemis_r8::name::nearest;
use rtemis_r8::rules::fault::{self, code, phrase_of as phrase};
use rtemis_r8::rules::{Fault, ParseFault, Part, Phrase, Shape, Ty, Undefined};
use rtemis_r8::table::owned::OwnedColumn;
use rtemis_r8_lang::{
    Correction, Identifier, SourceSpan, Statement, StatementKind, TypeName, corrected, marked,
    refusal, shown,
};

use crate::call::CALCS;
use crate::complete::bare;
use crate::habits::leaving;
use crate::help::FunctionHelp;
use crate::session::{Failure, SYNTAX, Session};
use crate::value::{Value, is_scalar};

/// The refusal of a part of a statement.
#[derive(Debug, Clone)]
pub(crate) enum Refusal {
    /// A fault that the shell or the reader of expressions finds.
    Fault(Box<ParseFault>),
    /// The record of a check of the core, of the part `at`.
    Record {
        error: Box<Diagnostic>,
        at: SourceSpan,
    },
    /// A refusal of the text's form, with the edit that corrects it.
    Corrected {
        refusal: Box<Refusal>,
        correction: Correction,
    },
    /// A refusal of a name, with the name that stands right in its place.
    Renamed { refusal: Box<Refusal>, new: String },
    /// No refusal of the text: it reads a value that only a run gives
    /// ([`Value::Unknown`](crate::Value::Unknown)).
    NotKnown,
}

impl Refusal {
    /// The refusal with the edit `correction`, where there is one.
    pub fn corrected_by(self, correction: Option<Correction>) -> Refusal {
        match correction {
            Some(correction) => Refusal::Corrected {
                refusal: Box::new(self),
                correction,
            },
            None => self,
        }
    }

    /// The refusal with `new`, where there is one, as the right name in its place.
    pub fn renamed(self, new: Option<String>) -> Refusal {
        match new {
            Some(new) => Refusal::Renamed {
                refusal: Box::new(self),
                new,
            },
            None => self,
        }
    }

    /// The record of a check of the core that the refusal holds.
    pub fn record(&mut self) -> Option<&mut Diagnostic> {
        match self {
            Refusal::Record { error, .. } => Some(error),
            Refusal::Renamed { refusal, .. } | Refusal::Corrected { refusal, .. } => {
                refusal.record()
            }
            _ => None,
        }
    }

    /// The refusal as the error of `text`, whose lines after the headline begin
    /// with the marked place.
    pub fn failure(self, text: &str) -> Failure {
        match self {
            Refusal::Fault(f) => Failure {
                error: refusal(text, f.at, f.code, &f.fault, SYNTAX),
                at: f.at,
                correction: None,
            },
            Refusal::Corrected {
                refusal,
                correction,
            } => Failure {
                correction: Some(correction),
                ..refusal.failure(text)
            },
            Refusal::Renamed { refusal, new } => {
                let failure = refusal.failure(text);
                let at = failure.at.start as usize..failure.at.end as usize;
                Failure {
                    correction: corrected(text, at, &new),
                    ..failure
                }
            }
            Refusal::NotKnown => unreachable!("a run knows each value"),
            Refusal::Record { mut error, at } => {
                let place = marked(text, at);
                error.detail = Some(match error.detail.take() {
                    Some(d) => format!("{place}\n{d}"),
                    None => place,
                });
                Failure {
                    error: *error,
                    at,
                    correction: None,
                }
            }
        }
    }
}

impl From<Box<ParseFault>> for Refusal {
    fn from(f: Box<ParseFault>) -> Refusal {
        Refusal::Fault(f)
    }
}

/// The refusal `code` at `at`: "`subject` must be `expected`".
fn must(
    code: &'static str,
    at: SourceSpan,
    subject: impl Into<Phrase>,
    verb: &'static str,
    expected: impl Into<Phrase>,
) -> Refusal {
    let fault = Box::new(fault::must(subject, verb, expected));
    Refusal::Fault(Box::new(ParseFault { code, at, fault }))
}

/// `refusal` with the suggestion `hint`.
pub(crate) fn hinted(mut refusal: Refusal, hint: impl Into<Phrase>) -> Refusal {
    if let Refusal::Fault(f) = &mut refusal {
        let fault = Fault::clone(&f.fault);
        *f.fault = fault.hint(hint);
    }
    refusal
}

/// A name that `session` holds no value of. The suggestion of a
/// near name takes the mark `@` where `marked`.
pub(crate) fn unknown_name(name: &str, at: SourceSpan, marked: bool, session: &Session) -> Refusal {
    // Python's constants, which are names in r8.
    if let Some(ours) = match name {
        "True" | "T" => Some("true"),
        "False" | "F" => Some("false"),
        _ => None,
    } {
        let name = Part::Name(name.to_string());
        let refusal = must(
            "session_value_unknown",
            at,
            name,
            "must be written",
            code(ours),
        );
        return refusal.renamed(Some(ours.to_string()));
    }
    unknown_value(name, at, marked, session)
}

/// A name that `session` holds no value of, as `written` in the text, with its mark
/// `@` or without. The suggestion of a near name takes the mark where `marked`.
pub(crate) fn unknown_value(
    written: &str,
    at: SourceSpan,
    marked: bool,
    session: &Session,
) -> Refusal {
    if let Some(refused) = session.removed_name(written, at) {
        return refused;
    }
    let name = written.trim_start_matches('@');
    let line = session.script_bindings.iter().find(|(n, _)| **n == *name);
    let near = nearest(name, session.names()).filter(|_| line.is_none());
    let near = near.map(|n| match marked {
        true => ["@", n].concat(),
        false => n.to_string(),
    });
    let refusal = must(
        "session_value_unknown",
        at,
        match written == name {
            true => Part::Name(name.to_string()),
            false => code(written),
        },
        "must name",
        match session.is_of_file {
            true => "a value that a line above defines",
            false => "a value that the session holds",
        },
    );
    match near {
        Some(near) => hinted(refusal, write(&near)).renamed(Some(near)),
        None if ["exit", "quit"].contains(&written) => hinted(refusal, leaving(session.is_of_file)),
        None => match line {
            Some((_, line)) => {
                let line = Part::Integer(*line as i128);
                let after = " of the script, which gives the name its value".into();
                hinted(refusal, phrase(["run line ".into(), line, after]))
            }
            None => hinted(refusal, "give the name a value on a line before this one"),
        },
    }
}

/// The name of the function of `help` where a value stands, without a call.
pub(crate) fn function_uncalled(help: &FunctionHelp, at: SourceSpan) -> Refusal {
    let refusal = must(
        "session_value_unknown",
        at,
        Part::Name(help.function.to_string()),
        "must have",
        "parentheses after it, since it is a function",
    );
    match help.examples.first() {
        Some(example) => hinted(refusal, write_as_in("write it as in ", example)),
        None => refusal,
    }
}

/// The statement `s` of `text`, without `const`, that gives `name`, a constant, a value. The
/// correction of a binding writes `const` before it.
pub(crate) fn constant_kept(name: &Identifier, s: &Statement, text: &str) -> Refusal {
    let refusal = must(
        "constant_kept",
        name.span(),
        phrase(["the constant ".into(), Part::Name(name.name().into())]),
        "must be given a new value",
        phrase(["with ".into(), code("const")]),
    );
    if !matches!(s.kind(), StatementKind::Binding { .. }) {
        return hinted(refusal, "give the workflow another name");
    }
    let start = s.span().start as usize;
    match corrected(text, start..start, "const ") {
        Some(c) => hinted(refusal, write(&c.line)).corrected_by(Some(c)),
        None => refusal,
    }
}

/// A call of a function that the shell lacks, with the suggestion `instead`.
pub(crate) fn unknown_function(name: &str, at: SourceSpan, instead: String) -> Refusal {
    no_function(name, at, Some(instead))
}

/// A call in an expression of a function that r8 lacks, with one string as its
/// argument where `column` is that string: polars' `col("crp")`.
pub(crate) fn unknown_operand(name: &str, at: SourceSpan, column: Option<&str>) -> Refusal {
    let hint = column.map(|c| format!("write a column by its name alone, `{c}`"));
    no_function(name, at, hint)
}

pub(crate) fn no_function(name: &str, at: SourceSpan, instead: Option<String>) -> Refusal {
    let sentence = format!("The shell has no function {}.", SYNTAX.name(name));
    let mut error = Diagnostic::new("function_unknown", Kind::Syntax, Severity::Error, sentence);
    error.suggestions = instead.map(Suggestion::words).into_iter().collect();
    Refusal::Record {
        error: Box::new(error),
        at,
    }
}

/// The suggestion to write one of `names`, or the one.
pub(crate) fn write_any(names: &[&str]) -> Phrase {
    let all = names.iter().map(|n| code(n)).collect();
    let lead = match names.len() {
        ..=2 => "write ",
        _ => "write one of ",
    };
    phrase([Part::Words(lead), Part::Series(all, "or")])
}

/// R's `subset()` of a table, which r8 writes as the call `call`.
pub(crate) fn subset_of_table(at: SourceSpan, call: &str) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        "a table",
        "must be given",
        phrase([
            Part::Words("to "),
            code("filter()"),
            Part::Words(", since "),
            Part::Op(Operator::Subset),
            Part::Words(" compares two lists"),
        ]),
    );
    hinted(refusal, write(call))
}

/// The call of `function`, which draws a chart, without a table; `call` is the same call
/// with its table before `|>`, where the call gives one.
pub(crate) fn chart_without_table(function: &str, at: SourceSpan, call: Option<String>) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        phrase([Part::Words("The table of "), code(&format!("{function}()"))]),
        "must be",
        phrase([
            Part::Words("given before "),
            code("|>"),
            Part::Words(", or by its name "),
            code("data"),
        ]),
    );
    let example = format!("labs |> {function}(age, crp)");
    hinted(
        refusal,
        match call {
            Some(call) => write(&call),
            None => write_as_in("write it as in ", &example),
        },
    )
}

/// The call of `function` without its table; `calls` are the same call with a table before
/// `|>` and with it as the first argument, and `held`, whether that is the one table of
/// the session.
pub(crate) fn without_table(
    function: &str,
    at: SourceSpan,
    [piped, first]: &[String; 2],
    held: bool,
) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        phrase([Part::Words("The table of "), code(&format!("{function}()"))]),
        "must be",
        phrase([
            Part::Words("given before "),
            code("|>"),
            Part::Words(" or as the first argument"),
        ]),
    );
    hinted(
        refusal,
        phrase([
            Part::Words(if held { "write " } else { "write it as in " }),
            code(piped),
            Part::Words(" or "),
            code(first),
        ]),
    )
}

/// The keys of a sort in `desc()` or after `-`, which r8 writes as the call `call`.
pub(crate) fn descending(name: &str, at: SourceSpan, call: &str) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        Part::Name(name.to_string()),
        "must be",
        "a name of a column or a list of names",
    );
    hinted(refusal, with_descending(write(call), call))
}

/// `hint`, the suggestion of `text`, with what `descending` lists where `text` gives it.
fn with_descending(mut hint: Phrase, text: &str) -> Phrase {
    if text.contains("descending = ") {
        hint.0.extend([
            Part::Words(", where "),
            Part::Name("descending".into()),
            Part::Words(" lists the columns that go from high to low"),
        ]);
    }
    hint
}

/// The column `name`, whose calculation reads `reads`, another column of the same
/// call; `steps` is the call in two steps where they are written so.
pub(crate) fn in_a_second_step(name: &str, reads: &str, steps: Option<String>) -> String {
    let (name, reads) = (SYNTAX.name(name), SYNTAX.name(reads));
    match steps {
        Some(steps) => format!(
            "write `{steps}`, with {name} in a second `set()`, which reads the column {reads}"
        ),
        None => format!(
            "write {name} in a `set()` after this call, which reads the column {reads} that the call makes"
        ),
    }
}

/// The call after `|>` of `function`, a function of a calculation, over a table, with the
/// statement `example`, which gives it a column.
pub(crate) fn piped_table(function: &str, at: SourceSpan, example: &str) -> Refusal {
    let what = phrase([Part::Words("a column, not a table before "), code("|>")]);
    let name = code(&format!("{function}()"));
    let refusal = must("pipeline_misplaced", at, name, "must have", what);
    hinted(refusal, write_as_in("give it a column, as in ", example))
}

/// The suggestion to write `text`.
pub(crate) fn write(text: &str) -> Phrase {
    phrase([Part::Words("write "), code(text)])
}

/// The suggestion for a call that r8 writes otherwise, `lead`, with an example.
pub(crate) fn write_as_in(lead: &'static str, example: &str) -> Phrase {
    phrase([Part::Words(lead), code(example)])
}

/// An argument that both its position and its name give; `call` is the call
/// without the one given by its name.
pub(crate) fn given_twice(name: &str, at: SourceSpan, call: &str) -> Refusal {
    let refusal = must(
        REPEATED,
        at,
        phrase([Part::Words("the argument "), Part::Name(name.to_string())]),
        "must be",
        "given once, by its place or by its name",
    );
    hinted(refusal, phrase([Part::Words("write "), code(call)]))
}

/// How to use the values of the sensitive column `column` of `table`: from the table without
/// its mark. The names of a table and of a column are no values: `:values` and the print of
/// the table show them for a sensitive column too.
pub(crate) fn without_mark(table: &str, column: &str) -> Phrase {
    phrase([
        Part::Words("calculate it from "),
        code(&format!("set({table}, sensitive = {{{column}: false}})")),
        Part::Words(", the table without the mark of "),
        code(column),
    ])
}

/// The value `written`, which is sensitive, in a call that would show it; `way` is how to
/// use it from a table of the session, where it holds one sensitive column alone.
pub(crate) fn sensitive(written: &str, at: SourceSpan, way: Option<Phrase>) -> Refusal {
    let expected = "a value that is not sensitive, since this call can show it";
    let refusal = must("value_sensitive", at, code(written), "must be", expected);
    match way {
        Some(way) => hinted(refusal, way),
        None => refusal,
    }
}

/// The refusal of the call at `at`, whose reason would show the value of `name`, which is
/// sensitive.
pub(crate) fn reason_hidden(name: &str, at: SourceSpan) -> Refusal {
    let headline = format!(
        "The call was refused. Its reason is hidden, as it holds the sensitive value `{name}`."
    );
    let mut error = Diagnostic::new("value_sensitive", Kind::Syntax, Severity::Error, headline);
    error.suggestions = vec![Suggestion::words(format!(
        "to see the reason, write a value that is not sensitive in place of `{name}`"
    ))];
    Refusal::Record {
        error: Box::new(error),
        at,
    }
}

/// Brackets at `name`, which holds one value.
pub(crate) fn one_value(name: &str, at: SourceSpan) -> Refusal {
    let requirement = "without brackets, since it holds one value";
    must(ARGUMENT, at, code(name), "must be written", requirement)
}

/// Brackets after `name`, which holds `found`, such as a chart.
pub(crate) fn no_elements(name: &str, found: &'static str, at: SourceSpan) -> Refusal {
    let expected = "an array or a table, whose elements brackets take";
    found_as(must(ARGUMENT, at, code(name), "must be", expected), found)
}

/// The brackets after the array `name`, which hold `held` and no place, or a condition of
/// the array in place of the call `filter`, which takes the items for which it holds.
pub(crate) fn no_place(
    name: &str,
    held: Option<&Value>,
    filter: Option<&str>,
    at: SourceSpan,
) -> Refusal {
    let subject = phrase([Part::Words("the brackets after "), code(name)]);
    let expected = "the place of one item, a whole number from 1";
    let refusal = must(ARGUMENT, at, subject, "must hold", expected);
    let refusal = match held.map(|x| (x.constant(), x)) {
        None => found_as(refusal, "a condition"),
        Some((Some(l), x)) if is_scalar(&l) => found_as(refusal, code(&x.text())),
        Some(_) => found_as(refusal, "several values"),
    };
    match filter {
        Some(call) => hinted(refusal, write(call)),
        None => refusal,
    }
}

/// The place `place` in the array `name` of `count` items, which has no item there.
pub(crate) fn past_the_end(name: &str, place: i32, count: usize, at: SourceSpan) -> Refusal {
    if count == 0 {
        let expected = "an item, so that brackets can take one";
        return must(ARGUMENT, at, code(name), "must have", expected);
    }
    let subject = phrase([Part::Words("the place of an item of "), code(name)]);
    let expected = phrase([
        Part::Words("from 1 to "),
        Part::Integer(i128::try_from(count).unwrap_or(i128::MAX)),
    ]);
    let refusal = must(ARGUMENT, at, subject, "must be", expected);
    found_as(refusal, Part::Integer(i128::from(place)))
}

/// The brackets after `table`, which hold `found` and no name of a column, with the text
/// `hint` that is meant.
pub(crate) fn no_column(
    table: &str,
    found: &'static str,
    hint: Option<String>,
    at: SourceSpan,
) -> Refusal {
    let subject = phrase([Part::Words("the brackets after "), code(table)]);
    let refusal = must(ARGUMENT, at, subject, "must hold", "the name of one column");
    let refusal = found_as(refusal, found);
    match hint {
        Some(hint) => hinted(refusal, write(&hint)),
        None => refusal,
    }
}

/// The brackets after `table`, which hold a condition in place of the call of `filter()`:
/// `condition` as that call takes it, or an example with the column `column`.
pub(crate) fn rows_in_brackets(
    table: &str,
    condition: Option<&str>,
    column: &str,
    at: SourceSpan,
) -> Refusal {
    let refusal = no_column(table, "a condition", None, at);
    match condition {
        Some(condition) => hinted(refusal, write(&format!("filter({table}, {condition})"))),
        None => {
            let example = format!("filter({table}, !is_missing({column}))");
            let lead = "take rows by a condition on the columns, as in ";
            hinted(refusal, write_as_in(lead, &example))
        }
    }
}

/// `name`, a value of the session that holds the name of a column, without its mark in
/// the brackets after `table`.
pub(crate) fn unmarked_column(name: &str, table: &str, hint: &str, at: SourceSpan) -> Refusal {
    let expected = phrase([Part::Words("a column of "), code(table)]);
    let refusal = must(ARGUMENT, at, code(name), "must be", expected);
    let refusal = found_as(refusal, "a name that holds one");
    hinted(refusal, write(hint))
}

/// The element `written`, the column `column` of `table`, whose cells no array holds.
pub(crate) fn column_of_type(
    written: &str,
    table: &str,
    column: &str,
    cells: &OwnedColumn,
    at: SourceSpan,
) -> Refusal {
    let (found, is_ordered) = match cells {
        OwnedColumn::Date(_) => ("dates", true),
        OwnedColumn::Factor(_) => ("the levels of a categorical column", false),
        OwnedColumn::DateTime(_) | OwnedColumn::CivilDatetime(_) => ("dates and times", true),
        _ => ("values of another type", false),
    };
    let expected = "numbers, strings, or logical values";
    let refusal = found_as(
        must(UNSUPPORTED, at, code(written), "must hold", expected),
        found,
    );
    let select = code(&format!("select({table}, [{column}])"));
    let of_table = Part::Words(" for a table of the column alone");
    let max = code(&format!("{table} |> summarize({{max({column})}})"));
    let hint = match is_ordered {
        true => phrase([
            Part::Words("write "),
            max,
            Part::Words(" for one value of it, or "),
            select,
            of_table,
        ]),
        false => phrase([Part::Words("write "), select, of_table]),
    };
    hinted(refusal, hint)
}

/// The element `written`, the column `column` of `table`, which holds the double `found`,
/// that no constant of r8's text writes; `None` in a sensitive column.
pub(crate) fn column_not_finite(
    written: &str,
    table: &str,
    column: &str,
    found: Option<String>,
    at: SourceSpan,
) -> Refusal {
    let expected = "finite numbers";
    let refusal = must(UNSUPPORTED, at, code(written), "must hold", expected);
    let example = format!("{table} |> filter(is_finite({column}))");
    let refusal = match found {
        Some(found) => found_as(refusal, code(&found)),
        None => refusal,
    };
    hinted(
        refusal,
        write_as_in("take the other rows first, as in ", &example),
    )
}

/// An argument of the function `function` that this version does not read.
pub(crate) fn unread(name: &str, at: SourceSpan) -> Refusal {
    must(
        UNSUPPORTED,
        at,
        Part::Name(name.to_string()),
        "must be",
        "left out, since this version of r8 does not read it",
    )
}

/// A call of a function that this version does not run.
pub(crate) fn not_run(name: &str, at: SourceSpan) -> Refusal {
    must(
        UNSUPPORTED,
        at,
        Part::Name(name.to_string()),
        "must be",
        "left out, since this version of r8 does not run it",
    )
}

const ARGUMENT: &str = "argument_form";
const REPEATED: &str = "argument_repeated";

/// The place of a word of a command line, which no text holds.
const NO_PLACE: SourceSpan = SourceSpan { start: 0, end: 0 };

/// An argument for which `expected` stands, such as a condition, with an
/// example of it.
pub(crate) fn argument(
    name: &str,
    at: SourceSpan,
    expected: &'static str,
    example: &str,
) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        Part::Name(name.to_string()),
        "must be",
        expected,
    );
    let hint = write_as_in("write it as in ", example);
    hinted(refusal, with_descending(hint, example))
}

/// The entry `column` of `types`, whose type is that of no column of a table, such as
/// `Array<double>`.
pub(crate) fn not_a_column_type(column: &str, at: SourceSpan) -> Refusal {
    argument(
        column,
        at,
        "a type that a column of a table can have",
        "labs |> set(types = {crp: double(allow_missing = true)})",
    )
}

/// The calculation of the column `column` that is the name of the type `ty`.
pub(crate) fn type_as_calculation(column: &str, ty: &str, at: SourceSpan) -> Refusal {
    let name = Part::Name(column.to_string());
    let refusal = must(ARGUMENT, at, name, "must be", "a calculation");
    let refusal = found_as(refusal, phrase([Part::Words("the type "), code(ty)]));
    let hint = "to change the type of a column, write it as in ";
    let example = "labs |> set(types = {crp: double(allow_missing = true)})";
    hinted(refusal, phrase([Part::Words(hint), code(example)]))
}

/// The entry `column` of `types`, a column that `values` of the same call calculates.
pub(crate) fn type_of_a_calculation(column: &str, at: SourceSpan) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        Part::Name(column.to_string()),
        "must be",
        phrase([
            Part::Words("left out of "),
            code("types"),
            Part::Words(", since this call calculates it"),
        ]),
    );
    let hint = [
        Part::Words("change its type afterwards, in a second call of "),
        code("set()"),
    ];
    hinted(refusal, phrase(hint))
}

/// The argument `types` of a step of a workflow, whose saved form holds no type of a column.
pub(crate) fn types_in_a_step(at: SourceSpan) -> Refusal {
    must(
        UNSUPPORTED,
        at,
        Part::Name("types".to_string()),
        "must be",
        "left out in a workflow, whose steps cannot change the type of a column",
    )
}

/// `nothing` as the calculation of the column `name`, which the table has where
/// `held`.
pub(crate) fn no_calculation(name: &str, at: SourceSpan, held: bool) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        Part::Name(name.to_string()),
        "must be",
        "a calculation",
    );
    let refusal = found_as(refusal, Part::Token("nothing"));
    let name = Part::Name(name.to_string());
    match held {
        true => {
            let Part::Name(column) = &name else {
                unreachable!()
            };
            let drop = format!("drop({})", SYNTAX.call(&list(&[column])));
            let hint = [
                Part::Words("write "),
                code(&drop),
                Part::Words(" to remove the column"),
            ];
            hinted(refusal, phrase(hint))
        }
        false => hinted(
            refusal,
            phrase([Part::Words("leave "), name, Part::Words(" out")]),
        ),
    }
}

/// The name `name` with a dot, as R writes one, and the line with r8's name.
pub(crate) fn dotted_name(name: &str, at: SourceSpan, correction: Option<Correction>) -> Refusal {
    let refusal = must(ARGUMENT, at, "a name", "must hold", "no dot");
    let refusal = found_as(refusal, code(name));
    match &correction {
        Some(c) => hinted(refusal, write(&c.line)).corrected_by(correction),
        None => refusal,
    }
}

/// R's `na.rm = FALSE`, and the line without it.
pub(crate) fn keeps_missing(at: SourceSpan, correction: Option<Correction>) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        code("na.rm"),
        "must be",
        phrase([
            Part::Words("left out, since missing values stay unless a call takes "),
            Part::Token("skip_missing = true"),
        ]),
    );
    match &correction {
        Some(c) => hinted(refusal, write(&c.line)).corrected_by(correction),
        None => refusal,
    }
}

/// A function that the text calls after the point `at`; `line` is the statement
/// as r8 writes it.
pub(crate) fn after_point(at: SourceSpan, correction: Option<Correction>) -> Refusal {
    let sentence = "A function must be called after `|>`, not after a dot.";
    let mut error = Diagnostic::new("token_unexpected", Kind::Syntax, Severity::Error, sentence);
    let example = || write_as_in("write it as in ", "labs |> filter(crp > 10)").text(SYNTAX);
    let line = correction.as_ref().map(|c| c.line.clone());
    error.suggestions = vec![Suggestion::words(line.unwrap_or_else(example))];
    let error = Box::new(error);
    Refusal::Record { error, at }.corrected_by(correction)
}

/// A command of the prompt, `?filter` or `:help`, in a file or a text that is piped
/// to r8.
pub(crate) fn prompt_command_outside(at: SourceSpan) -> Refusal {
    let refusal = must(
        UNSUPPORTED,
        at,
        "a command of the prompt",
        "must be",
        "typed at r8's prompt",
    );
    let refusal = found_as(refusal, "in a file or a pipe");
    hinted(
        refusal,
        "leave the line out, or start r8 without a file and type it there",
    )
}

/// A command of the system's shell in a file or a text that is piped to r8.
pub(crate) fn command_outside_prompt(at: SourceSpan) -> Refusal {
    let refusal = must(
        UNSUPPORTED,
        at,
        "a command of the system's shell",
        "must be",
        "typed at r8's prompt",
    );
    let refusal = found_as(refusal, "in a file or a pipe");
    hinted(
        refusal,
        "leave the line out, and run the command before or after r8",
    )
}

/// The argument `written` of `remove()`, which is no name.
pub(crate) fn not_a_name(at: SourceSpan, written: &str, instead: Phrase) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        code("remove()"),
        "must be given",
        "names of values",
    );
    hinted(found_as(refusal, code(written)), instead)
}

/// A name in quotes, which `remove()` takes without them.
pub(crate) fn name_in_quotes(at: SourceSpan, instead: Phrase) -> Refusal {
    let subject = phrase([Part::Words("the names in "), code("remove()")]);
    let refusal = must(ARGUMENT, at, subject, "must be written", "without quotes");
    hinted(refusal, instead)
}

/// A call of `remove()` without a name.
pub(crate) fn no_name(at: SourceSpan, instead: Phrase) -> Refusal {
    let names = "at least one name of a value";
    hinted(
        must(ARGUMENT, at, code("remove()"), "must be given", names),
        instead,
    )
}

/// The `verbosity` of `remove()` that is no whole number.
pub(crate) fn verbosity(at: SourceSpan) -> Refusal {
    let name = Part::Name("verbosity".to_string());
    must(ARGUMENT, at, name, "must be", "a whole number, 0 or more")
}

/// A call of `remove()` inside a statement.
pub(crate) fn removal_inside(at: SourceSpan, instead: Phrase) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        code("remove()"),
        "must stand",
        "alone on its line",
    );
    hinted(found_as(refusal, "inside another statement"), instead)
}

/// `word`, such as `del`, which begins the removal of `what` in another language, where r8
/// has `by`, with the suggestion `instead`.
pub(crate) fn word_of_removal(
    word: &str,
    at: SourceSpan,
    what: &'static str,
    by: &str,
    instead: Phrase,
) -> Refusal {
    let refusal = must(UNSUPPORTED, at, what, "must be removed with", code(by));
    hinted(found_as(refusal, code(word)), instead)
}

/// The table that the session holds as `name`, in a calculation outside a table.
pub(crate) fn table_in_calculation(name: &str, at: SourceSpan, call: Option<&str>) -> Refusal {
    let refusal = must(
        UNSUPPORTED,
        at,
        Part::Name(name.to_string()),
        "must be",
        "given to a function that takes a table",
    );
    let example = format!(
        "{} |> {}",
        SYNTAX.name(name).trim_matches('`'),
        call.unwrap_or("summarize({n: n()})")
    );
    hinted(refusal, write_as_in("write it as in ", &example))
}

/// The name of a type or of a structure, `found`, in a calculation.
pub(crate) fn printed_in_calculation(name: &str, found: &'static str, at: SourceSpan) -> Refusal {
    let subject = Part::Name(name.to_string());
    let value = "a number or a string";
    let refusal = must(UNSUPPORTED, at, subject, "must be", value);
    found_as(refusal, found)
}

/// `all()` or `any()`, `op`, of the condition `of`, which reads columns, in the
/// parameter `name`. A filter asks its condition of each row already. Where `of` is
/// a column of no conditions, not `is_condition`, the hint is in words.
pub(crate) fn every_row(
    op: Operator,
    of: &str,
    is_condition: bool,
    name: &str,
    at: SourceSpan,
) -> Refusal {
    let refusal = must(ARGUMENT, at, Part::Op(op), "must read", "a list");
    let refusal = found_as(refusal, "the rows of a column");
    let (write, why) = match (name, op) {
        ("rule", _) => (of.to_string(), " to keep each row where it is true"),
        (_, Operator::All) => (
            format!("count({of}) == n()"),
            " to ask whether it is true in every row",
        ),
        _ => (
            format!("count({of}) > 0"),
            " to ask whether it is true in a row",
        ),
    };
    if !is_condition {
        let hint = [
            Part::Words("count the rows where a comparison of the column is true, with "),
            code("count()"),
        ];
        return hinted(refusal, phrase(hint));
    }
    let hint = [Part::Words("write "), code(&write), Part::Words(why)];
    hinted(refusal, phrase(hint))
}

/// The argument `descriptor` of a read, given `found`.
pub(crate) fn not_a_descriptor(at: SourceSpan, found: String) -> Refusal {
    let name = Part::Name("descriptor".to_string());
    let must_be = phrase([
        Part::Token("true"),
        Part::Words(", "),
        Part::Token("false"),
        Part::Words(", or the path of a "),
        Part::Token(".r8h"),
        Part::Words(" file"),
    ]);
    let refusal = must(ARGUMENT, at, name, "must be", must_be);
    let refusal = found_as(refusal, code(&found));
    hinted(refusal, write("descriptor = \"labs.csv.r8h\""))
}

/// The path of a file that the call writes as `text`, which is no string; `example`
/// is the name of a file that the function takes.
pub(crate) fn not_a_path(name: &str, at: SourceSpan, text: &str, example: &str) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        Part::Name(name.to_string()),
        "must be",
        match example.ends_with('/') {
            true => "the path of a directory, in double quotes",
            false => "the path of a file, in double quotes",
        },
    );
    let is_path = text.contains(['.', '/']) && !text.contains(['"', '(', '[', '{', ' ']);
    match is_path {
        true => hinted(refusal, write(&format!("\"{text}\""))),
        false => hinted(
            refusal,
            phrase([
                Part::Words("write it as in "),
                code(&format!("\"{example}\"")),
            ]),
        ),
    }
}

/// The path `file` of a call that writes a chart, which names no page.
pub(crate) fn not_a_page(at: SourceSpan, file: &str) -> Refusal {
    let expected = phrase([
        Part::Words("the path of a page, which ends in "),
        code(".html"),
    ]);
    let name = Part::Name("file".to_string());
    let refusal = must(ARGUMENT, at, name, "must be", expected);
    let refusal = found_as(refusal, code(&SYNTAX.string(file)));
    let page = std::path::Path::new(file).with_extension("html");
    match page.file_name() {
        Some(_) => hinted(refusal, write(&SYNTAX.string(&page.to_string_lossy()))),
        None => hinted(refusal, write("\"chart.html\"")),
    }
}

/// A chart that a version of r8 without its pages is to write.
#[cfg(not(feature = "program"))]
pub(crate) fn no_page(at: SourceSpan) -> Refusal {
    let expected = "a table, since this version of r8 writes no charts";
    must(
        UNSUPPORTED,
        at,
        Part::Name("x".to_string()),
        "must be",
        expected,
    )
}

/// An argument that takes a table, given `found`, the words of a value that prints
/// alone, or the text of another; `piped`, by the value before
/// `|>`, where the text does not write the parameter's name. `held` is a table of the
/// session.
pub(crate) fn not_a_table(
    name: &str,
    piped: bool,
    at: SourceSpan,
    found: Result<&'static str, String>,
    held: Option<&str>,
) -> Refusal {
    let subject = if piped {
        phrase([Part::Words("the value before "), Part::Token("|>")])
    } else {
        phrase([Part::Name(name.to_string())])
    };
    let refusal = must(ARGUMENT, at, subject, "must be", "a table");
    let refusal = match found {
        Err(text) => found_as(refusal, code(&text)),
        Ok(words) => found_as(refusal, words),
    };
    if let Some(held) = held {
        let table = Part::Name(held.to_string());
        return hinted(
            refusal,
            phrase([Part::Words("give a table, such as "), table]),
        );
    }
    hinted(
        refusal,
        phrase([
            Part::Words("read a table from a file first: "),
            Part::Token("labs = read_table(\"labs.csv\")"),
        ]),
    )
}

/// `{crp: mg/L}` for `{crp: "mg/L"}`, the argument `name` whose record holds a text
/// without its quotes; `write` is the record that the call means.
pub(crate) fn bare_text(
    name: &str,
    at: SourceSpan,
    expected: &'static str,
    write: &str,
) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        Part::Name(name.to_string()),
        "must be",
        expected,
    );
    let write = argument_text(name, &source(write));
    hinted(refusal, phrase([Part::Words("write "), write]))
}

/// The argument `name` with the value `value`, as a call writes it: `by =
/// ["site"]`.
fn argument_text(name: &str, value: &CallExpr) -> Part {
    code(&format!("{name} = {}", SYNTAX.call(value)))
}

/// An argument that takes a list of strings, given `found`; `write` holds the strings
/// that the call means.
pub(crate) fn not_a_list(
    name: &str,
    at: SourceSpan,
    found: Option<String>,
    write: &[&str],
) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        Part::Name(name.to_string()),
        "must be",
        "a string or a list of strings",
    );
    let write = argument_text(name, &list(write));
    hinted(of(refusal, found), phrase([Part::Words("write "), write]))
}

/// The suggestion of `write`, which reads the value of the session under `name`, where the
/// call names a column; a call of several lines is written as the name alone, with its mark.
pub(crate) fn for_the_value(write: &str, name: &str) -> Suggestion {
    let marked = format!("@{name}");
    let write = if write.contains('\n') { &marked } else { write };
    Suggestion::words(format!(
        "write `{write}` for the value that you named `{name}`"
    ))
}

/// An argument that takes names of columns, given `found`, with an example of it.
pub(crate) fn not_columns(
    name: &str,
    at: SourceSpan,
    expected: &'static str,
    found: Option<String>,
    example: &str,
) -> Refusal {
    of(argument(name, at, expected, example), found)
}

/// The column `name`, whose name has a dot and stands without backticks, and the corrected
/// line, or the name alone where no line runs.
pub(crate) fn name_without_backticks(
    name: &str,
    at: SourceSpan,
    correction: Option<&Correction>,
) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        phrase([
            Part::Words("The name of the column "),
            Part::Name(name.to_string()),
        ]),
        "must be",
        "in backticks, since it has a dot",
    );
    let line = correction.map_or_else(|| bare(name), |c| c.line.clone());
    hinted(refusal, phrase([Part::TypeName(line)]))
}

/// `refusal` with `found`, the text of the value given, where it has one.
fn of(refusal: Refusal, found: Option<String>) -> Refusal {
    match found {
        Some(found) => found_as(refusal, code(&found)),
        None => refusal,
    }
}

/// `refusal` with what the text holds.
fn found_as(mut refusal: Refusal, found: impl Into<Phrase>) -> Refusal {
    if let Refusal::Fault(f) = &mut refusal {
        let fault = Fault::clone(&f.fault);
        *f.fault = fault.found(found);
    }
    refusal
}

/// The strings `names` as an argument takes them: one alone, several in a list.
pub(crate) fn list(names: &[&str]) -> CallExpr {
    let string = |n: &&str| Logic::String((*n).into());
    CallExpr::Expression(match names {
        [one] => string(one),
        names => Logic::Array(names.iter().map(string).collect()),
    })
}

const UNSUPPORTED: &str = "statement_unsupported";

/// The name `name`, a column of `table` and no saved value, in a calculation outside a
/// table, with the call that computes a column.
pub(crate) fn column_without_table(name: &str, at: SourceSpan, table: &str, call: &str) -> Refusal {
    let refusal = must(
        "session_value_unknown",
        at,
        Part::Name(name.to_string()),
        "must be",
        "a saved value here",
    );
    let table = Part::Name(table.to_string());
    let refusal = found_as(refusal, phrase([Part::Words("a column of "), table]));
    let instead = Part::Words(" to calculate with the column");
    hinted(
        refusal,
        phrase([Part::Words("write "), code(call), instead]),
    )
}

/// The value `name` of the session with the mark `@`, where no call reads columns by their
/// names; `meant` is the expression without the marks.
pub(crate) fn needless_mark(
    name: &str,
    at: SourceSpan,
    meant: &str,
    corrected: Option<Correction>,
) -> Refusal {
    let refusal = must(
        UNSUPPORTED,
        at,
        code(&format!("@{name}")),
        "must be written",
        phrase([
            Part::Words("without "),
            Part::Token("@"),
            Part::Words(", which marks a saved value among the columns of a table"),
        ]),
    );
    // The whole statement, whose name a part of it would lose.
    let line = corrected.as_ref().map(|c| c.line.clone());
    let written = line.filter(|l| l.contains(meant));
    hinted(refusal, write(written.as_deref().unwrap_or(meant))).corrected_by(corrected)
}

/// The calculation that the text writes as `written`, whose result is `found` in place of `expected`, with
/// the reason `why` and the suggestion `hint`.
fn result(
    written: &str,
    (expected, found): (&'static str, Option<&'static str>),
    why: Option<String>,
    hint: Option<&str>,
    at: SourceSpan,
) -> Refusal {
    let subject = code(written);
    // The words between backticks are the names of arguments and values.
    let parts = expected.split('`').enumerate();
    let parts = parts.map(|(i, words)| match i % 2 {
        0 => Part::Words(words),
        _ => Part::Token(words),
    });
    let fault = Fault::required(Shape::Form, subject, "must have", Phrase(parts.collect()));
    let fault = match found {
        Some(found) => fault.found(found),
        None => fault,
    };
    let sentence = format!("{}.", fault.first_sentence(SYNTAX));
    without_value(sentence, why, hint, at)
}

/// The refusal of a calculation without a value, whose message begins with `sentence`.
fn without_value(
    sentence: String,
    why: Option<String>,
    hint: Option<&str>,
    at: SourceSpan,
) -> Refusal {
    let code = "expression_no_value";
    let error = Diagnostic {
        detail: why,
        suggestions: hint.map(Suggestion::words).into_iter().collect(),
        ..Diagnostic::new(code, Kind::Value, Severity::Error, sentence)
    };
    Refusal::Record {
        error: Box::new(error),
        at,
    }
}

/// The calculation `written`, which has no value for the reason `cause`: in the words of
/// the core for the operation that has none, `sentence`, where it states them.
pub(crate) fn no_value(
    written: &str,
    sentence: Option<String>,
    cause: Undefined,
    at: SourceSpan,
) -> Refusal {
    let hint = match cause {
        Undefined::IntegerOverflow => {
            Some("write a number with a point, such as `2.0`, to calculate in doubles")
        }
        Undefined::NotWhole => Some("round the number first, as in `as_integer(round(3.5))`"),
        _ => None,
    };
    if let Some(sentence) = sentence {
        return without_value(sentence, None, hint, at);
    }
    let (expected, found) = match cause.requirement() {
        Some(expected) => (expected, None),
        None => ("a value", Some(cause.text())),
    };
    result(written, (expected, found), None, hint, at)
}

/// The calculation `written`, whose result is infinite, or `NaN` where `nan` is true, as
/// the difference of two infinite results is; `None` for a sensitive result, whose refusal
/// does not state which.
pub(crate) fn not_finite(written: &str, nan: Option<bool>, at: SourceSpan) -> Refusal {
    let found = match nan {
        Some(true) => ("a number as its result", Some("NaN")),
        _ => ("a finite result", nan.map(|_| "an infinite one")),
    };
    result(written, found, None, None, at)
}

/// The condition `written` over values of the session, whose value `found` is not `true` or
/// `false`. `example` is a condition that is one, and `lead` the words before it.
pub(crate) fn not_one_logical(
    written: &str,
    found: &Value,
    (lead, example): (&'static str, &str),
    at: SourceSpan,
) -> Refusal {
    let subject = phrase(["the condition ".into(), code(written)]);
    let expected = phrase([Part::Token("true"), " or ".into(), Part::Token("false")]);
    let refusal = must(ARGUMENT, at, subject, "must be", expected);
    let found = match found {
        Value::Table(_) => "a table".into(),
        Value::Rule(_) => "a rule".into(),
        Value::Typed(x) if x.is_array() => "an array".into(),
        Value::Typed(x) if x.is_sensitive() => "a sensitive value".into(),
        found => (found.printed_kind()).map_or_else(|| code(&found.text()), Part::Words),
    };
    hinted(found_as(refusal, found), write_as_in(lead, example))
}

/// The calculation `written`, whose result, the one cell of `column`, is of a type that no
/// name and no list holds.
pub(crate) fn not_saved(written: &str, column: &OwnedColumn, at: SourceSpan) -> Refusal {
    let found = match column {
        OwnedColumn::Date(_) => "a date",
        OwnedColumn::Factor(_) => "a level of a categorical column",
        _ => "a date and time",
    };
    let hint = match column {
        OwnedColumn::Date(_) => format!(
            "write it in the call that reads it, such as `labs |> filter(visit > {written})`"
        ),
        _ => "write it in the call that reads it".to_string(),
    };
    let expected = (
        "a number, a string, or a logical as its result",
        Some(found),
    );
    result(written, expected, None, Some(&hint), at)
}

/// The array `items` of no value, or of missing values alone, that the name `name` takes:
/// an array has the type of its values.
pub(crate) fn no_type(name: &str, items: &[Logic], at: SourceSpan) -> Refusal {
    let expected = "an array with at least one value that is not missing";
    let found = Part::Expr(Box::new(Logic::Array(items.into())));
    let refusal = found_as(
        must(UNSUPPORTED, at, code(name), "must be", expected),
        found,
    );
    if !items.is_empty() {
        return refusal;
    }
    let hint = "write an empty array in the call that takes it, as in ";
    hinted(refusal, write_as_in(hint, "labs |> sort([])"))
}

/// An item of a list that is no constant.
pub(crate) fn not_an_item(at: SourceSpan) -> Refusal {
    must(
        UNSUPPORTED,
        at,
        "each item of a list",
        "must be",
        "one constant, such as a number or a string",
    )
}

/// An item of an array that has another type than the first one.
pub(crate) fn mixed_items(at: SourceSpan, fault: Box<Fault>) -> Refusal {
    Refusal::Fault(Box::new(ParseFault {
        code: "rule_type",
        at,
        fault,
    }))
}

/// A record outside a call.
///
/// Where a name takes the calculations `written`, the suggestion keeps them by `calcs()`.
pub(crate) fn record_alone(at: SourceSpan, written: Option<&str>) -> Refusal {
    let refusal = must(
        UNSUPPORTED,
        at,
        "names and values in braces",
        "must be",
        "given to a function",
    );
    let Some(written) = written else {
        return refusal;
    };
    let hint = [
        Part::Words("write "),
        code(&format!("{CALCS}({written})")),
        Part::Words(" to keep calculations for later"),
    ];
    hinted(refusal, phrase(hint))
}

/// The suggestion to read the calculations that the name `name` holds by the mark `@`.
pub(crate) fn with_mark(name: &str) -> Phrase {
    phrase([
        Part::Words("write "),
        code(&format!("@{}", bare(name))),
        Part::Words(" to read the calculations that the name holds"),
    ])
}

/// `nothing` outside a call.
pub(crate) fn nothing_alone(at: SourceSpan) -> Refusal {
    let refusal = must(
        UNSUPPORTED,
        at,
        Part::Token("nothing"),
        "must be",
        "the value of a function's argument, which leaves the argument out",
    );
    hinted(
        refusal,
        phrase([
            Part::Words("write "),
            Part::Token("missing"),
            Part::Words(" for a value that is not known"),
        ]),
    )
}

/// The name `name` of a workflow at `at`, whose call r8 reads as that of another function.
pub(crate) fn name_of_function(name: &str, at: SourceSpan) -> Refusal {
    let name = Part::Name(name.to_string());
    let expected = "another word, since r8 reads a call of this name as one of its own functions";
    let refusal = must("name_not_identifier", at, name, "must be", expected);
    hinted(refusal, "choose another name")
}

/// A value of the kind `found`, such as `a chart`, for the argument `name` of the type `ty`,
/// which the core describes.
pub(crate) fn not_of_type(
    name: &str,
    at: SourceSpan,
    ty: &FieldType,
    found: &'static str,
) -> Refusal {
    let expected = phrase([Part::Type(Ty::of(ty, None))]);
    let refusal = must(
        ARGUMENT,
        at,
        Part::Name(name.to_string()),
        "must be",
        expected,
    );
    found_as(refusal, found)
}

/// The suggestion for one value given where an array is taken.
pub(crate) const IN_BRACKETS: &str = "put the value in square brackets, which make an array of it";

/// The suggestion for the default of the parameter `name` whose file is not read.
pub(crate) fn default_file(name: &str) -> Phrase {
    phrase([
        Part::Words("put the default file of "),
        Part::Name(name.to_string()),
        Part::Words(
            " in the folder of the script that declares the workflow, or give another file for it in the call",
        ),
    ])
}

/// The argument of `format_shell()` at `at`, or its name for a call without one.
pub(crate) fn not_a_program(at: SourceSpan) -> Refusal {
    let expected = phrase([Part::Words("a call of "), code("program()")]);
    let example =
        "format_shell(program(\"sort\", [\"labs.csv\"], stdout = output_file(\"sorted.csv\")))";
    let refusal = must(ARGUMENT, at, Part::Name("call".into()), "must be", expected);
    hinted(
        refusal,
        write_as_in("write the call itself, as in ", example),
    )
}

/// The name `name` at `at` of `found`, a value that no program takes.
pub(crate) fn no_word(name: &str, found: &'static str, at: SourceSpan) -> Refusal {
    let expected = "a file, a directory, a string, or a number";
    let refusal = must(ARGUMENT, at, Part::Name(name.into()), "must be", expected);
    found_as(refusal, found)
}

/// A call of `format_shell()` at `at` in r8 without the system's shell, that of a browser.
#[cfg(not(feature = "program"))]
pub(crate) fn no_shell(at: SourceSpan) -> Refusal {
    let expected = "left out, since r8 in a browser has no terminal that could run the line";
    let refusal = must(UNSUPPORTED, at, code("format_shell()"), "must be", expected);
    hinted(refusal, "call it in the r8 that you start in a terminal")
}

/// What stands before the steps that write each call of a step as a step of its own.
pub(crate) const STEPS_IN_PLACE: &str = "write these steps in its place:";

/// The suggestion for an `if` without `else` in the body of a workflow.
pub(crate) const ELSE_OF_STEP: &str =
    "add an `else` that names the step or the parameter for a run in which no condition holds";

/// A call of `program()`, or of a function of its arguments, inside an `if` or a calculation.
pub(crate) fn program_inside(at: SourceSpan) -> Refusal {
    let expected = phrase([
        Part::Words("a statement of its own, not a part of an "),
        Part::Token("if"),
        Part::Words(" or of a calculation"),
    ]);
    let refusal = must(
        UNSUPPORTED,
        at,
        Part::Token("program()"),
        "must be",
        expected,
    );
    let hint = phrase([
        Part::Words(
            "give each program a name in a statement of its own, and then choose between their results with ",
        ),
        Part::Token("if"),
        Part::Words(". Both programs then run"),
    ]);
    hinted(refusal, hint)
}

/// A call of `function`, `program()` or a function of its arguments, outside a workflow.
pub(crate) fn program_outside(function: &str, at: SourceSpan) -> Refusal {
    let refusal = must(
        UNSUPPORTED,
        at,
        code(&[function, "()"].concat()),
        "must be written",
        "inside a workflow, between its braces",
    );
    let help = code(&[":help ", function].concat());
    let hint = match function {
        "program" => phrase([
            Part::Words("read "),
            help,
            Part::Words(
                ", which shows such a workflow; for the call as one line for a terminal, give it to ",
            ),
            Part::Token("format_shell()"),
        ]),
        _ => phrase([
            Part::Words("read "),
            help,
            Part::Words(", which shows such a workflow"),
        ]),
    };
    hinted(refusal, hint)
}

/// The call of `name`, a workflow, at `at`, where r8 starts no program.
#[cfg(not(all(unix, feature = "program")))]
pub(crate) fn workflow_call(name: &str, at: SourceSpan) -> Refusal {
    let expected = "called in the program r8 on macOS or on Linux, which alone can start the programs of a workflow";
    let call = fault::code(&[name, "()"].concat());
    hinted(
        must(UNSUPPORTED, at, call, "must be", expected),
        "run this statement there",
    )
}

/// The argument `name` of a script, whose type `ty` in notation, at `at`, no name of a session
/// holds.
pub(crate) fn type_of_argument(name: &str, ty: &str, at: SourceSpan) -> Refusal {
    let array = Part::Words("an array of one of these");
    let single = crate::arguments::SINGLE_TYPES.map(code);
    let held = single
        .into_iter()
        .chain([array, code("File"), code("Directory")]);
    let refusal = must(
        UNSUPPORTED,
        at,
        phrase([
            Part::Words("the type of the argument "),
            Part::Name(name.to_string()),
        ]),
        "must be",
        phrase([
            Part::Series(held.collect(), "or"),
            Part::Words(", not "),
            code(ty),
        ]),
    );
    hinted(
        refusal,
        phrase([
            Part::Words("declare it as "),
            code("string"),
            Part::Words(", and convert the string where the script reads it"),
        ]),
    )
}

/// The default of the argument `name` of a script that is no constant.
pub(crate) fn default_calculated(name: &str, at: SourceSpan) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        phrase([Part::Words("the default of "), Part::Name(name.to_string())]),
        "must be",
        phrase([
            Part::Words("a value, such as "),
            code("0.5"),
            Part::Words(" or "),
            code("[\"a\", \"b\"]"),
            Part::Words(", not a calculation"),
        ]),
    );
    hinted(
        refusal,
        write_as_in("write the value itself, as in ", "cutoff: double = 0.5"),
    )
}

/// The argument `name` of a script, of the type `ty` in notation, for which a run without a
/// command line has no value.
pub(crate) fn argument_without_value(name: &str, at: SourceSpan, ty: &str) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        phrase([Part::Words("the argument "), Part::Name(name.to_string())]),
        "must have",
        "a value here, since it has no default",
    );
    hinted(
        refusal,
        phrase([
            Part::Words("write a default after its type, "),
            code(ty),
            Part::Words(", or run the file with a value, as in "),
            code(&format!(":run study.r8 --{name}=...")),
        ]),
    )
}

/// The argument `option` of a script, `--file` of the type `ty` in notation, which a command
/// leaves out.
pub(crate) fn script_argument_missing(option: &str, ty: &str) -> Refusal {
    let refusal = must(
        ARGUMENT,
        NO_PLACE,
        code(option),
        "must be",
        "given, since the script has no default for it",
    );
    hinted(
        refusal,
        phrase([
            Part::Words("add "),
            code(&[option, "=..."].concat()),
            Part::Words(" with a value of the type "),
            code(ty),
        ]),
    )
}

/// The argument `option` of a script that a command gives again.
pub(crate) fn script_argument_twice(option: &str) -> Refusal {
    let refusal = must(REPEATED, NO_PLACE, code(option), "must be", "given once");
    hinted(refusal, "keep one of its values")
}

/// `written`, `--cutof`, which no argument of a script is called. `all` lists those that it has,
/// and `near` is the nearest one with the value.
pub(crate) fn script_argument_unknown(
    written: &str,
    all: &[String],
    near: Option<String>,
) -> Refusal {
    let all = all.iter().map(|a| code(a)).collect();
    let expected = phrase([
        Part::Words("an argument of the script: "),
        Part::Series(all, "or"),
    ]);
    let refusal = must(ARGUMENT, NO_PLACE, code(written), "must be", expected);
    match near {
        Some(near) => hinted(refusal, write(&near)),
        None => refusal,
    }
}

/// `written`, `--cutoff`, given to the script `file`, which takes no arguments.
pub(crate) fn script_without_arguments(written: &str, file: &str) -> Refusal {
    let expected = phrase([
        Part::Words("left out, since "),
        code(&shown(file)),
        Part::Words(" takes no arguments"),
    ]);
    let refusal = must(ARGUMENT, NO_PLACE, code(written), "must be", expected);
    hinted(
        refusal,
        write_as_in(
            "delete it, or declare it at the top of the file, as in ",
            "args {cutoff: double = 0.5}",
        ),
    )
}

/// The option `written` of the program `r8`, given as `word` after the script `file`.
pub(crate) fn option_after_file(written: &str, word: &str, file: &str) -> Refusal {
    let refusal = must(
        ARGUMENT,
        NO_PLACE,
        code(written),
        "must stand",
        "before the file, since it is an option of r8 and no argument of the script",
    );
    hinted(refusal, write(&format!("r8 {word} {}", shown(file))))
}

/// `word`, a value after a script without the name of its argument; `example` is the word with
/// the name of the first argument.
pub(crate) fn word_unnamed(word: &str, example: Option<&str>) -> Refusal {
    let expected = "given with the name of its argument";
    let refusal = must(ARGUMENT, NO_PLACE, code(word), "must be", expected);
    match example {
        Some(example) => hinted(
            refusal,
            write_as_in("write the name first, as in ", example),
        ),
        None => hinted(refusal, "delete it, since the script takes no arguments"),
    }
}

/// `word`, `--cutoff` without `=` and a value; `example` is the argument with its value.
pub(crate) fn value_of_argument(word: &str, example: Option<&str>) -> Refusal {
    let expected = phrase([code("="), Part::Words(" and its value directly after it")]);
    let refusal = must(ARGUMENT, NO_PLACE, code(word), "must have", expected);
    match example {
        Some(example) => hinted(refusal, write(example)),
        None => refusal,
    }
}

/// `Kernel::Linear` at `at`, a variant `name` of the enum `of`, or a function without its
/// parentheses.
pub(crate) fn variant_alone(of: &TypeName, name: &Identifier, at: SourceSpan) -> Refusal {
    let refusal = must(
        UNSUPPORTED,
        at,
        code(&format!("{of}::{}", name.name())),
        "must be",
        "left out, since r8 cannot make a value of an enum yet",
    );
    hinted(refusal, "delete it")
}

/// The type that `name` declares by `word`, such as `struct`, which the shell reads and
/// has no values of.
pub(crate) fn type_without_values(word: &'static str, name: &Identifier) -> Refusal {
    let (subject, since) = match word {
        "struct" => (
            "the struct ",
            "left out, since r8 cannot make a value of a struct yet",
        ),
        "enum" => (
            "the enum ",
            "left out, since r8 cannot make a value of an enum yet",
        ),
        "type" => (
            "the type ",
            "left out, since r8 cannot use a declared type yet",
        ),
        _ => (
            "the table ",
            "left out, since r8 cannot check a table against a declared type yet",
        ),
    };
    let refusal = must(
        UNSUPPORTED,
        name.span(),
        phrase([Part::Words(subject), code(name.name())]),
        "must be",
        since,
    );
    hinted(refusal, "delete its declaration")
}

/// A declaration that begins with `word`, such as `namespace`, which the shell reads and
/// does not run.
pub(crate) fn declaration(word: &'static str, at: SourceSpan) -> Refusal {
    let refusal = must(
        UNSUPPORTED,
        at,
        Part::Token(word),
        "must be",
        "left out, since this version of r8 cannot run it yet",
    );
    hinted(refusal, "delete it")
}
