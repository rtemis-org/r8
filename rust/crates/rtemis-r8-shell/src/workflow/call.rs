//! The call of a workflow: its arguments, each as a value of the type of its parameter.
//!
//! An argument is matched to its parameter as that of a function of r8 is, by position or by
//! name. A type declares what a parameter takes, and the core checks the value against it.

use std::path::Path;
use std::sync::Arc;

use rtemis_r8::access::Access;
use rtemis_r8::diagnostic::conversions::{Conversions, Named, Subject};
use rtemis_r8::diagnostic::problems::{Context, NoObjects, Site, record};
use rtemis_r8::diagnostic::relations::Relation;
use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::ir::notation::notation;
use rtemis_r8::ir::{FieldType, FileCall, Literal, LiteralRef, ParamDef};
use rtemis_r8::table::owned::OwnedView;
use rtemis_r8::validate::{Options, RuleCache, ValueError, check_argument_access};
use rtemis_r8::value::{Cell, OwnedList, Refused, Within};
use rtemis_r8_lang::{Call, SourceSpan, Value as Written, ValueKind};

use super::DeclaredWorkflow;
use crate::arguments::ARGS;
use crate::call::{Source, matched, takes_doubles, to_doubles};
use crate::file_values::{DIRECTORY, FILE};
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Run, SYNTAX, Session};
use crate::value::{Value, literal};

/// A parameter at the call of `workflow`, or an argument of a script where there is none: its
/// name, its type, and the place of its argument.
#[derive(Clone, Copy)]
struct Place<'p> {
    workflow: Option<&'p str>,
    name: &'p str,
    ty: &'p FieldType,
    at: SourceSpan,
}

/// What a type takes at one value: that of an `optional()`, without the option.
fn required(ty: &FieldType) -> &FieldType {
    ty.present()
}

impl Session {
    /// The value that the call `c` of the workflow `w` gives. A session that follows a text
    /// checks the arguments that it knows, and starts nothing.
    pub(crate) fn workflow_value(
        &self,
        w: &DeclaredWorkflow,
        c: &Call,
        piped: Option<(Value, SourceSpan)>,
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        run.reads.push(c.name().name().into());
        let arguments = self.workflow_arguments(w, c, piped, run)?;
        if self.follows {
            return Err(Refusal::NotKnown);
        }
        #[cfg(all(unix, feature = "program"))]
        return self.workflow_run(w, arguments, c.span(), run);
        #[cfg(not(all(unix, feature = "program")))]
        {
            let _ = arguments;
            Err(refuse::workflow_call(c.name().name(), c.span()))
        }
    }

    /// `(workflow, call, value before |>) -> arguments`: one value for each parameter of `w`,
    /// in order, of the type of the parameter. An argument left out has the default, whose
    /// file is read from the folder of the text that declared the workflow.
    pub(crate) fn workflow_arguments(
        &self,
        w: &DeclaredWorkflow,
        c: &Call,
        piped: Option<(Value, SourceSpan)>,
        run: &mut Run<'_>,
    ) -> Result<Vec<Cell>, Refusal> {
        let name = c.name().name();
        let params = &w.held.def().params;
        let given = matched(c, piped, params, None, name, run.text)?;
        let mut told = Conversions::default();
        let mut cells = Vec::with_capacity(params.len());
        let mut is_known = true;
        for (p, given) in params.iter().zip(given) {
            let ParamDef::Full(d) = p else {
                unreachable!("untyped")
            };
            let ty = d.ty.as_ref().expect("typed");
            let of = |at| Place {
                workflow: Some(name),
                name: &d.name,
                ty,
                at,
            };
            // `nothing` is an argument left out.
            let given = given.filter(
                |(s, _)| !matches!(s, Source::Written(v) if matches!(v.kind(), ValueKind::Nothing)),
            );
            let cell = match (given, d.default.as_deref()) {
                (Some((Source::Written(v), at)), _) => self.written_cell(v, of(at), run, &mut told),
                (Some((Source::Piped(v), at)), _) => self.cell(&v, of(at), &mut told),
                (None, Some(default)) => self.default_cell(w, default, of(c.name().span()), run),
                (None, None) => {
                    let missing = Relation::CallArgumentMissing {
                        function: name.to_string(),
                        parameter: d.name.clone(),
                        notation: Some(notation(ty, SYNTAX)),
                        description: String::new(),
                    };
                    Err(Refusal::Record {
                        error: Box::new(Diagnostic::refusal(&missing, SYNTAX)),
                        at: c.name().span(),
                    })
                }
            };
            match cell {
                Ok(cell) => cells.push(cell),
                // The arguments after an unknown one are checked too.
                Err(Refusal::NotKnown) => is_known = false,
                Err(refused) => return Err(refused),
            }
        }
        if !is_known {
            return Err(Refusal::NotKnown);
        }
        if let Some(message) = told.record(SYNTAX, false) {
            run.sink.message(&message, run.at);
        }
        Ok(cells)
    }

    /// The argument `v` of the text. The items of a list of files are calls, each of which
    /// gives its file.
    fn written_cell(
        &self,
        v: &Written,
        of: Place<'_>,
        run: &mut Run<'_>,
        told: &mut Conversions,
    ) -> Result<Cell, Refusal> {
        if let (ValueKind::List(items), FieldType::Vec { element, .. }) =
            (v.kind(), required(of.ty))
            && matches!(
                **element,
                FieldType::File { .. } | FieldType::Directory { .. }
            )
        {
            let item = |v: &Written| {
                let (ty, at) = (&**element, v.span());
                self.written_cell(v, Place { ty, at, ..of }, run, told)
            };
            let items = items.iter().map(item).collect::<Result<_, _>>()?;
            let items = OwnedList::new(items).map_err(|e| refused(Refused::from(e), of, self))?;
            return self.checked(OwnedView::of(&Cell::List(Arc::new(items))), of, told);
        }
        let value = self.any_value(v, run)?;
        self.cell(&value, of, told)
    }

    /// `(value, name, type) -> cell`: the value `x`, written at `at`, in the stored form of the
    /// type `ty` of an argument of a script, which messages call `name`.
    pub(crate) fn argument_cell(
        &self,
        x: &Value,
        name: &str,
        ty: &FieldType,
        at: SourceSpan,
        told: &mut Conversions,
    ) -> Result<Cell, Refusal> {
        let workflow = None;
        let of = Place {
            workflow,
            name,
            ty,
            at,
        };
        self.cell(x, of, told)
    }

    /// The value `x` as an argument.
    fn cell(&self, x: &Value, of: Place<'_>, told: &mut Conversions) -> Result<Cell, Refusal> {
        let not_of_type = |found| refuse::not_of_type(of.name, of.at, of.ty, found);
        let takes_list = matches!(required(of.ty), FieldType::Vec { .. });
        let one = |found| refuse::hinted(not_of_type(found), refuse::IN_BRACKETS);
        let held = match x {
            Value::Unknown => return Err(Refusal::NotKnown),
            Value::File(_) if takes_list => return Err(one("a file")),
            Value::Directory(_) if takes_list => return Err(one("a directory")),
            Value::File(x) => Cell::File(Arc::clone(x)),
            Value::Directory(x) => Cell::Directory(Arc::clone(x)),
            Value::Table(x) => Cell::Table(Arc::new(x.clone())),
            x if x.is_sensitive() => return Err(self.sensitive(of.name, of.at)),
            x => {
                let Some(mut l) = x.constant().and_then(|l| literal(&l)) else {
                    return Err(not_of_type(x.printed_kind().unwrap_or("a rule")));
                };
                // A number written without a point is a double where the parameter takes one.
                if takes_doubles(of.ty) {
                    to_doubles(&mut l);
                }
                if takes_list && !matches!(l, Literal::List(_) | Literal::Null | Literal::Missing) {
                    return Err(one(l.kind()));
                }
                match l {
                    // A whole double is a form of an integer, which a literal is not.
                    Literal::Double(x) => Cell::Double(x.get()),
                    l => return self.checked(LiteralRef::new(&l), of, told),
                }
            }
        };
        self.checked(OwnedView::of(&held), of, told)
    }

    /// The default `l` of a parameter: the file of its call, or the constant.
    fn default_cell(
        &self,
        w: &DeclaredWorkflow,
        l: &Literal,
        of: Place<'_>,
        run: &mut Run<'_>,
    ) -> Result<Cell, Refusal> {
        let told = &mut Conversions::default();
        let Some(call) = FileCall::of(of.ty, l) else {
            return self.checked(LiteralRef::new(l), of, told);
        };
        if self.follows {
            return Err(Refusal::NotKnown);
        }
        let function = match of.ty {
            FieldType::Directory { .. } => DIRECTORY,
            _ => FILE,
        };
        let read = self.read_path(function, &call.path, &call.secondary_files, &w.folder, run);
        let (value, messages) = read.map_err(|state| {
            let mut error = Diagnostic::condition(&state, SYNTAX);
            let hint = refuse::default_file(of.name).text(SYNTAX);
            error.suggestions = vec![Suggestion::words(hint)];
            Refusal::Record {
                error: Box::new(error),
                at: of.at,
            }
        })?;
        for message in messages {
            run.sink.message(&message, run.at);
        }
        self.cell(&value, of, told)
    }

    /// `x` in the stored form of the type of `of`, or the refusal of its first problem.
    fn checked<'a, A: Access<'a>>(
        &self,
        x: A,
        of: Place<'_>,
        told: &mut Conversions,
    ) -> Result<Cell, Refusal> {
        let docs = &*self.declarations;
        let mut cache = RuleCache::default();
        let options = Options::default();
        let checked = check_argument_access(x, of.name, of.ty, docs, &mut cache, options);
        if !checked.errors.is_empty() {
            return Err(self.problems(&checked.errors, of));
        }
        let cell = Cell::of(x, of.ty, &Within::session(docs));
        let cell = cell.map_err(|e| refused(e, of, self))?;
        let subject = Subject::given_values(match of.workflow {
            Some(name) => Named::Function(name.to_string()),
            None => Named::Type(ARGS.to_string()),
        });
        told.add(subject, checked.changes);
        Ok(cell)
    }

    fn problems(&self, errors: &[ValueError], of: Place<'_>) -> Refusal {
        let context = Context::of(Site::Argument, "");
        let error = record(errors, &context, &NoObjects, &*self.declarations, SYNTAX);
        Refusal::Record {
            error: Box::new(error),
            at: of.at,
        }
    }
}

/// The refusal of a value that no memory holds.
fn refused(e: Refused, of: Place<'_>, session: &Session) -> Refusal {
    match e {
        Refused::Invalid(errors) => session.problems(&errors, of),
        Refused::Failed(e) => Refusal::Record {
            error: Box::new(e.diagnostic(SYNTAX)),
            at: of.at,
        },
    }
}

/// The folder from which the statements of the file at `script` read the files of defaults;
/// the working folder for a text without a file.
pub(crate) fn folder_of(script: Option<&Path>) -> Arc<Path> {
    let folder = script.and_then(Path::parent);
    let folder = std::path::absolute(folder.unwrap_or(Path::new("."))).unwrap_or_default();
    folder.into()
}

#[cfg(test)]
mod tests {
    use rtemis_r8_lang::{StatementKind, parse, statements};

    use super::*;
    use crate::Transcript;

    const FILES: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files");

    /// A session that ran a script of the folder of the test files, which declares `align()`.
    fn declared() -> Session {
        let mut session = Session::new();
        session.set_script(&Path::new(FILES).join("align.r8"));
        let text = "workflow align(reads: Array<File>, report: File(format = \"csv\") = \
                    File(\"labs.csv\"), n: integer(min = 1) = 4, cutoff: double = 0.5, \
                    index: optional(File) = nothing) -> File {\n\
                    program(\"a\", [reads, report, n, cutoff], stdout = output_file(\"a\"))\n}";
        let ran = session.run(text, &mut Transcript::default());
        ran.unwrap_or_else(|f| panic!("{}", f.error.headline));
        session
    }

    /// The arguments of the call `text` with the messages, or the part at fault and the
    /// headline. `<files>` stands for the folder of the test files.
    fn given(text: &str) -> Result<(Vec<Cell>, String), (String, String)> {
        let session = declared();
        let text = &text.replace("<files>", &crate::tests::path_text(FILES));
        let script = parse(text).expect("script");
        let s = &script.statements()[0];
        let StatementKind::Value(v) = s.kind() else {
            panic!("{text}")
        };
        let ValueKind::Call(c) = v.kind() else {
            panic!("{text}")
        };
        let mut sink = Transcript::default();
        let mut run = Run::new(text, s.span(), &mut sink);
        let w = session.workflow("align").expect("workflow");
        let cells = session.workflow_arguments(w, c, None, &mut run);
        match cells {
            Ok(cells) => Ok((cells, sink.text())),
            Err(refused) => {
                let failure = refused.failure(text);
                let at = failure.at.start as usize..failure.at.end as usize;
                Err((text[at].to_string(), failure.error.headline))
            }
        }
    }

    fn basename(x: &Cell) -> &str {
        match x {
            Cell::File(x) => &x.contents().basename,
            x => panic!("{x:?}"),
        }
    }

    #[test]
    fn an_argument_has_the_type_of_its_parameter() {
        let call = "align([File(\"<files>/low.csv\"), File(\"<files>/codes.csv\")], cutoff = 2)";
        let (cells, said) = given(call).unwrap_or_else(|e| panic!("{e:?}"));
        let [
            Cell::List(reads),
            report,
            Cell::Integer(4),
            Cell::Double(cutoff),
            Cell::Absent,
        ] = &cells[..]
        else {
            panic!("{cells:?}")
        };
        let names: Vec<_> = reads.items().iter().map(basename).collect();
        assert_eq!(names, ["low.csv", "codes.csv"]);
        assert_eq!((basename(report), *cutoff), ("labs.csv", 2.0));
        assert_eq!(said, "");
        let none =
            given("align([], n = nothing, index = File(\"<files>/low.csv\"))").expect("arguments");
        assert_eq!(basename(&none.0[4]), "low.csv");
        assert!(matches!(none.0[2], Cell::Integer(4)));
        let left_out = given("align([], index = nothing)").expect("arguments");
        assert!(matches!(left_out.0[4], Cell::Absent));
        let refused = given("align([], index = missing)").expect_err("refused");
        assert_eq!(refused.1, "`index` must be a file.");
    }

    /// A whole double given for an integer is stored as one, with a message.
    #[test]
    fn a_change_of_storage_is_told() {
        let (cells, said) = given("align([], n = 2.0)").expect("arguments");
        assert!(matches!(cells[2], Cell::Integer(2)), "{cells:?}");
        assert!(said.contains("align()") && said.contains("`n`"), "{said}");
    }

    #[test]
    fn a_refusal_stands_at_its_argument() {
        for (call, at, says) in [
            ("align()", "align", "reads"),
            ("align([], n = 0)", "0", "`n`"),
            ("align([], n = \"a\")", "\"a\"", "`n`"),
            ("align([], m = 1)", "m = 1", "`m`"),
            ("align([], report = \"a.csv\")", "\"a.csv\"", "`report`"),
            ("align(3)", "3", "an array of files, not an integer"),
            (
                "align(File(\"<files>/low.csv\"))",
                "File(\"<files>/low.csv\")",
                "not a file",
            ),
            ("align([], report = 3)", "3", "not an integer"),
            (
                "align([], report = missing)",
                "missing",
                "`report` must be a file",
            ),
            ("align([], report = align)", "align", "a workflow"),
            ("align([\"a.fq\"])", "\"a.fq\"", "`reads` must be a file"),
            (
                "align([], report = File(\"<files>/factors.parquet\"))",
                "File(\"<files>/factors.parquet\")",
                "`report`",
            ),
        ] {
            let (found, headline) = given(call).expect_err(call);
            let at = at.replace("<files>", &crate::tests::path_text(FILES));
            assert_eq!(found, at, "{call}: {headline}");
            assert!(headline.contains(says), "{call}: {headline}");
        }
    }

    /// The default of a file is read from the folder of the script, whatever the working
    /// folder is.
    #[test]
    fn a_default_without_its_file_is_refused_with_what_to_do() {
        let mut session = declared();
        session.set_script(Path::new("/nowhere/align.r8"));
        let text = "workflow plot(script: File = File(\"plot.R\")) -> File {\n\
                    program(\"a\", [script], stdout = output_file(\"a\"))\n}\nplot()";
        let failure = session.run(text, &mut Transcript::default());
        let error = failure.expect_err("no file").error;
        assert!(error.headline.contains("plot.R"), "{}", error.headline);
        let says = format!("{:?}", error.suggestions);
        assert!(says.contains("the default file of `script`"), "{says}");
    }

    /// A text that is followed starts and reads nothing, and refuses a wrong argument.
    #[test]
    fn a_followed_call_checks_what_it_knows() {
        let mut session = Session::following();
        let text = "workflow sorted(reads: File, n: integer = 1) -> File {\n\
                    program(\"a\", [reads, n], stdout = output_file(\"a\"))\n}\n\
                    x = sorted(File(\"nothing.fq\"))\n\
                    y = File(\"nothing.fq\") |> sorted(n = \"a\")";
        let found = statements(text);
        let codes = found.iter().map(|s| session.follow(s, text).failure);
        let codes: Vec<_> = codes.map(|f| f.map(|f| f.at)).collect();
        assert!(matches!(codes[..], [None, None, Some(_)]), "{codes:?}");
        assert!(matches!(session.get("x"), Some(Value::Unknown)));
    }

    #[test]
    fn a_call_completes_and_has_its_help() {
        let session = declared();
        let at = |text: &str| -> Vec<String> {
            let found = session.completions(text, text.len());
            found.into_iter().map(|c| c.text).collect()
        };
        assert_eq!(at("al"), ["align(", "all("]);
        assert_eq!(at("align([], re"), ["report = "]);
        assert_eq!(at("align(["), ["File("]);
        assert_eq!(at("align([], report = F"), ["File("]);
        let call = session.call_help("align([], n = ", 14).expect("help");
        assert_eq!(
            (call.active, &*call.about),
            (Some(2), super::super::WORKFLOW)
        );
        assert_eq!(call.arguments[2].1, "`integer(min = 1)`, default `4`.");
        let help = session.help("align").expect("help").to_string();
        assert!(
            help.starts_with("align(reads, report = File(\"labs.csv\")"),
            "{help}"
        );
    }
}
