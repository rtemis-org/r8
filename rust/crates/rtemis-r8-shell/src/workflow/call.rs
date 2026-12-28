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
use rtemis_r8::value::{Cell, Refused, Within};
use rtemis_r8_lang::{Call, SourceSpan, Value as Written, ValueKind};

use super::DeclaredWorkflow;
use crate::call::{Source, matched, takes_doubles, to_doubles};
use crate::file_values::{DIRECTORY, FILE};
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Run, SYNTAX, Session};
use crate::value::{Value, literal};

/// A parameter at the call of `workflow`: its name, its type, and the place of its argument.
#[derive(Clone, Copy)]
struct Place<'p> {
    workflow: &'p str,
    name: &'p str,
    ty: &'p FieldType,
    at: SourceSpan,
}

/// What a type takes at one value: that of an `optional()`, without the option.
fn required(ty: &FieldType) -> &FieldType {
    match ty {
        FieldType::Option { inner } => inner,
        ty => ty,
    }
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
        self.workflow_arguments(w, c, piped, run)?;
        Err(refuse::workflow_call(c.name().name(), c.span()))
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
                workflow: name,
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

    /// The argument `v` of the text.
    fn written_cell(
        &self,
        v: &Written,
        of: Place<'_>,
        run: &mut Run<'_>,
        told: &mut Conversions,
    ) -> Result<Cell, Refusal> {
        let value = self.any_value(v, run)?;
        self.cell(&value, of, told)
    }

    /// The value `x` as an argument.
    fn cell(&self, x: &Value, of: Place<'_>, told: &mut Conversions) -> Result<Cell, Refusal> {
        let not_of_type = |found| {
            let ty = notation(of.ty, SYNTAX);
            refuse::not_of_type(of.name, of.at, &ty, found)
        };
        let takes_list = matches!(required(of.ty), FieldType::Vec { .. });
        let one = |found| refuse::hinted(not_of_type(found), refuse::IN_BRACKETS);
        let held = match x {
            Value::Unknown => return Err(Refusal::NotKnown),
            Value::File(_) if takes_list => return Err(one("a file")),
            Value::Directory(_) if takes_list => return Err(one("a directory")),
            Value::File(x) => Cell::File(Arc::clone(x)),
            Value::Directory(x) => Cell::Directory(Arc::clone(x)),
            Value::Table(x) => Cell::Table(Arc::new(x.clone())),
            x => {
                let Some(mut l) = x.constant().and_then(|l| literal(&l)) else {
                    return Err(not_of_type(x.printed_kind().unwrap_or("a rule")));
                };
                // A number written without a point is a double where the parameter takes one.
                if takes_doubles(of.ty) {
                    to_doubles(&mut l);
                }
                if takes_list && !matches!(l, Literal::List(_) | Literal::Null) {
                    return Err(one(l.kind()));
                }
                let is_none = l == Literal::Null && matches!(of.ty, FieldType::Option { .. });
                if !is_none && let Some(call) = file_call(required(of.ty), &l) {
                    let found = match &l {
                        Literal::Null => "a missing value",
                        l => l.kind(),
                    };
                    return Err(match call {
                        Some(call) => refuse::hinted(not_of_type(found), refuse::write(&call)),
                        None => not_of_type(found),
                    });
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
        let subject = Subject::given_values(Named::Function(of.workflow.to_string()));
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

/// For the type `ty` of a file or a directory, which no literal is: the call that gives the
/// file of the path `l`, where `l` is a string.
fn file_call(ty: &FieldType, l: &Literal) -> Option<Option<String>> {
    let function = match ty {
        FieldType::File { .. } => FILE,
        FieldType::Directory { .. } => DIRECTORY,
        _ => return None,
    };
    Some(match l {
        Literal::Character(path) => Some([function, "(", &SYNTAX.string(path), ")"].concat()),
        _ => None,
    })
}

/// The folder from which the statements of the file at `script` read the files of defaults;
/// the working folder for a text without a file.
pub(crate) fn folder_of(script: Option<&Path>) -> Arc<Path> {
    let folder = script.and_then(Path::parent);
    let folder = std::path::absolute(folder.unwrap_or(Path::new("."))).unwrap_or_default();
    folder.into()
}
