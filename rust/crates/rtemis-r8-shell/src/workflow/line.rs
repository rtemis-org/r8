//! `format_shell()`: the call of `program()` as one line of the system shell. Nothing starts.
//!
//! The core checks the call as the one step of a workflow whose parameters are the names of
//! the session in it, so that a workflow takes the call as it stands.

use rtemis_r8::ir::build::{ArgSpec, Body, Line, ParamSpec, ParamValue, TypeSpec};
#[cfg(feature = "program")]
use rtemis_r8::ir::{Action, Logic, StepValue};
use rtemis_r8::ir::{CharacterType, DoubleType, FieldType, IntegerType};
use rtemis_r8::name::Name;
use rtemis_r8::value::Cell;
use rtemis_r8_lang::{Call, SourceSpan, Value as Written, ValueKind};
use rtemis_r8_parser::{ParsedExpr, ParsedExprKind};

use super::{Held, Part, Walk, held_workflow, specification};
use crate::call::{Source, matched};
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Run, Session};
use crate::value::{Value, literal};

/// The name of the function.
pub(crate) const FORMAT_SHELL: &str = "format_shell";

/// Whether `v` is a call of `program()`, or a pipeline of such calls, which a file can begin.
fn is_program(v: &Written) -> bool {
    let is = |c: &Call| c.namespace().is_none() && c.name().name() == "program";
    match v.kind() {
        ValueKind::Call(c) => is(c),
        ValueKind::Pipeline { calls, .. } => calls.iter().all(is),
        _ => false,
    }
}

impl Session {
    /// The value of the call `c` of `format_shell()`, a string.
    pub(crate) fn format_shell(
        &self,
        c: &Call,
        piped: Option<(Value, SourceSpan)>,
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        let (params, ..) = self.declaration(FORMAT_SHELL).expect("a declaration");
        let given = matched(c, piped, params, None, "R8::format_shell", run.text)?.remove(0);
        let call = match given {
            Some((Source::Written(v), _)) if is_program(v) => v,
            Some((_, at)) => return Err(refuse::not_a_program(at)),
            None => return Err(refuse::not_a_program(c.name().span())),
        };
        let text = &run.text[call.span().start as usize..call.span().end as usize];
        let mut written = Vec::new();
        names_in(call, &mut written);
        let mut names: Vec<Name> = Vec::new();
        let mut values = Vec::new();
        for (written, at) in written {
            let unknown = || refuse::unknown_name(&written, at, false, self);
            let value = self.get(&written).ok_or_else(unknown)?;
            let name = Name::new(&written).map_err(|_| unknown())?;
            if !names.contains(&name) {
                values.push(parameter_of(value, &written, at)?);
                run.reads.push(written.as_str().into());
                names.push(name);
            }
        }
        let own: Vec<String> = names.iter().map(|n| n.to_string()).collect();
        let held = Held::default();
        let walk = Walk {
            text: run.text,
            session: self,
            held: &held,
            own: &own,
            line: 1,
            step: None,
        };
        let line = Line {
            name: Some("result".into()),
            form: walk.value(call)?,
            text: text.to_string(),
        };
        let param = |(name, (ty, _)): (&String, &(FieldType, Cell))| ParamSpec::Named {
            name: name.clone(),
            value: ParamValue::Arg(Box::new(ArgSpec {
                others: Vec::new(),
                ty: Some(TypeSpec::Type(ty.clone())),
                default: None,
                description: None,
                columns_of: None,
            })),
        };
        let params: Vec<_> = own.iter().zip(&values).map(param).collect();
        let spec = specification(FORMAT_SHELL, &params, Body::new(vec![line]), None);
        let place = |path: &str| match path.strip_prefix("/steps/0/value/") {
            Some(path) => Part::of(call).at(&path.split('/').collect::<Vec<_>>()),
            None => call.span(),
        };
        let (_, workflow) = held_workflow(spec, self, call.span(), &place)?;
        #[cfg(feature = "program")]
        {
            let StepValue::Always(Action::Program(step)) = &workflow.def().steps[0].value else {
                unreachable!("a step of programs");
            };
            let cells = values.into_iter().map(|(_, cell)| cell);
            let line = rtemis_r8_run::format_step(step, names.into_iter().zip(cells));
            // Each parameter of the step has a value.
            Ok(Value::Constant(Logic::String(
                line.expect("a value").into(),
            )))
        }
        #[cfg(not(feature = "program"))]
        {
            let _ = workflow;
            Err(refuse::no_shell(c.name().span()))
        }
    }
}

/// Adds each name that a value of `v` reads, with its place, to `out`.
fn names_in(v: &Written, out: &mut Vec<(String, SourceSpan)>) {
    fn of(e: &ParsedExpr, out: &mut Vec<(String, SourceSpan)>) {
        match e.kind() {
            ParsedExprKind::Path(names) => {
                let names: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
                out.push((names.join("."), e.span()));
            }
            ParsedExprKind::Array(items) => items.iter().for_each(|e| of(e, out)),
            _ => {}
        }
    }
    let calls = match v.kind() {
        ValueKind::Expression(e) => return of(e, out),
        ValueKind::List(items) => return items.iter().for_each(|v| names_in(v, out)),
        ValueKind::Record(entries) => {
            return entries.iter().for_each(|e| names_in(e.value(), out));
        }
        ValueKind::Call(c) => std::slice::from_ref(c),
        ValueKind::Pipeline { input, calls, .. } => {
            names_in(input, out);
            calls
        }
        _ => return,
    };
    let arguments = calls.iter().flat_map(Call::arguments);
    arguments.for_each(|a| names_in(a.value(), out));
}

/// `(value, its name, place) -> (type, value)` as a parameter of the workflow.
fn parameter_of(value: &Value, name: &str, at: SourceSpan) -> Result<(FieldType, Cell), Refusal> {
    use rtemis_r8::ir::Literal as L;
    Ok(match value {
        Value::Unknown => return Err(Refusal::NotKnown),
        Value::File(x) => {
            let ty = FieldType::File {
                format: None,
                secondary_files: Box::default(),
            };
            (ty, Cell::File(x.clone()))
        }
        Value::Directory(x) => {
            let ty = FieldType::Directory {
                must_contain: Box::default(),
            };
            (ty, Cell::Directory(x.clone()))
        }
        x => match x.constant().and_then(|l| literal(&l)) {
            Some(L::Character(x)) => (
                FieldType::Character(CharacterType::default()),
                Cell::Text(x.to_string().into()),
            ),
            Some(L::Integer(x)) => (FieldType::Integer(IntegerType::default()), Cell::Integer(x)),
            Some(L::Double(x)) => (
                FieldType::Double(DoubleType::default()),
                Cell::Double(x.get()),
            ),
            of => {
                let found = match (value, of) {
                    (Value::Table(_), _) => "a table",
                    (Value::Workflow(_), _) => "a workflow",
                    (x, _) if x.is_sensitive() => "a sensitive value",
                    (_, Some(L::List(_))) => "an array",
                    (_, Some(L::Logical(_))) => "`true` or `false`",
                    _ => "a value of another type",
                };
                return Err(refuse::no_word(name, found, at));
            }
        },
    })
}
