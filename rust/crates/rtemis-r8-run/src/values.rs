//! The values that the steps of a workflow read, as a run learns them.

use std::collections::HashSet;
use std::sync::Arc;

use rtemis_r8::access::Access;
use rtemis_r8::command_line::{ShellCommand, shell_line};
use rtemis_r8::file_value::{OwnedDirectory, OwnedFile};
use rtemis_r8::identity::Digest;
use rtemis_r8::ir::build::with_missing;
use rtemis_r8::ir::{
    Action, Branch, FieldDef, FieldPath, FieldType, Logic, ProgramArgument, ProgramResult,
    ProgramStep, StepValue,
};
use rtemis_r8::name::Name;
use rtemis_r8::problem::number_text;
use rtemis_r8::rules::{self, Computed, ComputedError, EvalError, Scalar, Shown, TypeLookup};
use rtemis_r8::table::owned::{NamedViews, OwnedView};
use rtemis_r8::value::Cell;

use crate::calls::action_reads;
use crate::inputs::Input;

/// The value of a parameter or of a step.
#[derive(Debug, Clone)]
pub(crate) enum Given {
    /// One value.
    One(Cell),
    /// The results of a step by their names.
    Several(Vec<(Name, Cell)>),
    /// No value: an `if` left the step out.
    Absent,
    /// The value of a step that has not run.
    Later,
}

/// A value, with what its declaration states of it.
#[derive(Debug, Clone)]
pub(crate) struct Held {
    pub given: Given,
    /// Its type; `None` for the results by name.
    pub ty: Option<FieldType>,
    /// Whether it is that of a `sensitive` field.
    pub sensitive: bool,
    /// The key of the step that makes it, for the table of a step that has one: also before the
    /// step is computed, and for a sensitive table, since the key reads no cell.
    pub origin: Option<Digest>,
}

/// Why a condition does not decide.
#[derive(Debug)]
#[non_exhaustive]
pub enum ConditionFault {
    /// It has no value.
    Computed(ComputedError),
    /// It is missing.
    Missing,
    /// Its value is of another type than a logical: the kind in words, such as `a number`.
    NotLogical(String),
}

/// The values of the parameters and of the steps so far, by name.
#[derive(Debug, Default)]
pub(crate) struct Values(Vec<(Name, Held)>);

/// What the programs of a step get.
#[derive(Debug)]
pub(crate) struct StepCall<'a> {
    /// The file that the first program reads as its standard input.
    pub stdin: Option<Arc<OwnedFile>>,
    /// The programs, in the order of the pipe.
    pub commands: Vec<CommandCall<'a>>,
    /// The files and the directories that the arguments name, in order.
    pub inputs: Vec<InputValue>,
    /// What each of `inputs` was read by: a parameter, a step, or a field of one.
    pub sources: Vec<FieldPath>,
    /// Whether it holds the value of a `sensitive` field.
    pub sensitive: bool,
}

/// What one program of a step gets.
#[derive(Debug)]
pub(crate) struct CommandCall<'a> {
    pub arguments: Vec<ArgumentValue>,
    /// The variables that the call sets, each with whether its value is sensitive.
    pub env: Vec<(&'a str, String, bool)>,
}

/// An argument of a program.
#[derive(Debug)]
pub(crate) enum ArgumentValue {
    /// A text, and whether it is sensitive.
    Text(String, bool),
    /// The input at this position, which the program reads by its place.
    Input(usize),
}

/// A file or a directory that an argument names.
#[derive(Debug, Clone)]
pub(crate) enum InputValue {
    File(Arc<OwnedFile>),
    Directory(Arc<OwnedDirectory>),
}

impl InputValue {
    pub fn as_input(&self) -> Input<'_> {
        match self {
            InputValue::File(x) => Input::File(x),
            InputValue::Directory(x) => Input::Directory(x),
        }
    }

    /// The digest of the contents.
    pub fn digest(&self) -> Digest {
        match self {
            InputValue::File(x) => x.contents().digest,
            InputValue::Directory(x) => x.digest(),
        }
    }

    /// The files and the directories that `x` holds: itself, or the items of a list.
    pub fn of(x: &Cell) -> Vec<InputValue> {
        match x {
            Cell::File(x) => vec![InputValue::File(x.clone())],
            Cell::Directory(x) => vec![InputValue::Directory(x.clone())],
            Cell::List(x) => x.items().iter().flat_map(InputValue::of).collect(),
            _ => Vec::new(),
        }
    }
}

impl Held {
    /// The value of a step that `if` leaves out, whose type would be `ty`.
    pub fn absent(ty: Option<FieldType>) -> Held {
        Held {
            given: Given::Absent,
            ty: ty.map(|t| with_missing(t, true)),
            sensitive: false,
            origin: None,
        }
    }

    /// The table that the step of the key `origin` makes later.
    pub fn table(origin: Option<Digest>) -> Held {
        Held {
            origin,
            ..Held::undecided()
        }
    }

    /// The value of a step that gives it later, whose type its declaration does not state.
    pub fn undecided() -> Held {
        Held {
            given: Given::Later,
            ty: None,
            sensitive: false,
            origin: None,
        }
    }

    /// The value of a step that gives `result` once it has run.
    pub fn later(result: &ProgramResult) -> Held {
        Held::result(result, Given::Later)
    }

    /// `given` as the value of a step that gives `result`.
    pub fn result(result: &ProgramResult, given: Given) -> Held {
        let ty = match result {
            ProgramResult::Written(o) | ProgramResult::Printed(o) => Some(o.ty.clone()),
            ProgramResult::Several(_) => None,
        };
        Held {
            given,
            ty,
            sensitive: false,
            origin: None,
        }
    }

    /// The field, or the result, `name` of the value; one that it lacks is absent.
    fn member(&self, name: &str) -> Held {
        let (cell, ty, sensitive) = match &self.given {
            Given::One(Cell::Value(x)) => {
                let at = x.field_defs().iter().position(|f| f.name.as_str() == name);
                let Some(i) = at else {
                    return Held::absent(None);
                };
                let f = &x.field_defs()[i];
                (x.cells()[i].clone(), Some(f.ty.clone()), f.sensitive)
            }
            Given::Several(results) => {
                let found = results.iter().find(|(n, _)| n.as_str() == name);
                let Some((_, cell)) = found else {
                    return Held::absent(None);
                };
                (cell.clone(), None, false)
            }
            Given::Later => {
                return Held {
                    ty: None,
                    origin: None,
                    ..self.clone()
                };
            }
            Given::One(_) | Given::Absent => return Held::absent(None),
        };
        let given = match cell {
            Cell::Absent | Cell::Missing | Cell::Omitted => Given::Absent,
            cell => Given::One(cell),
        };
        Held {
            given,
            ty,
            sensitive: sensitive || self.sensitive,
            origin: None,
        }
    }
}

impl Values {
    pub fn add(&mut self, name: Name, held: Held) {
        self.0.push((name, held));
    }

    /// Gives the step `name` the value `held` in place of the one that it has.
    pub fn set(&mut self, name: &Name, held: Held) {
        let found = self.0.iter_mut().find(|(n, _)| n == name);
        found.expect("a step of the plan").1 = held;
    }

    /// The value of the last step.
    pub fn last(&self) -> Option<&Given> {
        self.0.last().map(|(_, held)| &held.given)
    }

    /// `(value of a step, declarations) -> names`: the parameters and the steps that `value`
    /// reads before it has its value: those of the programs that it starts, and the step whose
    /// value it takes. A function reads its own once it is called.
    pub fn reads_now(&self, value: &StepValue, lookup: &dyn TypeLookup) -> HashSet<String> {
        match self.side(value, lookup) {
            Ok(Side::Earlier(path)) => HashSet::from([path.first().to_string()]),
            Ok(Side::Action(action @ Action::Program(_))) => action_reads(action),
            _ => HashSet::new(),
        }
    }

    /// `path -> value`: the value of a parameter, of a step before, or of a field of one.
    pub fn read(&self, path: &FieldPath) -> Held {
        let found = self.0.iter().find(|(n, _)| n.as_str() == path.first());
        let Some((_, held)) = found else {
            return Held::absent(None);
        };
        let fields = path.names()[1..].iter();
        fields.fold(held.clone(), |held, name| held.member(name))
    }

    /// `(condition, declarations) -> logical`: whether the condition holds; `None` where it
    /// reads a step that has not run.
    fn decide(
        &self,
        condition: &Logic,
        lookup: &dyn TypeLookup,
    ) -> Result<Option<bool>, ConditionFault> {
        let reads = rules::reads(condition);
        let read = |n: &Name| reads.iter().any(|r| r == n.as_str());
        let read: Vec<_> = self.0.iter().filter(|(n, _)| read(n)).collect();
        if read.iter().any(|(_, x)| matches!(x.given, Given::Later)) {
            return Ok(None);
        }
        let mut views = Vec::new();
        let mut fields = Vec::new();
        for (name, held) in read {
            let Some(ty) = &held.ty else { continue };
            fields.push(FieldDef {
                sensitive: held.sensitive,
                ..FieldDef::new(name.clone(), ty.clone())
            });
            if let Given::One(cell) = &held.given {
                views.push((name.as_str(), OwnedView::of(cell)));
            }
        }
        let own = Name::new("condition").expect("a name");
        let own = FieldDef::new(own, FieldType::Logical);
        let views = NamedViews(views);
        let views = OwnedView::of_names(&views);
        let x = rules::evaluate_computed_access(condition, &fields, lookup, &own, views);
        match x {
            Ok(Some(Computed::Scalar(Scalar::Bool(x)))) => Ok(Some(x)),
            Ok(Some(Computed::Value(x))) if !x.is_absent() => {
                Ok(Some(x.logical().map_err(|_| ConditionFault::Missing)?))
            }
            Ok(None | Some(Computed::Value(_) | Computed::Scalar(Scalar::Null))) => {
                Err(ConditionFault::Missing)
            }
            Ok(Some(Computed::Scalar(x))) => Err(ConditionFault::NotLogical(x.kind())),
            Err(ComputedError::Eval(e)) => Err(match *e {
                EvalError::Computed {
                    found: Shown::Kind(kind),
                    ..
                } => ConditionFault::NotLogical(kind),
                e => ConditionFault::Computed(Box::new(e).into()),
            }),
            Err(e) => Err(ConditionFault::Computed(e)),
        }
    }

    /// `(value of a step, declarations) -> side`: what gives the step its value in this run.
    pub fn side<'s>(
        &self,
        value: &'s StepValue,
        lookup: &dyn TypeLookup,
    ) -> Result<Side<'s>, ConditionFault> {
        let (condition, then, otherwise) = match value {
            StepValue::Always(action) => return Ok(Side::Action(action)),
            StepValue::If {
                condition,
                then,
                otherwise,
            } => (condition, then, otherwise),
        };
        Ok(match self.decide(condition, lookup)? {
            None => Side::Undecided(std::iter::once(then).chain(otherwise).collect()),
            Some(true) => Side::of(then),
            Some(false) => match otherwise {
                Some(branch) => Side::of(branch),
                None => Side::Absent(self.type_of(then)),
            },
        })
    }

    /// The type of what a branch gives.
    fn type_of(&self, branch: &Branch) -> Option<FieldType> {
        match branch {
            Branch::Action(Action::Program(p)) => Held::later(&p.result).ty,
            Branch::Action(_) => None,
            Branch::Earlier(path) => self.read(path).ty,
        }
    }

    /// `step -> what its programs get`; `None` where a step that it reads has not run. The
    /// refusal is the path of a value that is absent.
    pub fn call<'s>(&self, step: &'s ProgramStep) -> Result<Option<StepCall<'s>>, FieldPath> {
        let sources = step.sources();
        let mut is_later = false;
        for (.., path) in &sources {
            match self.read(path).given {
                Given::Later => is_later = true,
                Given::One(_) => {}
                Given::Absent | Given::Several(_) => return Err((*path).clone()),
            }
        }
        if is_later {
            return Ok(None);
        }
        let mut call = StepCall {
            stdin: None,
            commands: Vec::with_capacity(step.commands.len()),
            inputs: Vec::new(),
            sources: Vec::new(),
            sensitive: false,
        };
        if let Some(path) = &step.stdin {
            let held = self.read(path);
            call.sensitive |= held.sensitive;
            let Given::One(Cell::File(x)) = held.given else {
                return Err(path.clone());
            };
            call.stdin = Some(x);
        }
        for command in &step.commands {
            let mut arguments = Vec::with_capacity(command.args.len());
            for argument in &command.args {
                arguments.extend(self.argument(argument, &mut call)?);
            }
            let mut env = Vec::with_capacity(command.env.len());
            for (name, value) in &command.env {
                let (text, sensitive) = self.text(value)?;
                call.sensitive |= sensitive;
                env.push((&**name, text, sensitive));
            }
            call.commands.push(CommandCall { arguments, env });
        }
        Ok(Some(call))
    }

    /// The arguments that `x` gives, one for each file of a list; their files join the inputs
    /// of `call`.
    fn argument(
        &self,
        x: &ProgramArgument,
        call: &mut StepCall<'_>,
    ) -> Result<Vec<ArgumentValue>, FieldPath> {
        if let ProgramArgument::Source(path) = x {
            let held = self.read(path);
            if let Given::One(cell @ (Cell::File(_) | Cell::Directory(_) | Cell::List(_))) =
                &held.given
            {
                call.sensitive |= held.sensitive;
                let first = call.inputs.len();
                call.inputs.extend(InputValue::of(cell));
                let places = first..call.inputs.len();
                call.sources.resize(places.end, path.clone());
                return Ok(places.map(ArgumentValue::Input).collect());
            }
        }
        let (text, sensitive) = self.text(x)?;
        call.sensitive |= sensitive;
        Ok(vec![ArgumentValue::Text(text, sensitive)])
    }

    /// The text of a text or of a number, and whether it is sensitive.
    fn text(&self, x: &ProgramArgument) -> Result<(String, bool), FieldPath> {
        let path = match x {
            ProgramArgument::Text(text) => return Ok((text.to_string(), false)),
            ProgramArgument::Source(path) => path,
        };
        let held = self.read(path);
        let text = match held.given {
            Given::One(Cell::Text(x)) => x.to_string(),
            Given::One(Cell::Integer(x)) => x.to_string(),
            Given::One(Cell::Double(x)) => number_text(x),
            _ => return Err(path.clone()),
        };
        Ok((text, held.sensitive))
    }
}

/// `(step, values by name) -> line`: the programs of `step` as one line of the system shell
/// ([`shell_line()`]), with each argument as a run gives it and a file by its whole path. The
/// name of a file that a program writes itself stands among its arguments, and a variable that
/// it is handed comes from the shell. The refusal is the path of a value that is absent.
pub fn format_step(
    step: &ProgramStep,
    values: impl IntoIterator<Item = (Name, Cell)>,
) -> Result<String, FieldPath> {
    let mut held = Values::default();
    for (name, cell) in values {
        let given = Given::One(cell);
        held.add(
            name,
            Held {
                given,
                ty: None,
                sensitive: false,
                origin: None,
            },
        );
    }
    let call = held.call(step)?.expect("each value is given");
    let whole = |i: usize| match &call.inputs[i] {
        InputValue::File(x) => path_text(x),
        InputValue::Directory(x) => x.path().unwrap_or(x.basename()).to_string(),
    };
    Ok(call_line(step, &call, whole).0)
}

fn path_text(x: &OwnedFile) -> String {
    x.path().unwrap_or(&x.contents().basename).to_string()
}

/// `(step, call, place) -> (line, whether a value is withheld)`: the programs of `step` as one
/// line of the system shell, where `place` gives the path by which they read an input. A
/// sensitive value is withheld.
pub(crate) fn call_line(
    step: &ProgramStep,
    call: &StepCall<'_>,
    place: impl Fn(usize) -> String,
) -> (String, bool) {
    let given = |text: &String, is_sensitive: bool| (!is_sensitive).then(|| text.clone());
    let text = |x: &ArgumentValue| match x {
        ArgumentValue::Text(text, is_sensitive) => given(text, *is_sensitive),
        ArgumentValue::Input(i) => Some(place(*i)),
    };
    let programs: Vec<_> = (step.commands.iter().zip(&call.commands))
        .map(|(command, own)| ShellCommand {
            program: &command.program,
            arguments: own.arguments.iter().map(text).collect(),
            env: (own.env.iter())
                .map(|(n, x, is_sensitive)| (*n, given(x, *is_sensitive)))
                .collect(),
        })
        .collect();
    let is_withheld = |p: &ShellCommand<'_>| {
        p.arguments.iter().any(Option::is_none) || p.env.iter().any(|(_, x)| x.is_none())
    };
    let is_withheld = programs.iter().any(is_withheld);
    let stdin = call.stdin.as_deref().map(path_text);
    let stdout = match &step.result {
        ProgramResult::Printed(o) => Some(&*o.name),
        _ => None,
    };
    (shell_line(&programs, stdin.as_deref(), stdout), is_withheld)
}

/// What gives a step its value in a run.
#[derive(Debug)]
pub(crate) enum Side<'a> {
    /// An action.
    Action(&'a Action),
    /// The value of an earlier step or of a field of one.
    Earlier(&'a FieldPath),
    /// Nothing; the step's type where it has a value.
    Absent(Option<FieldType>),
    /// One of these, by a condition that reads a step that has not run.
    Undecided(Vec<&'a Branch>),
}

impl<'a> Side<'a> {
    fn of(branch: &'a Branch) -> Side<'a> {
        match branch {
            Branch::Action(action) => Side::Action(action),
            Branch::Earlier(path) => Side::Earlier(path),
        }
    }
}

#[cfg(test)]
mod tests;
