//! The record of a workflow run: R8's own types `WorkflowRun`, `StepRecord`, and those
//! that they name, each declared beside the struct of Rust that holds its values.
//!
//! [`Recorded::value()`] gives the value of a record, which every host reads, prints,
//! and writes, and [`Recorded::of()`] reads it back. A record reads whole or is
//! refused: one that another build of R8 wrote, whose types have other members, is refused
//! with the type and the member.

use std::path::Path;
use std::sync::Arc;

use super::{Cell, OwnedDirectory, OwnedFile, OwnedList, OwnedMap, OwnedValue, Refused};
use crate::compiled::Snapshot;
use crate::diagnostic::workflow_step::StepEnd;
use crate::file::flush_entry;
use crate::ir::build::{
    DoubleSpec, character, directory, double, file, index_map, integer, named_type, posixct, vec,
    with_missing,
};
use crate::ir::{
    EnumDef, FieldDef, FieldType, Literal, StructDef, TypeDef, VariantDef, VariantKind,
};
use crate::name::{Name, QualifiedName};
use crate::problem::{Syntax, and_list};
use crate::r8d;
use crate::table::owned::{Error, OwnedColumn, OwnedView};
use crate::validate::Options;

/// Why a record does not read: the innermost type and the member of it at fault.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct UnreadRecord {
    /// The type, such as `StepRecord`.
    pub ty: &'static str,
    /// The member, or the variant of an enum; empty where the value itself is of another
    /// type.
    pub member: String,
    /// What is wrong with it.
    pub fault: MemberFault,
}

/// What is wrong with a member of a record.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum MemberFault {
    /// Its value is of another type.
    #[default]
    Type,
    /// The type of this build has no such member or variant.
    Unknown,
    /// The record lacks it.
    Lacking,
}

/// A type of the record.
pub trait Recorded: Sized {
    /// `(record, declarations) -> value`: the value of the record. `docs` are the
    /// declarations of any registry, each of which holds R8's own types. The refusal is of
    /// a member that its type does not hold, such as a text with U+0000.
    fn value(&self, docs: &Snapshot) -> Result<OwnedValue, Refused>;

    /// `value -> record`: the record that `x` holds.
    fn of(x: &OwnedValue) -> Result<Self, UnreadRecord>;

    /// `(record, path, declarations) -> nothing`: writes the record as the `.r8d` file
    /// `path`, in place of the one there. The record is on the drive when the call returns:
    /// its data and its entry are forced to it, and a failure of either is the error. The
    /// path of each file and each directory inside the folder of `path` is relative to that
    /// folder, so that a moved or copied run finds its results.
    fn write_file(&self, path: &Path, docs: &Snapshot) -> Result<(), Refused> {
        let x = self.value(docs)?;
        let (view, name) = (OwnedView::of_value(&x), x.value_type().name());
        // A write without `overwrite` forces nothing to the drive.
        let written = r8d::write_file_beside(path, view, name, docs, true);
        written.map_err(|e| Refused::Failed(Error::not_written(e, path)))?;
        flush_entry(path).map_err(|e| not_written(path, &e))
    }
}

/// `(path, error) -> refusal`: the refusal of a record whose file `path` the system does not
/// let R8 write.
pub fn not_written(path: &Path, error: &std::io::Error) -> Refused {
    let why = r8d::R8dError::NotWritten(error.to_string());
    Refused::Failed(Error::not_written(why, path))
}

/// The type of a member.
trait Member: Sized {
    fn ty() -> FieldType;
    fn cell(&self, docs: &Snapshot) -> Result<Cell, Refused>;
    fn read(x: &Cell) -> Result<Self, UnreadRecord>;
}

fn valid<T, E: std::fmt::Debug>(x: Result<T, E>) -> T {
    x.expect("a type of R8")
}

fn text() -> FieldType {
    valid(character(None, None))
}

fn number(min: Option<f64>, integers: bool) -> FieldType {
    valid(double(DoubleSpec {
        min,
        exclusive_min: min.is_none().then_some(f64::NEG_INFINITY),
        exclusive_max: Some(f64::INFINITY),
        integers,
        ..DoubleSpec::default()
    }))
}

/// A number of seconds.
fn seconds() -> FieldType {
    number(Some(0.0), false)
}

/// A number of bytes, which passes R8's integers.
fn bytes() -> FieldType {
    number(Some(0.0), true)
}

/// `(type, pattern, cell, value)`: a member that one variant of [`Cell`] holds.
macro_rules! scalar {
    ($t:ty, $ty:expr, |$x:ident| $cell:expr, $p:pat => $read:expr) => {
        impl Member for $t {
            fn ty() -> FieldType {
                $ty
            }
            fn cell(&self, _: &Snapshot) -> Result<Cell, Refused> {
                let $x = self;
                Ok($cell)
            }
            fn read(x: &Cell) -> Result<Self, UnreadRecord> {
                match x {
                    $p => Ok($read),
                    _ => Err(UnreadRecord::default()),
                }
            }
        }
    };
}

scalar!(String, text(), |x| Cell::Text(x.as_str().into()), Cell::Text(x) => x.to_string());
scalar!(bool, FieldType::Logical, |x| Cell::Logical(*x), Cell::Logical(x) => *x);
scalar!(i32, valid(integer(None, None, None, false)), |x| Cell::integer(*x), Cell::Integer(x) => *x);
scalar!(f64, number(None, false), |x| Cell::double(*x), Cell::Double(x) => *x);
scalar!(Arc<[u8]>, FieldType::Raw, |x| Cell::Raw(x.clone()), Cell::Raw(x) => x.clone());
scalar!(Arc<OwnedFile>, valid(file(None, Vec::new())), |x| Cell::File(x.clone()), Cell::File(x) => x.clone());
scalar!(Arc<OwnedDirectory>, valid(directory(Vec::new())), |x| Cell::Directory(x.clone()), Cell::Directory(x) => x.clone());
scalar!(Moment, valid(posixct(Some("UTC"), false)), |x| Cell::datetime(x.0, Some("UTC".into())), Cell::Datetime(x) => Moment(x.micros));

/// An instant: the microseconds since 1970-01-01T00:00:00Z.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Moment(pub i64);

/// The arguments of a program, in order; `None` for one that holds the value of a
/// sensitive parameter.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Arguments(pub Vec<Option<String>>);

impl Member for Arguments {
    fn ty() -> FieldType {
        valid(vec(with_missing(text(), true), None, None, false))
    }

    fn cell(&self, _: &Snapshot) -> Result<Cell, Refused> {
        let texts = self.0.iter().map(Option::as_deref).collect();
        Ok(Cell::column(OwnedColumn::Character(texts))?)
    }

    fn read(x: &Cell) -> Result<Self, UnreadRecord> {
        let Cell::Column(x) = x else {
            return Err(UnreadRecord::default());
        };
        let OwnedColumn::Character(texts) = &**x else {
            return Err(UnreadRecord::default());
        };
        let text = |i| texts.get(i).map(|t| t.to_string());
        Ok(Arguments((0..x.len()).map(text).collect()))
    }
}

/// Names, in order.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Names(pub Vec<String>);

impl Member for Names {
    fn ty() -> FieldType {
        valid(vec(text(), None, None, false))
    }

    fn cell(&self, docs: &Snapshot) -> Result<Cell, Refused> {
        Arguments(self.0.iter().cloned().map(Some).collect()).cell(docs)
    }

    fn read(x: &Cell) -> Result<Self, UnreadRecord> {
        let names = Arguments::read(x)?.0.into_iter();
        let names = names.collect::<Option<_>>();
        names.map(Names).ok_or_else(UnreadRecord::default)
    }
}

impl<T: Member> Member for Option<T> {
    fn ty() -> FieldType {
        with_missing(T::ty(), true)
    }

    /// An absent value is omitted, so that the member takes its default, the null of its
    /// type.
    fn cell(&self, docs: &Snapshot) -> Result<Cell, Refused> {
        self.as_ref().map_or(Ok(Cell::Omitted), |x| x.cell(docs))
    }

    fn read(x: &Cell) -> Result<Self, UnreadRecord> {
        match x {
            Cell::Absent | Cell::Missing => Ok(None),
            x => T::read(x).map(Some),
        }
    }
}

fn list<'a, T: Member + 'a>(
    items: impl Iterator<Item = &'a T>,
    docs: &Snapshot,
) -> Result<Cell, Refused> {
    let cells = items.map(|x| x.cell(docs)).collect::<Result<_, _>>()?;
    Ok(Cell::List(Arc::new(OwnedList::new(cells)?)))
}

impl<T: Member> Member for Vec<T> {
    fn ty() -> FieldType {
        valid(vec(T::ty(), None, None, false))
    }

    fn cell(&self, docs: &Snapshot) -> Result<Cell, Refused> {
        list(self.iter(), docs)
    }

    fn read(x: &Cell) -> Result<Self, UnreadRecord> {
        match x {
            Cell::List(x) => x.items().iter().map(T::read).collect(),
            _ => Err(UnreadRecord::default()),
        }
    }
}

/// Values by name, in order.
#[derive(Debug, Clone, PartialEq)]
pub struct ByName<T>(pub Vec<(String, T)>);

impl<T> Default for ByName<T> {
    fn default() -> Self {
        ByName(Vec::new())
    }
}

impl<T: Member> Member for ByName<T> {
    fn ty() -> FieldType {
        valid(index_map(T::ty(), None))
    }

    fn cell(&self, docs: &Snapshot) -> Result<Cell, Refused> {
        let names = self.0.iter().map(|(n, _)| n.as_str().into()).collect();
        let values = list(self.0.iter().map(|(_, x)| x), docs)?;
        Ok(Cell::Map(Arc::new(OwnedMap::new(names, values)?)))
    }

    fn read(x: &Cell) -> Result<Self, UnreadRecord> {
        let Cell::Map(x) = x else {
            return Err(UnreadRecord::default());
        };
        let values = Vec::<T>::read(x.values())?;
        let names = x.names().iter().map(|n| n.to_string());
        Ok(ByName(names.zip(values).collect()))
    }
}

/// The text of the lines of a doc comment.
fn description(lines: &[&str]) -> String {
    let lines: Vec<&str> = lines.iter().map(|l| l.trim()).collect();
    lines.join(" ")
}

fn named(name: &str) -> Name {
    valid(Name::new(name))
}

/// The declaration of a member; one of an option has the null of its type as its default.
fn member(name: &str, lines: &[&str], ty: FieldType) -> FieldDef {
    let optional = matches!(ty, FieldType::Option { .. });
    FieldDef {
        description: description(lines).into(),
        default: optional.then(|| Box::new(Literal::Null)),
        ..FieldDef::new(named(name), ty)
    }
}

/// The value of R8's own type `name` that holds `cells`.
fn construct(
    name: &str,
    variant: usize,
    cells: Vec<Cell>,
    docs: &Snapshot,
) -> Result<OwnedValue, Refused> {
    let ty = docs.value_type(&own(name)).expect("one of R8's own types");
    let made = OwnedValue::construct(&ty, variant, cells, docs, Options::default());
    made.map(|(x, _)| x)
}

fn own(name: &str) -> QualifiedName {
    valid(QualifiedName::parse(&format!("R8::{name}")))
}

/// Refuses a value of another type than `ty`, and one that has a member other than `members`.
fn check(x: &OwnedValue, ty: &'static str, members: &[&str]) -> Result<(), UnreadRecord> {
    if *x.value_type().name() != own(ty) {
        return Err(UnreadRecord {
            ty,
            ..UnreadRecord::default()
        });
    }
    let mut names = x.field_defs().iter().map(|f| f.name.as_str());
    match names.find(|n| !members.contains(n)) {
        Some(name) => Err(fault(ty, name, MemberFault::Unknown)),
        None => Ok(()),
    }
}

fn fault(ty: &'static str, member: &str, fault: MemberFault) -> UnreadRecord {
    let member = member.to_string();
    UnreadRecord { ty, member, fault }
}

/// The member `name` of a value of the type `ty`.
fn read<T: Member>(x: &OwnedValue, ty: &'static str, name: &str) -> Result<T, UnreadRecord> {
    let i = x.field_defs().iter().position(|f| f.name.as_str() == name);
    let i = i.ok_or_else(|| fault(ty, name, MemberFault::Lacking))?;
    // The innermost member is the one that does not read.
    T::read(&x.cells()[i]).map_err(|e| match e.ty {
        "" => fault(ty, name, e.fault),
        _ => e,
    })
}

/// Implements [`Member`] for a type of the record.
macro_rules! member_of_own_type {
    ($name:ident) => {
        impl Member for $name {
            fn ty() -> FieldType {
                named_type(own(stringify!($name)))
            }
            fn cell(&self, docs: &Snapshot) -> Result<Cell, Refused> {
                self.value(docs).map(Cell::Value)
            }
            fn read(x: &Cell) -> Result<Self, UnreadRecord> {
                match x {
                    Cell::Value(x) => Self::of(x),
                    _ => Err(UnreadRecord::default()),
                }
            }
        }
    };
}

/// A struct with its declaration, whose descriptions are the doc comments. A type after
/// `=` narrows the one that the type of Rust gives.
macro_rules! structure {
    ($(#[doc = $about:literal])* $name:ident {
        $($(#[doc = $line:literal])* $field:ident: $t:ty $(= $ty:expr)?,)*
    }) => {
        $(#[doc = $about])*
        #[derive(Debug, Clone, PartialEq)]
        pub struct $name {
            $($(#[doc = $line])* pub $field: $t,)*
        }

        impl $name {
            fn declaration() -> TypeDef {
                let fields = vec![$(member(
                    stringify!($field),
                    &[$($line),*],
                    [$($ty,)? <$t>::ty()].into_iter().next().expect("a type"),
                )),*];
                TypeDef::Struct(StructDef {
                    name: named(stringify!($name)),
                    description: description(&[$($about),*]),
                    version: 1,
                    fields,
                    extends: None,
                    rules: Vec::new(),
                    extensions: Default::default(),
                })
            }
        }

        impl Recorded for $name {
            fn value(&self, docs: &Snapshot) -> Result<OwnedValue, Refused> {
                let cells = vec![$(self.$field.cell(docs)?),*];
                construct(stringify!($name), 0, cells, docs)
            }

            fn of(x: &OwnedValue) -> Result<Self, UnreadRecord> {
                const NAME: &str = stringify!($name);
                check(x, NAME, &[$(stringify!($field)),*])?;
                Ok($name { $($field: read(x, NAME, stringify!($field))?),* })
            }
        }

        member_of_own_type!($name);
    };
}

/// An enum with its declaration, as `structure!` declares a struct.
macro_rules! choice {
    ($(#[doc = $about:literal])* $name:ident {
        $($(#[doc = $line:literal])* $variant:ident $({
            $($(#[doc = $inner:literal])* $field:ident: $t:ty,)*
        })?,)*
    }) => {
        $(#[doc = $about])*
        #[derive(Debug, Clone, PartialEq)]
        pub enum $name {
            $($(#[doc = $line])* $variant $({ $($(#[doc = $inner])* $field: $t,)* })?,)*
        }

        impl $name {
            fn declaration() -> TypeDef {
                let mut variants = Vec::new();
                $(
                    let fields: Vec<FieldDef> = vec![$($(member(
                        stringify!($field),
                        &[$($inner),*],
                        <$t>::ty(),
                    )),*)?];
                    variants.push(VariantDef {
                        name: named(stringify!($variant)),
                        description: description(&[$($line),*]),
                        kind: match fields.is_empty() {
                            true => VariantKind::Unit,
                            false => VariantKind::Struct { fields, rules: Vec::new() },
                        },
                    });
                )*
                TypeDef::Enum(EnumDef {
                    name: named(stringify!($name)),
                    description: description(&[$($about),*]),
                    tag: named("type"),
                    version: 1,
                    variants,
                    extensions: Default::default(),
                })
            }
        }

        impl Recorded for $name {
            fn value(&self, docs: &Snapshot) -> Result<OwnedValue, Refused> {
                let names = [$(stringify!($variant)),*];
                let (variant, cells) = match self {
                    $($name::$variant $({ $($field),* })? => (
                        stringify!($variant),
                        vec![$($($field.cell(docs)?),*)?],
                    ),)*
                };
                let at = names.iter().position(|n| *n == variant);
                construct(stringify!($name), at.expect("a variant"), cells, docs)
            }

            fn of(x: &OwnedValue) -> Result<Self, UnreadRecord> {
                const NAME: &str = stringify!($name);
                match x.variant() {
                    $(Some(stringify!($variant)) => {
                        check(x, NAME, &[$($(stringify!($field)),*)?])?;
                        Ok($name::$variant $({
                            $($field: read(x, NAME, stringify!($field))?),*
                        })?)
                    })*
                    variant => {
                        check(x, NAME, &[])?;
                        Err(fault(NAME, variant.unwrap_or(""), MemberFault::Unknown))
                    }
                }
            }
        }

        member_of_own_type!($name);
    };
}

choice! {
    /// The state of a run.
    RunStatus {
        /// The run has not started.
        Pending,
        /// The run has started. A record keeps this state where R8 was ended before the run.
        Running,
        /// A step waits for the answer of a person or an agent.
        AwaitingAnswer,
        /// The run stopped where its caller asked.
        Paused,
        /// Each step has completed.
        Completed,
        /// A step failed.
        Failed,
        /// A signal or the user ended the run.
        Aborted,
    }
}

choice! {
    /// The state of a step.
    StepStatus {
        /// The step has not started.
        Pending,
        /// The step has started.
        Running,
        /// The step waits for the answer of a person or an agent.
        AwaitingAnswer,
        /// The step ran, and its results passed their checks.
        Completed,
        /// The results are those of an earlier run with the same inputs.
        Reused,
        /// The results are those of an earlier run whose program was another version, and the
        /// user kept them.
        Kept,
        /// A program failed, or a result did not pass its check.
        Failed,
        /// The end of the run ended the step.
        Aborted,
        /// A condition left the step out.
        Skipped,
        /// The step calls a function whose value no step that ran reads, or whose value no step
        /// reads at all and an earlier run computed.
        NotComputed,
    }
}

choice! {
    /// A value as a record holds it.
    RecordedValue {
        /// A text.
        Text {
            /// The text, missing where the value is.
            value: Option<String>,
        },
        /// A number.
        Number {
            /// The number, missing where the value is.
            value: Option<f64>,
        },
        /// A logical.
        Logical {
            /// The logical, missing where the value is.
            value: Option<bool>,
        },
        /// A file.
        File {
            /// The file, with the digest of its contents.
            value: Arc<OwnedFile>,
        },
        /// A directory.
        Directory {
            /// The directory, with the digest of its contents.
            value: Arc<OwnedDirectory>,
        },
        /// A table, which stands in a `.r8d` file of its own.
        Stored {
            /// The `.r8d` file.
            value: Arc<OwnedFile>,
            /// The content hash of the table.
            hash: String,
        },
        /// A result of an earlier step of the run.
        FromStep {
            /// The name of the step.
            step: String,
            /// The name of the result.
            result: String,
            /// The content hash of the result.
            hash: String,
        },
        /// The table of an earlier step of the run, which no file holds.
        Computed {
            /// The name of the step.
            step: String,
            /// The key of the step, by which two runs know the same table.
            key: String,
        },
        /// The value of a sensitive parameter, which no record holds.
        Withheld,
        /// No value: the call left the argument out, or the value is missing.
        Absent,
        /// A value that the record does not hold.
        Described {
            /// Its kind, and its size where it is a vector, such as `a vector of 20,000 items`.
            kind: String,
        },
    }
}

choice! {
    /// Why a step ran although an earlier run of the workflow with the same arguments had
    /// completed it. Where several of these hold, it is the first of them.
    RerunReason {
        /// Programs of the step changed.
        Program {
            /// Their names.
            names: Names,
        },
        /// Inputs of the step changed.
        Input {
            /// The names of the parameters and of the steps.
            names: Names,
        },
        /// Variables of the language or of the library paths changed.
        Variable {
            /// Their names.
            names: Names,
        },
        /// The step calls its programs or its function in another way, or takes other results
        /// from them.
        Call {
            /// The names of the programs, or that of the function.
            names: Names,
        },
        /// Another build of r8 computes the tables.
        Build,
        /// Settings of r8 that can change a table changed.
        Setting {
            /// Their names.
            names: Names,
        },
        /// A file of the earlier result has gone or changed.
        Result,
    }
}

choice! {
    /// How a program ended.
    ProgramExit {
        /// By itself.
        Code {
            /// The exit code.
            code: i32,
        },
        /// By a signal.
        Signal {
            /// The number of the signal.
            signal: i32,
        },
        /// By R8, after another program of the step had failed or the run was ended.
        Stopped,
    }
}

structure! {
    /// A program of a step, and how it ended.
    ProgramRecord {
        /// The name by which the step calls the program.
        name: String,
        /// The absolute path of the program's file.
        path: String,
        /// The SHA-256 of the program's file.
        hash: String,
        /// The arguments, in order; a missing one holds the value of a sensitive parameter.
        arguments: Arguments,
        /// The variables that the step sets for the program.
        env: ByName<RecordedValue>,
        /// The names of the user's variables that the step hands to the program.
        pass_env: Names,
        /// How the program ended.
        exit: ProgramExit,
        /// The CPU time of the program and of the processes that it waited for, in seconds.
        cpu_time: f64 = seconds(),
        /// The most memory that one of its processes held, in bytes.
        peak_memory: f64 = bytes(),
        /// How long the processes that the program had started ran on after its end, in
        /// seconds.
        waited: f64 = seconds(),
        /// Whether R8 stopped a process that the program had left.
        left_processes: bool,
        /// Whether the program ended early since the next one had read enough.
        cut_short: bool,
        /// The name of the file in the step's folder that holds what the program wrote to
        /// its standard error.
        errors: String,
    }
}

structure! {
    /// A program that is another version than the one that gave the kept result of a step.
    ProgramChange {
        /// The name by which the step calls the program.
        name: String,
        /// The absolute path of the program's file.
        path: String,
        /// The SHA-256 of the file that gave the kept result.
        before: String,
        /// The SHA-256 of the file as it was at the start of the run.
        now: String,
    }
}

structure! {
    /// An argument of a step or of a run. An argument of several values has a record for
    /// each.
    RecordedArgument {
        /// The name of the parameter.
        name: String,
        /// The path by which the programs read the file or the directory from the step's
        /// `work` folder, such as `../inputs/1/reads.bam`; absent for another value.
        place: Option<String>,
        /// The value.
        value: RecordedValue,
    }
}

structure! {
    /// A result of a step.
    RecordedResult {
        /// The name of the result.
        name: String,
        /// The value.
        value: RecordedValue,
        /// The content hash of the value, absent for one that is withheld.
        hash: Option<String>,
    }
}

structure! {
    /// A file of a result as the programs left it, by what the drive stated before R8 made
    /// the file read-only, which changes the time of its inode.
    WrittenFile {
        /// The name of the result.
        result: String,
        /// The path in the step's folder.
        path: String,
        /// The size, in bytes.
        size: f64 = bytes(),
        /// The time of change of the contents, in seconds since 1970-01-01T00:00:00Z with
        /// nine decimals.
        modified: String,
        /// The time of change of the inode, alike.
        changed: Option<String>,
        /// The number of the inode.
        inode: Option<String>,
    }
}

structure! {
    /// The place of the complete record of a step, by which a later run finds its results.
    /// It holds no cell of a table, so that a table with a sensitive column has one too.
    StepPointer {
        /// The name of the run.
        run: String,
        /// The name of the step's folder in the folder of the run; absent for a step that
        /// computed a table, which has none.
        folder: Option<String>,
    }
}

structure! {
    /// The machine on which a step ran.
    RunMachine {
        /// The name of the host.
        host: String,
        /// The operating system and its version.
        system: String,
        /// The architecture of the processor.
        processor: String,
        /// The memory, in bytes.
        memory: f64 = bytes(),
    }
}

structure! {
    /// The error that ended a run or a step.
    RunFailure {
        /// The code of the error.
        code: String,
        /// The message of the error.
        message: String,
    }
}

structure! {
    /// The record of a step of a run.
    StepRecord {
        /// The name of the run.
        run: String,
        /// The name of the step.
        step: String,
        /// The name of the step's folder in the folder of the run, absent for a step that
        /// has none.
        folder: Option<String>,
        /// The state of the step.
        status: StepStatus,
        /// The key by which a later run finds the results, which a table has as its origin;
        /// absent where the step reads a sensitive value.
        key: Option<String>,
        /// The name of the run whose results the step took, or that computed the table of a step
        /// whose state is `NotComputed`.
        reused_from: Option<String>,
        /// When the step started.
        started: Option<Moment>,
        /// When the step ended.
        ended: Option<Moment>,
        /// The time from the start of the first program to the end of the last process, or that
        /// of the call of a function, in seconds.
        elapsed: Option<f64> = with_missing(seconds(), true),
        /// The programs, in the order of the pipe.
        programs: Vec<ProgramRecord>,
        /// The programs that had changed since they gave the kept result of the step. The step
        /// ran again for them, or its state is `Kept` and it took that result.
        changed_programs: Vec<ProgramChange>,
        /// Why the step ran again; absent for a step that did not run, and where no earlier run
        /// of the workflow with the same arguments had completed it.
        rerun_reason: Option<RerunReason>,
        /// The arguments of the step.
        inputs: Vec<RecordedArgument>,
        /// The files of the results, as the programs left them.
        written: Vec<WrittenFile>,
        /// The results of the step.
        results: Vec<RecordedResult>,
        /// The machine on which the step ran.
        machine: Option<RunMachine>,
        /// The error that ended the step.
        failure: Option<RunFailure>,
    }
}

impl StepRecord {
    /// How the step ended; `None` for a step that waits, runs, or failed.
    pub fn end(&self) -> Option<StepEnd<'_>> {
        match (&self.status, &self.reused_from) {
            (StepStatus::Completed, _) => Some(StepEnd::Completed(self.elapsed)),
            (StepStatus::Reused, Some(run)) => Some(StepEnd::Reused(run)),
            (StepStatus::Kept, Some(run)) => Some(StepEnd::Kept {
                run,
                programs: self.changed_programs.iter().map(|p| &*p.name).collect(),
            }),
            (StepStatus::Skipped, _) => Some(StepEnd::Skipped),
            (StepStatus::NotComputed, Some(run)) => Some(StepEnd::ComputedBefore(run)),
            (StepStatus::NotComputed, None) => Some(StepEnd::NotComputed),
            _ => None,
        }
    }
}

choice! {
    /// What allowed the programs of a run.
    ConsentSource {
        /// The user's answer to the question at the start of the run.
        Answer,
        /// The user's answer to the question of an earlier run, which the user's settings keep.
        KeptAnswer,
        /// The option of the call, `--allow-programs` in the shell or the argument of R and
        /// Python.
        CallOption,
    }
}

structure! {
    /// The consent to the programs of a run.
    RunConsent {
        /// What allowed them.
        by: ConsentSource,
        /// When the answer was given, or the call with the option made.
        at: Moment,
    }
}

structure! {
    /// The process that runs a workflow, by which a reader finds whether it still runs.
    RunProcess {
        /// The name of the host.
        host: String,
        /// The process ID.
        id: i32 = valid(integer(Some(1.0), None, None, false)),
        /// When the process started, which tells it from a later process of the same ID.
        started: Moment,
    }
}

structure! {
    /// The record of a workflow run.
    WorkflowRun {
        /// The name of the run, which its folder has.
        name: String,
        /// The state of the run.
        status: RunStatus,
        /// The version of R8.
        r8_version: String,
        /// The build of R8, by which the steps of its functions have their keys; absent for a
        /// development build.
        r8_build: Option<String>,
        /// The settings of R8 that can change a result, by name.
        settings: ByName<String>,
        /// When the run started.
        started: Moment,
        /// When the run ended.
        ended: Option<Moment>,
        /// The qualified name of the workflow.
        workflow: String,
        /// The digest of the workflow's declaration.
        digest: String,
        /// The hash of the workflow with the functions that it calls.
        hash: String,
        /// The workflow's declaration, in the form that the hash reads.
        declaration: Arc<[u8]>,
        /// The script that started the run.
        script: Option<Arc<OwnedFile>>,
        /// The arguments of the run.
        arguments: Vec<RecordedArgument>,
        /// The consent to the programs, absent for a run without any.
        consent: Option<RunConsent>,
        /// The process that runs the workflow.
        process: RunProcess,
        /// The variables that every program gets, by name.
        environment: ByName<String>,
        /// The steps, in order. A run writes them as it ends.
        steps: Vec<StepRecord>,
        /// The error that ended the run.
        failure: Option<RunFailure>,
    }
}

impl RerunReason {
    /// `(reason, syntax) -> text`: the reason as a host shows it beside the step's name, such as
    /// "its input `sorted` changed".
    pub fn text(&self, s: &dyn Syntax) -> String {
        let listed = |names: &Names| {
            let names: Vec<String> = names.0.iter().map(|n| s.name(n)).collect();
            and_list(&names)
        };
        let of = |one: &str, several: &str, names: &Names| {
            let what = if names.0.len() == 1 { one } else { several };
            format!("{what} {} changed", listed(names))
        };
        match self {
            RerunReason::Program { names } => of("its program", "its programs", names),
            RerunReason::Input { names } => of("its input", "its inputs", names),
            RerunReason::Variable { names } => of(
                "the environment variable",
                "the environment variables",
                names,
            ),
            RerunReason::Call { names } => format!("its call of {} changed", listed(names)),
            RerunReason::Build => "r8 was updated".into(),
            RerunReason::Setting { names } => of("r8's setting", "r8's settings", names),
            RerunReason::Result => "a file of its earlier result is gone or changed".into(),
        }
    }
}

impl RecordedValue {
    /// `(value, whether sensitive) -> recorded value`: a variable of the environment as a
    /// record holds it, which withholds the value of a sensitive parameter. Every record
    /// of a variable is made here.
    pub fn of_variable(value: &str, is_sensitive: bool) -> RecordedValue {
        match is_sensitive {
            true => RecordedValue::Withheld,
            false => RecordedValue::Text {
                value: Some(value.into()),
            },
        }
    }
}

/// The declarations, each after those that it names.
pub(crate) fn declarations() -> Vec<TypeDef> {
    vec![
        RunStatus::declaration(),
        StepStatus::declaration(),
        RecordedValue::declaration(),
        ProgramExit::declaration(),
        RerunReason::declaration(),
        ProgramRecord::declaration(),
        ProgramChange::declaration(),
        RecordedArgument::declaration(),
        RecordedResult::declaration(),
        WrittenFile::declaration(),
        StepPointer::declaration(),
        RunMachine::declaration(),
        RunFailure::declaration(),
        StepRecord::declaration(),
        ConsentSource::declaration(),
        RunConsent::declaration(),
        RunProcess::declaration(),
        WorkflowRun::declaration(),
    ]
}

#[cfg(test)]
mod tests;
