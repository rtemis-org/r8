//! The step of a workflow that starts command line programs: the programs, the
//! arguments and the environment of each, what the first one reads, and the
//! files that the step gives.
//!
//! The step starts no system shell: each argument reaches its program as one
//! text. The output of each program is the input of the next one, and is not
//! kept.

use unicode_normalization::UnicodeNormalization;

use super::files::{format_of_name, secondary_name};
use super::logic::FieldPath;
use super::types::FieldType;
use crate::diagnostic::call::{CallExpr, call, source, variable};
use crate::diagnostic::messages::{named_argument, string_literal};
use crate::ir::build::file;
use crate::ir::decl_error::name_sentence;
use crate::name::{Name, NameError};
use crate::problem::Syntax;

/// `program()`, and the programs that `|>` joins to it.
#[derive(Debug, Clone, PartialEq)]
pub struct ProgramStep {
    /// The file that the first program reads as its standard input: a
    /// parameter, an earlier step, or a field of one. Absent, the input is
    /// empty.
    pub stdin: Option<FieldPath>,
    /// The programs, at least one, each reading what the one before it prints.
    pub commands: Vec<Command>,
    /// What the step gives.
    pub result: ProgramResult,
}

/// A program that a step starts.
#[derive(Debug, Clone, PartialEq)]
pub struct Command {
    /// The program's name, by which the machine finds it, without a folder.
    pub program: Box<str>,
    /// The arguments, in order.
    pub args: Vec<ProgramArgument>,
    /// The environment variables that the call sets, each with its value, in
    /// the order of the bytes of their names.
    /// A run saves each value, so that a name whose last word is `TOKEN`,
    /// `SECRET`, `PASSWORD`, or `API_KEY`, and the value of a `sensitive`
    /// field, are refused.
    pub env: Vec<(Box<str>, ProgramArgument)>,
    /// The names of the user's own environment variables that the program
    /// gets, in the order of their bytes.
    /// A run saves the names and no value, so that a secret is given here.
    pub pass_env: Vec<Box<str>>,
}

/// An argument of a program, or the value of an environment variable.
#[derive(Debug, Clone, PartialEq)]
pub enum ProgramArgument {
    /// A text, which the program gets as it is. A number is the text of
    /// [`number_text`], so that `8` of every host is one argument.
    Text(Box<str>),
    /// The value of a parameter or of an earlier step, or of a field of one: a
    /// text, a number, a file, or a directory. A list of files gives one
    /// argument for each item, in the order of the list, and an empty list
    /// gives none.
    Source(FieldPath),
}

/// What a step of programs gives.
#[derive(Debug, Clone, PartialEq)]
pub enum ProgramResult {
    /// The file or the directory that the last program writes.
    Written(Output),
    /// The file in which r8 keeps what the last program prints.
    Printed(Output),
    /// The files and the directories that the last program writes, each by the
    /// name under which a later step reads it, in the order of the call.
    Several(Vec<(Name, Output)>),
}

/// A file or a directory that a program writes.
#[derive(Debug, Clone, PartialEq)]
pub struct Output {
    /// Its name, without a folder.
    pub name: Box<str>,
    /// Its type, [`FieldType::File`] with its format where one is known, or
    /// [`FieldType::Directory`].
    pub ty: FieldType,
}

/// What of a program reads a parameter or an earlier step.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ProgramInput {
    /// The standard input of the first program.
    Stdin,
    /// An argument.
    Argument,
    /// The environment variable of this name.
    Variable(Box<str>),
}

impl ProgramInput {
    /// Whether it takes a value of the type `ty`: a file for the standard
    /// input; a text or a number for a variable; and for an argument one of
    /// these, a directory, or a list of files as well. A missing value is none
    /// of them, so that no option is taken.
    pub(crate) fn takes(&self, ty: &FieldType) -> bool {
        use FieldType as T;
        let is_text = matches!(ty, T::Character(_) | T::Integer(_) | T::Double(_));
        match self {
            ProgramInput::Stdin => matches!(ty, T::File { .. }),
            ProgramInput::Variable(_) => is_text,
            ProgramInput::Argument => match ty {
                T::File { .. } | T::Directory { .. } => true,
                T::Vec { element, .. } => matches!(**element, T::File { .. }),
                _ => is_text,
            },
        }
    }

    /// `(step, syntax) -> requirement`: what it must be.
    pub(crate) fn requirement(&self, at: &str, s: &dyn Syntax) -> String {
        match self {
            ProgramInput::Stdin => format!(
                "{} of `{}` in {at} must be a file",
                s.name("stdin"),
                s.call(&call("R8::program", &[]))
            ),
            ProgramInput::Argument => format!(
                "each argument of a program in {at} must be a string, a number, a file, a directory, or a list of files"
            ),
            ProgramInput::Variable(name) => format!(
                "the variable {} of a program in {at} must be a string or a number",
                s.name(name)
            ),
        }
    }
}

impl ProgramStep {
    /// The byte that states which further members the step holds, in its form
    /// and in its record. It is 0, and a reader refuses every other value, so
    /// that a step without a later member keeps its bytes.
    pub const FLAGS: u8 = 0;

    /// The parameters and the earlier steps that the step reads, each with the
    /// place of the path below the step and what reads it.
    pub fn sources(&self) -> Vec<(String, ProgramInput, &FieldPath)> {
        let stdin = self.stdin.iter();
        let mut out: Vec<_> = stdin
            .map(|p| ("/stdin".to_string(), ProgramInput::Stdin, p))
            .collect();
        for (i, c) in self.commands.iter().enumerate() {
            let args =
                (c.args.iter().enumerate()).map(|(j, a)| ("args", j, ProgramInput::Argument, a));
            let env = (c.env.iter().enumerate())
                .map(|(j, (name, a))| ("env", j, ProgramInput::Variable(name.clone()), a));
            for (member, j, input, a) in args.chain(env) {
                if let ProgramArgument::Source(p) = a {
                    let at = place_of_argument(member, j);
                    out.push((format!("/commands/{i}{at}/path"), input, p));
                }
            }
        }
        out
    }

    /// The files and the directories that the step gives, each with its place
    /// below the step.
    pub fn outputs(&self) -> Vec<(String, &Output)> {
        match &self.result {
            ProgramResult::Written(o) | ProgramResult::Printed(o) => {
                vec![("/result".into(), o)]
            }
            ProgramResult::Several(outputs) => (outputs.iter().enumerate())
                .map(|(i, (_, o))| (format!("/result/outputs/{i}"), o))
                .collect(),
        }
    }

    /// What the step holds that no step can, each with its place below the
    /// step. The types of its outputs are checked with the other types.
    pub(crate) fn faults(&self) -> Vec<(String, ProgramFault)> {
        use ProgramFault as F;
        let mut out = Vec::new();
        if self.commands.is_empty() {
            out.push(("/commands".into(), F::NoProgram));
        }
        for (i, c) in self.commands.iter().enumerate() {
            c.faults(&format!("/commands/{i}"), &mut out);
        }
        if let ProgramResult::Several(outputs) = &self.result {
            if outputs.is_empty() {
                out.push(("/result/outputs".into(), F::NoResult));
            }
            for (i, (label, _)) in outputs.iter().enumerate() {
                if outputs[..i].iter().any(|(l, _)| l == label) {
                    let fault = F::LabelRepeated(label.to_string());
                    out.push((format!("/result/outputs/{i}/label"), fault));
                }
            }
        }
        let printed = matches!(self.result, ProgramResult::Printed(_));
        let mut names: Vec<(String, WrittenFile)> = Vec::new();
        for (path, o) in self.outputs() {
            let fits = match &o.ty {
                FieldType::File {
                    secondary_files, ..
                } => !printed || secondary_files.is_empty(),
                FieldType::Directory { .. } => !printed,
                _ => false,
            };
            if !fits {
                out.push((format!("{path}/type"), F::OutputType { printed }));
            }
            if !is_file_name(&o.name) {
                out.push((format!("{path}/name"), F::OutputName(o.name.to_string())));
                continue;
            }
            for file in WrittenFile::all_of(o) {
                // One file on a drive that does not tell the case of a name.
                let key = file.name.nfc().collect::<String>().to_lowercase();
                if let Some((_, first)) = names.iter().find(|(k, _)| *k == key) {
                    let first = first.clone();
                    let fault = F::OutputRepeated { file, first };
                    out.push((format!("{path}/name"), fault));
                    break;
                }
                names.push((key, file));
            }
        }
        out
    }
}

impl Command {
    /// The byte that states which further members the command holds, as
    /// [`ProgramStep::FLAGS`] does for the step: 0. Bit 0 is reserved for the
    /// software that provides the program, and bit 1 for the number of
    /// processors.
    pub const FLAGS: u8 = 0;

    fn faults(&self, path: &str, out: &mut Vec<(String, ProgramFault)>) {
        use ProgramFault as F;
        if !is_file_name(&self.program) {
            let fault = F::Program(self.program.to_string());
            out.push((format!("{path}/program"), fault));
        }
        let env = self.env.iter().map(|(_, a)| a);
        for (member, args) in [
            ("args", self.args.iter().collect::<Vec<_>>()),
            ("env", env.collect()),
        ] {
            for (i, a) in args.into_iter().enumerate() {
                if matches!(a, ProgramArgument::Text(t) if t.contains('\0')) {
                    let at = place_of_argument(member, i);
                    out.push((format!("{path}{at}/text"), F::Nul));
                }
            }
        }
        let set: Vec<&str> = self.env.iter().map(|(n, _)| &**n).collect();
        let passed: Vec<&str> = self.pass_env.iter().map(|n| &**n).collect();
        for (member, names) in [("env", &set), ("pass_env", &passed)] {
            for (i, name) in names.iter().enumerate() {
                let given = name.to_string();
                let fault = if !is_variable(name) {
                    F::Variable(given)
                } else if *name == "PATH" {
                    F::SearchPath
                } else if names[..i].contains(name) || (member == "pass_env" && set.contains(name))
                {
                    F::VariableRepeated(given)
                } else if member == "env" && is_secret_variable(name) {
                    F::Secret {
                        name: given,
                        sensitive: false,
                    }
                } else if i > 0 && names[i - 1] > *name {
                    F::Unordered(member)
                } else {
                    continue;
                };
                out.push((format!("{path}/{member}/{i}"), fault));
            }
        }
    }
}

/// The place of the argument at `j` of `args`, or of the value of the variable
/// at `j` of `env`, below its command.
fn place_of_argument(member: &str, j: usize) -> String {
    match member {
        "env" => format!("/env/{j}/value"),
        _ => format!("/{member}/{j}"),
    }
}

/// Whether `name` is the name of a file or of a program, without a folder, that
/// a program cannot read as an option.
pub(crate) fn is_file_name(name: &str) -> bool {
    !matches!(name, "" | "." | "..")
        && !name.starts_with('-')
        && !name.contains(['/', '\\'])
        && !name.contains(char::is_control)
}

/// `(name, format, whether described) -> file`: the file that `write_table()` writes in a step
/// under the name `name`, with the file of its descriptor beside a CSV or TSV file; `None` for a
/// name that holds a folder or is no name of a file, and for a format without a name.
pub fn written_table(name: &str, format: Option<&str>, is_described: bool) -> Option<Output> {
    let of_name = || format_of_name(name);
    let format = format.map(str::to_string).or_else(of_name);
    let has_beside = is_described && format.as_deref() != Some("parquet");
    let beside = has_beside.then(|| ".r8h".to_string());
    let ty = file(format.as_deref(), beside.into_iter().collect()).ok()?;
    is_file_name(name).then(|| Output {
        name: name.into(),
        ty,
    })
}

/// Whether `name` is a name of an environment variable: letters of ASCII,
/// digits, and `_`, not beginning with a digit.
pub(crate) fn is_variable(name: &str) -> bool {
    let rest = name.trim_start_matches(|c: char| c.is_ascii_alphabetic() || c == '_');
    rest.len() < name.len() && (rest.bytes()).all(|b| b.is_ascii_alphanumeric() || b == b'_')
}

/// Whether the environment variable `name` holds a secret by its name, whose last word is
/// `TOKEN`, `SECRET`, `PASSWORD`, or `API_KEY` in any case: `HF_TOKEN`, and not `MAX_TOKENS`.
pub fn is_secret_variable(name: &str) -> bool {
    let name = name.to_ascii_uppercase();
    ["TOKEN", "SECRET", "PASSWORD", "API_KEY"]
        .iter()
        .filter_map(|word| name.strip_suffix(word))
        .any(|before| before.is_empty() || before.ends_with('_'))
}

/// `number -> text`: the argument that a program gets for the number `x`, in
/// the fewest digits that read back as `x`, without a point where it is whole:
/// `8` for 8, and `0.00001` for 1e-5. A number of 2^53 or more, above which a
/// double does not hold every whole number, and one below 1e-15 are written
/// with an exponent. `None` for a number that is not finite.
pub fn number_text(x: f64) -> Option<String> {
    let size = x.abs();
    if !x.is_finite() {
        None
    } else if x == 0.0 {
        Some("0".into())
    } else if (1e-15..9_007_199_254_740_992.0).contains(&size) {
        Some(x.to_string())
    } else {
        Some(format!("{x:e}"))
    }
}

/// A file that a program writes: a result, or a secondary file of one.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct WrittenFile {
    name: String,
    /// The name of the result whose secondary file it is.
    beside: Option<String>,
}

impl WrittenFile {
    /// The file of the result `o` and its secondary files.
    fn all_of(o: &Output) -> Vec<WrittenFile> {
        let endings: &[Box<str>] = match &o.ty {
            FieldType::File {
                secondary_files, ..
            } => secondary_files,
            _ => &[],
        };
        let secondary = endings.iter().map(|ending| WrittenFile {
            name: secondary_name(&o.name, ending),
            beside: Some(o.name.to_string()),
        });
        let own = WrittenFile {
            name: o.name.to_string(),
            beside: None,
        };
        std::iter::once(own).chain(secondary).collect()
    }

    fn text(&self, s: &dyn Syntax) -> String {
        let name = string_literal(s, &self.name);
        match &self.beside {
            Some(of) => format!("{name}, a secondary file of {}", string_literal(s, of)),
            None => name,
        }
    }
}

/// A part of a step of programs that no step can hold.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum ProgramFault {
    /// No program.
    NoProgram,
    /// The name of a program that holds a folder or is no name.
    Program(String),
    /// An argument or a variable's value with the character NUL.
    Nul,
    /// A record of results without one.
    NoResult,
    /// Two results of one label.
    LabelRepeated(String),
    /// The name of a result that holds a folder or is no name.
    OutputName(String),
    /// Two files of the results whose names are one on a drive that does not
    /// tell their case.
    OutputRepeated {
        file: WrittenFile,
        first: WrittenFile,
    },
    /// The type of a result that a program does not write, or, where `printed`
    /// holds, that it does not print.
    OutputType { printed: bool },
    /// A name that no environment variable has.
    Variable(String),
    /// `PATH`, by which the machine finds the programs.
    SearchPath,
    /// A variable that a command names twice, in `env` or `pass_env`.
    VariableRepeated(String),
    /// The variable `name` of `env`, whose value no record may hold: by its name
    /// ([`is_secret_variable()`]), or, where `sensitive` holds, as the value of a
    /// `sensitive` field.
    Secret { name: String, sensitive: bool },
    /// The names of this member out of the order of their bytes.
    Unordered(&'static str),
    /// A value among the arguments that is no argument.
    Argument(NoArgument),
    /// A value of the variable `name` that is none.
    VariableValue { name: String, why: NoArgument },
    /// A value in `env` without the name of its variable, by its code.
    VariableUnnamed(String),
    /// A value for `param`, `result`, `stdout`, or one of several results, that
    /// is no call of `output_file()`, with the code of the constant that
    /// stands in its place.
    Result {
        param: String,
        given: Option<String>,
    },
    /// One of several results without a name, by its code.
    Unlabeled(String),
    /// One of several results by a name that is none.
    Label(NameError),
    /// A `result` or `stdout` of a program whose output the next one reads.
    EarlierResult(String),
    /// Neither `result` nor `stdout`.
    NoOutput,
    /// Both `result` and `stdout`.
    TwoOutputs,
    /// A value for the parameter `param` of `function` that is no text.
    NoText { function: String, param: String },
}

/// Why a value is no argument of a program.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum NoArgument {
    /// An expression that joins values.
    Joined,
    /// A list, or a vector of several values or of none.
    Several,
    /// An item of this name.
    Named(String),
    /// A call of `output_file()` or `output_directory()`.
    Output { is_directory: bool },
    /// A logical, which each program writes in its own way.
    Logical(bool),
    /// The host's null or a missing value.
    Missing,
    /// An infinite number or NaN.
    NotFinite,
    /// A value of another kind.
    Other,
}

/// `program("samtools", ["sort", reads], result = output_file("sorted.bam"))`.
pub(crate) fn example_program() -> CallExpr {
    let text = |t: &str| CallExpr::Text(t.to_string());
    let args = CallExpr::Vector(vec![text("sort"), variable("reads")]);
    let result = call("R8::output_file", &[("", text("sorted.bam"))]);
    call(
        "R8::program",
        &[("", text("samtools")), ("", args), ("result", result)],
    )
}

impl NoArgument {
    /// `syntax -> (what the value is, what to do)`.
    fn words(&self, s: &dyn Syntax) -> (String, String) {
        let text = |t: &str| string_literal(s, t);
        let (found, fix) = match self {
            NoArgument::Joined => (
                "an expression that joins several values",
                "give an option and its value as two arguments; where the program takes only the two joined, start it in a script that joins them".to_string(),
            ),
            NoArgument::Several => (
                "several together",
                "write each one as an item of the list".to_string(),
            ),
            NoArgument::Named(name) => {
                let fix = format!(
                    "write the option as an item of its own, such as {}",
                    text(&format!("--{name}"))
                );
                return (format!("an item with the name {}", s.name(name)), fix);
            }
            NoArgument::Output { is_directory } => {
                let (function, what, example) = if *is_directory {
                    ("R8::output_directory", "directory", "index")
                } else {
                    ("R8::output_file", "file", "sorted.bam")
                };
                let file = s.call(&call(function, &[]));
                let fix = format!(
                    "write the name of the {what} as a string here, such as {}, and give `{file}` as {}",
                    text(example),
                    s.name("result")
                );
                return (format!("a call of `{file}`"), fix);
            }
            NoArgument::Logical(x) => (
                "a logical",
                format!(
                    "write the string that the program takes, such as {}",
                    text(if *x { "true" } else { "false" })
                ),
            ),
            NoArgument::Missing => (
                "a missing value",
                "give a value, or leave the argument out".to_string(),
            ),
            NoArgument::NotFinite => (
                "a number that is not finite",
                format!("write the string that the program takes, such as {}", text("inf")),
            ),
            NoArgument::Other => (
                "a value of another kind",
                "write the string that the program takes".to_string(),
            ),
        };
        (found.to_string(), fix)
    }
}

impl ProgramFault {
    /// The refusal of an argument, or of the value of `variable`.
    pub(crate) fn of_value(variable: Option<String>, why: NoArgument) -> ProgramFault {
        match variable {
            Some(name) => ProgramFault::VariableValue { name, why },
            None => ProgramFault::Argument(why),
        }
    }

    /// The sentence of the refusal for the step `at`, in the syntax `s`.
    pub(crate) fn sentence(&self, at: &str, s: &dyn Syntax) -> String {
        use ProgramFault as F;
        let text = |t: &str| string_literal(s, t);
        let word = |f: &str| format!("`{}`", s.call(&call(f, &[])));
        match self {
            F::NoProgram => format!("{at} must start at least one program"),
            F::Program(given) => format!(
                "the program of {at} must be a name that the terminal finds, such as {}, not {}; for a script, name the program that runs it, and give the script as a parameter of the workflow",
                text("samtools"),
                text(given)
            ),
            F::Nul => format!("a string for a program of {at} must hold no NUL character"),
            F::NoResult => format!("{at} must name at least one result"),
            F::LabelRepeated(label) => format!(
                "each result of {at} must have a name of its own; {} is given twice",
                s.name(label)
            ),
            F::OutputName(given) => format!(
                "a result of {at} must be the name of a file without its folder, such as {}, not {}; for a program that writes into folders, use {}",
                text("sorted.bam"),
                text(given),
                word("R8::output_directory")
            ),
            F::OutputRepeated { file, first } => {
                let case = if file.name == first.name {
                    ""
                } else {
                    ", since some drives do not tell capital letters from small ones and keep one file for both"
                };
                format!(
                    "each result of {at} must be a file of its own, not {} beside {}; choose another name{case}",
                    file.text(s),
                    first.text(s)
                )
            }
            F::OutputType { printed: true } => format!(
                "what a program of {at} prints must be kept in one file, not in a directory or a file with {0}; use {1} without {0}",
                s.name("secondary_files"),
                word("R8::output_file")
            ),
            F::OutputType { printed: false } => {
                format!("a result of {at} must be a file or a directory")
            }
            F::Variable(given) => format!(
                "an environment variable of {at} must have a name of letters, digits, and `_`, such as {}, not {}",
                text("OMP_NUM_THREADS"),
                text(given)
            ),
            F::SearchPath => format!(
                "{at} must leave the variable `PATH` out, by which r8 finds the programs; every program gets the `PATH` of r8"
            ),
            F::VariableRepeated(name) => format!(
                "`env` and `pass_env` of {at} must name each variable once; {} is given twice",
                text(name)
            ),
            F::Secret { name, sensitive } => {
                let why = match sensitive {
                    true => format!(
                        "it gets the value of a field marked {}, and ",
                        s.name("sensitive")
                    ),
                    false => String::new(),
                };
                let step = match s.shows_place() {
                    true => String::new(),
                    false => format!(" ({at})"),
                };
                let names = CallExpr::Vector(vec![CallExpr::Text(name.clone())]);
                format!(
                    "the variable {} of a program must be left out of {}, since {why}r8 saves the values of {1} with each run; set it in the terminal before you start r8, and write `{}`{step}",
                    s.name(name),
                    s.name("env"),
                    named_argument(s, "pass_env", &names)
                )
            }
            F::Argument(why) => {
                let (found, fix) = why.words(s);
                format!(
                    "each argument of a program in {at} must be one string, one number, one file, or one directory, not {found}; {fix}"
                )
            }
            F::VariableValue { name, why } => {
                let (found, fix) = why.words(s);
                let fix = match why {
                    NoArgument::Logical(_) | NoArgument::NotFinite => fix,
                    NoArgument::Missing => "give a value, or leave the variable out".to_string(),
                    _ => "write the string itself, or give a parameter that holds it".to_string(),
                };
                format!(
                    "the variable {} of a program in {at} must be one string or one number, not {found}; {fix}",
                    s.name(name)
                )
            }
            F::VariableUnnamed(code) => format!(
                "each value of {} in {at} must have the name of a variable, not `{code}` without one; write `{}`, with the name that the program reads",
                s.name("env"),
                named_argument(s, "OMP_NUM_THREADS", &source(code))
            ),
            F::Result { param, given } => {
                let code = given.as_deref().unwrap_or("\"sorted.bam\"");
                let file = call("R8::output_file", &[("", source(code))]);
                let not = given.as_ref().map(|g| format!(", not {g}"));
                format!(
                    "{} in {at} must be a call of {}{}; write `{}`",
                    s.name(param),
                    word("R8::output_file"),
                    not.unwrap_or_default(),
                    named_argument(s, param, &file)
                )
            }
            F::Unlabeled(code) => format!(
                "each of several results of {at} must have a name, by which a later step reads it, not `{code}` without one; write `{}`, with the name that you choose",
                named_argument(s, "index", &source(code))
            ),
            F::Label(error) => format!("in {at}, {}", name_sentence(error, "name of a result")),
            F::NoOutput => {
                let file =
                    |name: &str| call("R8::output_file", &[("", CallExpr::Text(name.to_string()))]);
                let step = match s.shows_place() {
                    true => String::new(),
                    false => format!(" ({at})"),
                };
                format!(
                    "{} must say where its output goes; write `{}` to save what the program prints in a new file, or `{}` where the program writes that file itself{step}",
                    word("R8::program"),
                    named_argument(s, "stdout", &file("aligned.sam")),
                    named_argument(s, "result", &file("sorted.bam"))
                )
            }
            F::TwoOutputs => format!(
                "{at} must have {} or {}, not both; keep {0} for a file that the program writes itself, or {1} for what the program prints",
                s.name("result"),
                s.name("stdout")
            ),
            F::EarlierResult(param) => format!(
                "in {at}, only the last program must have a {}; remove it from the program before, whose output the next program reads",
                s.name(param)
            ),
            F::NoText { function, param } => format!(
                "{} of {} in {at} must be a constant string; write the string itself",
                s.name(param),
                word(function)
            ),
            F::Unordered(member) => {
                format!("`{member}` of {at} must be in the order of the bytes of its names")
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::RSyntax;

    fn file(name: &str) -> Output {
        Output {
            name: name.into(),
            ty: FieldType::File {
                format: None,
                secondary_files: [].into(),
            },
        }
    }

    fn command() -> Command {
        Command {
            program: "samtools".into(),
            args: vec![ProgramArgument::Text("sort".into())],
            env: Vec::new(),
            pass_env: Vec::new(),
        }
    }

    fn step(commands: Vec<Command>, result: ProgramResult) -> ProgramStep {
        ProgramStep {
            stdin: None,
            commands,
            result,
        }
    }

    /// The faults of a step of `commands` with a file as its result.
    fn of_command(c: Command) -> Vec<(String, ProgramFault)> {
        step(vec![c], ProgramResult::Written(file("a.bam"))).faults()
    }

    fn of_result(result: ProgramResult) -> Vec<(String, ProgramFault)> {
        step(vec![command()], result).faults()
    }

    #[test]
    fn a_number_has_one_text() {
        for (x, want) in [
            (8.0, "8"),
            (-8.0, "-8"),
            (-0.0, "0"),
            (0.1, "0.1"),
            (0.00001, "0.00001"),
            (1e15, "1000000000000000"),
            (9_007_199_254_740_991.0, "9007199254740991"),
            (1e16, "1e16"),
            (2.5e-20, "2.5e-20"),
        ] {
            let text = number_text(x).unwrap();
            assert_eq!(text, want);
            assert_eq!(text.parse::<f64>().unwrap(), x);
        }
        // An integer of a host has the text of the double of its value.
        for x in [0_i64, 8, -3, 9_007_199_254_740_991] {
            assert_eq!(number_text(x as f64), Some(x.to_string()));
        }
        assert_eq!(number_text(f64::NAN), None);
        assert_eq!(number_text(f64::INFINITY), None);
    }

    #[test]
    fn a_program_has_a_name_without_a_folder() {
        assert_eq!(of_command(command()), vec![]);
        for name in ["", ".", "..", "./run.sh", "/usr/bin/sort", "-x", "a\nb"] {
            let c = Command {
                program: name.into(),
                ..command()
            };
            let want = (
                "/commands/0/program".into(),
                ProgramFault::Program(name.into()),
            );
            assert_eq!(of_command(c), vec![want]);
        }
        let args = vec![ProgramArgument::Text("a\0b".into())];
        let c = Command { args, ..command() };
        let want = ("/commands/0/args/0/text".into(), ProgramFault::Nul);
        assert_eq!(of_command(c), vec![want]);
        let none = step(Vec::new(), ProgramResult::Written(file("a")));
        assert_eq!(none.faults()[0].1, ProgramFault::NoProgram);
    }

    #[test]
    fn a_variable_is_named_once() {
        let of = |env: &[&str], pass: &[&str]| {
            let one = |n: &&str| (Box::from(*n), ProgramArgument::Text("1".into()));
            let found = of_command(Command {
                env: env.iter().map(one).collect(),
                pass_env: pass.iter().map(|n| Box::from(*n)).collect(),
                ..command()
            });
            found.into_iter().map(|(_, f)| f).collect::<Vec<_>>()
        };
        use ProgramFault as F;
        assert_eq!(of(&["A", "B_2"], &["C", "_D"]), vec![]);
        for name in ["", "2A", "A-B", "A B", "é", "A=B"] {
            assert_eq!(of(&[name], &[]), vec![F::Variable(name.into())]);
            assert_eq!(of(&[], &[name]), vec![F::Variable(name.into())]);
        }
        assert_eq!(of(&["PATH"], &[]), vec![F::SearchPath]);
        assert_eq!(of(&["A"], &["A"]), vec![F::VariableRepeated("A".into())]);
        assert_eq!(of(&["A", "A"], &[]), vec![F::VariableRepeated("A".into())]);
        assert_eq!(of(&["B", "A"], &[]), vec![F::Unordered("env")]);
    }

    #[test]
    fn a_variable_that_holds_a_secret_is_handed_over_by_its_name() {
        let of = |env: &str, pass: &str| {
            of_command(Command {
                env: vec![(env.into(), ProgramArgument::Text("s3cret".into()))],
                pass_env: vec![pass.into()],
                ..command()
            })
        };
        for name in [
            "HF_TOKEN",
            "TOKEN",
            "aws_secret",
            "DB_Password",
            "API_KEY",
            "X_API_KEY",
        ] {
            let fault = ProgramFault::Secret {
                name: name.into(),
                sensitive: false,
            };
            assert_eq!(of(name, "A"), [("/commands/0/env/0".to_string(), fault)]);
            assert_eq!(of("A", name), []);
        }
        for name in [
            "MAX_TOKENS",
            "NOTOKEN",
            "TOKEN_FILE",
            "KEY",
            "API_KEYS",
            "SECRETS",
        ] {
            assert_eq!(of(name, "A"), [], "{name}");
        }
    }

    #[test]
    fn a_result_is_a_file_or_a_directory_of_its_own() {
        use ProgramFault as F;
        use ProgramResult as P;
        let label = |s: &str| Name::new(s).unwrap();
        let faults = |r| of_result(r).into_iter().map(|(_, f)| f).collect::<Vec<_>>();
        for name in ["", "..", "out/a.bam", "/a.bam", "-a.bam", "a\\b"] {
            let want = vec![F::OutputName(name.into())];
            assert_eq!(faults(P::Written(file(name))), want);
        }
        let directory = || Output {
            name: "index".into(),
            ty: FieldType::Directory {
                must_contain: [].into(),
            },
        };
        assert_eq!(faults(P::Written(directory())), vec![]);
        let printed = vec![F::OutputType { printed: true }];
        assert_eq!(faults(P::Printed(directory())), printed);
        let text = Output {
            ty: FieldType::Logical,
            ..file("a")
        };
        let written = vec![F::OutputType { printed: false }];
        assert_eq!(faults(P::Written(text)), written);

        let two = |a: (&str, &str), b: (&str, &str)| {
            faults(P::Several([a, b].map(|(l, n)| (label(l), file(n))).into()))
        };
        assert_eq!(two(("r1", "1.fq"), ("r2", "2.fq")), vec![]);
        let repeated = vec![F::LabelRepeated("r1".into())];
        assert_eq!(two(("r1", "1.fq"), ("r1", "2.fq")), repeated);
        let must = "each result of step `x` must be a file of its own, not ";
        let sentence = |found: Vec<F>| {
            assert_eq!(found.len(), 1, "{found:?}");
            let text = found[0].sentence("step `x`", &RSyntax);
            text.strip_prefix(must).unwrap().to_string()
        };
        assert_eq!(
            sentence(two(("r1", "A.fq"), ("r2", "a.fq"))),
            "\"a.fq\" beside \"A.fq\"; choose another name, since some drives do not tell capital letters from small ones and keep one file for both"
        );
        // A secondary file is a file of the step as well.
        for (ending, index) in [(".bai", "a.bam.bai"), ("^.bai", "a.bai")] {
            let bam = Output {
                name: "a.bam".into(),
                ty: crate::ir::build::file(None, vec![ending.into()]).unwrap(),
            };
            let both = vec![(label("bam"), bam), (label("index"), file(index))];
            assert_eq!(
                sentence(faults(P::Several(both))),
                format!(
                    "\"{index}\" beside \"{index}\", a secondary file of \"a.bam\"; choose another name"
                )
            );
        }
        assert_eq!(faults(P::Several(Vec::new())), vec![F::NoResult]);
    }

    #[test]
    fn sentences() {
        let text = |f: ProgramFault| f.sentence("step `sorted`", &RSyntax);
        assert_eq!(
            text(ProgramFault::OutputName("out/a.bam".into())),
            "a result of step `sorted` must be the name of a file without its folder, such as \"sorted.bam\", not \"out/a.bam\"; for a program that writes into folders, use `output_directory()`"
        );
        assert_eq!(
            text(ProgramFault::Secret {
                name: "HF_TOKEN".into(),
                sensitive: false
            }),
            "the variable `HF_TOKEN` of a program must be left out of `env`, since r8 saves the values of `env` with each run; set it in the terminal before you start r8, and write `pass_env = c(\"HF_TOKEN\")` (step `sorted`)"
        );
        assert_eq!(
            text(ProgramFault::VariableRepeated("HF_TOKEN".into())),
            "`env` and `pass_env` of step `sorted` must name each variable once; \"HF_TOKEN\" is given twice"
        );
    }
}
