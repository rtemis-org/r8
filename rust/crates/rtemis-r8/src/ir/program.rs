//! The step of a workflow that starts command line programs: the programs, the
//! arguments and the environment of each, what the first one reads, and the
//! files that the step gives.
//!
//! The step starts no system shell: each argument reaches its program as one
//! text. The output of each program is the input of the next one, and is not
//! kept.

use super::logic::FieldPath;
use super::types::FieldType;
use crate::name::Name;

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
    pub env: Vec<(Box<str>, ProgramArgument)>,
    /// The names of the user's own environment variables that the program
    /// gets, in the order of their bytes.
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

impl ProgramStep {
    /// The byte that states which further members the step holds, in its form
    /// and in its record. It is 0, and a reader refuses every other value, so
    /// that a step without a later member keeps its bytes.
    pub const FLAGS: u8 = 0;

    /// The parameters and the earlier steps that the step reads, each with the
    /// place of the path below the step.
    pub fn sources(&self) -> Vec<(String, &FieldPath)> {
        let mut out: Vec<(String, &FieldPath)> =
            (self.stdin.iter()).map(|p| ("/stdin".into(), p)).collect();
        for (i, c) in self.commands.iter().enumerate() {
            let args = c.args.iter().enumerate().map(|(j, a)| ("args", j, a));
            let env = (c.env.iter().enumerate()).map(|(j, (_, a))| ("env", j, a));
            for (member, j, a) in args.chain(env) {
                if let ProgramArgument::Source(p) = a {
                    out.push((format!("/commands/{i}/{member}/{j}/value"), p));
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
}

impl Command {
    /// The byte that states which further members the command holds, as
    /// [`ProgramStep::FLAGS`] does for the step: 0. Bit 0 is reserved for the
    /// software that provides the program, and bit 1 for the number of
    /// processors.
    pub const FLAGS: u8 = 0;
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

#[cfg(test)]
mod tests {
    use super::*;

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
}
