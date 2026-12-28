//! The identity of a step: the key by which a later run finds its results, and the hash of the
//! programs that it starts.
//!
//! The key of a step that starts programs reads what they get and what the step takes from them, so that two steps
//! of one key and one hash of programs give the same results, as far as the programs depend
//! on nothing else. It is the SHA-256 of `"R8SK"` and, in the conventions of
//! [`super::Form`], where a list is its count and its items:
//!
//! | Part | Written |
//! |---|---|
//! | the standard input | 0; or 1 and the digest of the file, whose name no program sees |
//! | the commands | a list: the program's name, its arguments, its variables, each a name and a value, and the names of the variables that it is handed |
//! | the inputs | a list: the place, then 0, the digest of a file, and its secondary files, each an ending and a digest; or 1 and the digest of a directory |
//! | the results | as the declaration's digest writes them ([`super::workflow`]) |
//!
//! The variables of a command and the names that it is handed stand in the order of their
//! names, since a program sees no order of them.
//!
//! The key leaves out the names of the step and of the workflow, each absolute path, and each
//! time, of which no program learns anything through R8. It also leaves out what a program can
//! learn from elsewhere, so that a caller states these limits to the user: the values of the
//! variables that a step hands over, those of `PATH`, `HOME`, and the folder of temporary
//! files, and each file that no input names.
//!
//! A step that calls one of r8's functions of tables has one key, the SHA-256 of `"R8SF"` and:
//!
//! | Part | Written |
//! |---|---|
//! | the build of r8: the version of a release, or its commit | a string |
//! | the function | its qualified name |
//! | the settings | a list: the name and the value of each that can change a result |
//! | the arguments | a list: the name of the parameter, then 0 and a constant of the call; 1 and a literal, the value of a parameter or of a step; 2, the name of a file, its digest, and the optional digest of its descriptor; or 3 and the key of the step that made a table |
//!
//! The key of a table is its origin: it reads the key of the step that made the table, and no
//! cell, so that it is known before the table is computed and holds nothing of a sensitive
//! column. The settings and the arguments stand in the order of their names, and a parameter
//! that changes no result stays out ([`crate::registry::changes_result()`]).
//!
//! The hash of the programs is the SHA-256 of `"R8SP"`, the digests of the files of the
//! programs in the order of the pipe, and the library paths, each a name and a value, in the
//! order of their names.

use super::{Digest, Form, Strip};
use crate::file_value::{OwnedDirectory, OwnedFile};
use crate::ir::{Constant, Literal, ProgramResult};
use crate::name::QualifiedName;

/// What the programs of a step get, and what the step takes from them. No part of it holds the
/// value of a sensitive parameter: a step that gets one has no key.
#[derive(Debug, Clone, Copy)]
pub struct StepParts<'a> {
    /// The digest of the file that the first program reads as its standard input.
    pub stdin: Option<Digest>,
    /// The commands, in the order of the pipe.
    pub commands: &'a [CommandParts<'a>],
    /// The files and the directories that the arguments name, in order.
    pub inputs: &'a [PlacedInput<'a>],
    /// The results.
    pub result: &'a ProgramResult,
}

/// What one program of a step gets.
#[derive(Debug, Clone, Copy)]
pub struct CommandParts<'a> {
    /// The program's name, as the call writes it.
    pub program: &'a str,
    /// The arguments, as the program receives them.
    pub arguments: &'a [String],
    /// The variables that the call sets, and those by which the user's environment sets the
    /// language, `LANG`, `LANGUAGE`, and each `LC_*`, where the call sets no other value.
    pub variables: &'a [(String, String)],
    /// The names of the user's variables that the call hands over.
    pub pass_env: &'a [Box<str>],
}

/// An input at the place where the programs find it.
#[derive(Debug, Clone, Copy)]
pub struct PlacedInput<'a> {
    /// The path by which a program names it, such as `../inputs/1/reads.bam`. A program can
    /// write it into its result.
    pub place: &'a str,
    /// The file or the directory.
    pub content: InputContent<'a>,
}

/// The contents of an input.
#[derive(Debug, Clone, Copy)]
pub enum InputContent<'a> {
    /// A file, with its secondary files.
    File(&'a OwnedFile),
    /// A directory.
    Directory(&'a OwnedDirectory),
}

/// `parts -> key`: the key of the step.
pub fn step_key(parts: &StepParts<'_>) -> Digest {
    Digest::of(&step_key_preimage(parts))
}

/// The bytes that [`step_key()`] hashes.
pub fn step_key_preimage(parts: &StepParts<'_>) -> Vec<u8> {
    let StepParts {
        stdin,
        commands,
        inputs,
        result,
    } = parts;
    let mut w = Form::new(b"R8SK", Strip::Declaration);
    w.option(stdin.as_ref(), Form::put_digest);
    w.seq(commands, |w, command| {
        let CommandParts {
            program,
            arguments,
            variables,
            pass_env,
        } = command;
        w.str(program);
        w.strs(arguments);
        w.by_name(variables);
        let mut names: Vec<&str> = pass_env.iter().map(|n| &**n).collect();
        names.sort_unstable();
        w.strs(&names);
    });
    w.seq(inputs, |w, input| {
        w.str(input.place);
        match input.content {
            InputContent::File(file) => {
                w.u8(0);
                w.put_digest(&file.contents().digest);
                w.seq(file.secondary_files(), |w, (ending, contents)| {
                    w.str(ending);
                    w.put_digest(&contents.digest);
                });
            }
            InputContent::Directory(directory) => {
                w.u8(1);
                w.put_digest(&directory.digest());
            }
        }
    });
    w.program_result(result);
    w.into_bytes()
}

/// `(digests of the programs' files, library paths) -> hash`: what can change a result while
/// the key stays. The programs stand in the order of the pipe.
pub fn programs_hash(programs: &[Digest], library_paths: &[(String, String)]) -> Digest {
    let mut w = Form::new(b"R8SP", Strip::Declaration);
    w.seq(programs, Form::put_digest);
    w.by_name(library_paths);
    w.digest()
}

/// What a step that calls one of r8's functions of tables gets. No part of it holds a sensitive
/// value.
#[derive(Debug, Clone, Copy)]
pub struct FunctionParts<'a> {
    /// The build of r8 that computes the table: the version of a release, or its commit.
    pub build: &'a str,
    /// The function.
    pub function: &'a QualifiedName,
    /// The settings that can change a result, by name.
    pub settings: &'a [(String, String)],
    /// The arguments, each with the name of its parameter.
    pub arguments: &'a [(&'a str, FunctionArgument<'a>)],
}

/// An argument of a function of tables.
#[derive(Debug, Clone, Copy)]
pub enum FunctionArgument<'a> {
    /// A constant of the call.
    Constant(&'a Constant),
    /// The value of a parameter or of a step.
    Value(&'a Literal),
    /// A file that the function reads.
    File {
        /// Its name, whose ending can state its format and its compression.
        name: &'a str,
        /// The digest of its contents.
        digest: Digest,
        /// The digest of the file that describes it, where the read takes one.
        descriptor: Option<Digest>,
    },
    /// A table that the step of this key made.
    Made(Digest),
}

/// `parts -> key`: the key of the step, which is the origin of its table.
pub fn function_key(parts: &FunctionParts<'_>) -> Digest {
    Digest::of(&function_key_preimage(parts))
}

/// The bytes that [`function_key()`] hashes.
pub fn function_key_preimage(parts: &FunctionParts<'_>) -> Vec<u8> {
    let FunctionParts {
        build,
        function,
        settings,
        arguments,
    } = parts;
    let mut w = Form::new(b"R8SF", Strip::Declaration);
    w.str(build);
    w.str(&function.to_string());
    w.by_name(settings);
    let mut arguments: Vec<_> = arguments.iter().collect();
    arguments.sort_by_key(|(name, _)| *name);
    w.seq(&arguments, |w, (name, argument)| {
        w.str(name);
        match argument {
            FunctionArgument::Constant(c) => {
                w.u8(0);
                w.constant(c);
            }
            FunctionArgument::Value(l) => {
                w.u8(1);
                w.literal(l);
            }
            FunctionArgument::File {
                name,
                digest,
                descriptor,
            } => {
                w.u8(2);
                w.str(name);
                w.put_digest(digest);
                w.option(descriptor.as_ref(), Form::put_digest);
            }
            FunctionArgument::Made(key) => {
                w.u8(3);
                w.put_digest(key);
            }
        }
    });
    w.into_bytes()
}

impl Form {
    /// Values by name, in the order of the names.
    fn by_name(&mut self, values: &[(String, String)]) {
        let mut values: Vec<_> = values.iter().collect();
        values.sort_unstable();
        self.seq(&values, |w, (name, value)| {
            w.str(name);
            w.str(value);
        });
    }
}

#[cfg(test)]
mod tests;
