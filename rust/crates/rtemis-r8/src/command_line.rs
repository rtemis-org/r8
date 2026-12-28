//! A command of the system shell, or a pipe of several, as a step of a workflow: the calls of
//! `program()` that do the same, for the answer to `system("...")`.
//!
//! [`read()`] opens no file and starts nothing, so that every host gives one answer. A part
//! that r8 has no form for is refused at its place ([`LineFault`]), and what the calls do in
//! another way than the line stands among the notes ([`LineNote`]).
//!
//! A program of a workflow works in a folder of its own, where it finds the files that a
//! parameter gives. So a word that names a file becomes a parameter of the workflow. A word
//! without quotes names a file where it has an ending, `ref.fa`, or begins with `/`, `./`,
//! `../`, or `~/`.

mod lex;
mod message;
mod shell;
#[cfg(test)]
mod tests;

use rtemis_r8_parser::SourceSpan;

use crate::ir::files::format_of_name;
use crate::ir::program::{is_file_name, is_variable};
use crate::ir::{
    Command, FieldPath, FieldType, Output, ProgramArgument, ProgramResult, ProgramStep,
};
use crate::name::Name;
use crate::problem::Syntax;
use crate::workflow_text::program_text;
use lex::{Sign, Token, Word, tokens};
pub(crate) use message::answer;
pub(crate) use shell::WITHHELD;
pub use shell::{ShellCommand, TerminalLine, shell_line};

/// The step that a line becomes.
#[derive(Debug, Clone, PartialEq)]
pub struct CommandLine {
    /// The programs. Where the line names no result, that of the step is a name to fill in,
    /// `"..."`.
    pub program: ProgramStep,
    /// Whether the line names the result, so that the step can take its place as it stands.
    pub has_result: bool,
    /// The parameters of the workflow that give the files of the line, in its order.
    pub parameters: Vec<LineParameter>,
    /// What the step does in another way than the line, and what a user has to look at.
    pub notes: Vec<LineNote>,
}

/// A parameter for a file of a line.
#[derive(Debug, Clone, PartialEq)]
pub struct LineParameter {
    /// The name.
    pub name: Name,
    /// [`FieldType::File`] or [`FieldType::Directory`].
    pub ty: FieldType,
    /// The word of the line.
    pub word: String,
}

/// A note on the step of a line, beside its parameters.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum LineNote {
    /// The word after this option was read as the result.
    Output {
        /// `-o` or `--output`.
        option: String,
        /// The name of the file.
        name: String,
    },
    /// The folder of this word was left out of the name of a result.
    Folder(String),
    /// This word in quotes was read as a text, and reads as the name of a file.
    Quoted(String),
    /// `2>` was left out.
    Errors,
    /// A failure of any program of a pipe counts.
    Pipe,
}

/// The refusal of a part of a line.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LineFault {
    /// What the part is.
    pub kind: LineFaultKind,
    /// Its place in the line.
    pub at: SourceSpan,
}

/// A part of a line that r8 has no form for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum LineFaultKind {
    /// A second command after `&&`, `;`, or the end of a line, where the first one has a form.
    Several,
    /// No program where one must stand.
    NoProgram,
    /// No file after `>` or `<`.
    NoFile,
    /// A quote or a backslash without its end.
    Unclosed,
    /// `$NAME`.
    Variable,
    /// `$(...)` or backticks.
    Substitution,
    /// `*`, `?`, or `[...]` in a word.
    Glob,
    /// `{a,b}`.
    Braces,
    /// `~name`.
    Home,
    /// The errors joined to the output, `2>&1`.
    ErrorsJoined,
    /// `>>`.
    Append,
    /// Another construct of the shell's language: `||`, `&`, parentheses, `for`, `<<`,
    /// `<(...)`, and a redirection of another number than 1 and 2.
    Script,
    /// `cd` or `mkdir`, which prepare a folder.
    Folder,
    /// A command that prepares the shell, such as `module`, or a variable set for no program.
    Setup,
    /// A program by its path.
    Path,
    /// A file joined with other text in one word, `--ref=ref.fa`.
    Joined,
    /// The variable `PATH`.
    SearchPath,
    /// A variable set twice for one program.
    VariableRepeated,
    /// `<` at a program that reads from a pipe, or a second one.
    Input,
    /// An output of a program whose output the next one reads.
    EarlierOutput,
    /// A second output of one step.
    SecondOutput,
    /// The name of a result that no file can have.
    OutputName,
}

/// `line -> step`: the calls of `program()` that do what `line` does in sh, bash, or zsh, or
/// the refusal of its first part that r8 has no form for.
pub fn read(line: &str) -> Result<CommandLine, LineFault> {
    let is_end = |t: &Token| matches!(t, Token::Sign(Sign::End, _));
    let tokens = tokens(line)?;
    let mut commands = tokens.split(is_end).filter(|c| !c.is_empty());
    let whole = SourceSpan {
        start: 0,
        end: line.len() as u32,
    };
    let first = Reader::default().step(commands.next().unwrap_or_default(), whole)?;
    match commands.flatten().next() {
        Some(Token::Word(Word { span, .. }) | Token::Sign(_, span)) => {
            Err(fault(LineFaultKind::Several, *span))
        }
        None => Ok(first),
    }
}

impl CommandLine {
    /// `syntax -> text`: the step as code of a workflow's body.
    pub fn code(&self, s: &dyn Syntax) -> String {
        program_text(&self.program, s)
    }
}

fn fault(kind: LineFaultKind, at: SourceSpan) -> LineFault {
    LineFault { kind, at }
}

/// The words that begin a construct of the shell's language.
const KEYWORDS: [&str; 14] = [
    "if", "then", "for", "while", "until", "case", "select", "function", "do", "done", "{", "}",
    "!", "[[",
];

/// The commands that prepare the shell in which the next ones run.
const SETUP: [&str; 12] = [
    "module", "ml", "export", "source", ".", "set", "unset", "eval", "exec", "alias", "ulimit",
    "umask",
];

#[derive(Default)]
struct Reader {
    parameters: Vec<LineParameter>,
    notes: Vec<LineNote>,
}

impl Reader {
    fn note(&mut self, note: LineNote) {
        if !self.notes.contains(&note) {
            self.notes.push(note);
        }
    }

    /// The step of the pipe `tokens`, which stands at `whole`.
    fn step(mut self, tokens: &[Token], whole: SourceSpan) -> Result<CommandLine, LineFault> {
        let mut commands = Vec::new();
        let mut stdin = None;
        let mut found: Option<ProgramResult> = None;
        let mut place = whole;
        let mut rest = tokens.iter().cloned();
        let mut is_piped = true;
        while is_piped {
            is_piped = false;
            let mut words: Vec<Word> = Vec::new();
            let mut signs: Vec<(Sign, SourceSpan, Word)> = Vec::new();
            while let Some(token) = rest.next() {
                match token {
                    Token::Word(w) => words.push(w),
                    Token::Sign(Sign::Pipe, span) => {
                        (is_piped, place) = (true, span);
                        self.note(LineNote::Pipe);
                        break;
                    }
                    Token::Sign(sign, span) => match rest.next() {
                        Some(Token::Word(w)) => signs.push((sign, span, w)),
                        _ => return Err(fault(LineFaultKind::NoFile, span)),
                    },
                }
            }
            let first = commands.is_empty();
            commands.push(self.command(words, place, is_piped, &mut found)?);
            for (sign, span, word) in signs {
                let is_nothing = word.text == "/dev/null";
                match sign {
                    Sign::Errors => self.note(LineNote::Errors),
                    Sign::Input if !first || stdin.is_some() => {
                        return Err(fault(LineFaultKind::Input, span));
                    }
                    Sign::Input if !is_nothing => stdin = Some(self.file(&word, file())),
                    Sign::Output if is_piped => {
                        return Err(fault(LineFaultKind::EarlierOutput, span));
                    }
                    Sign::Output if !is_nothing => {
                        if found.is_some() {
                            return Err(fault(LineFaultKind::SecondOutput, span));
                        }
                        found = Some(ProgramResult::Printed(self.output(&word, false)?));
                    }
                    _ => {}
                }
            }
        }
        let has_result = found.is_some();
        let to_fill = || Output {
            name: "...".into(),
            ty: file(),
        };
        let result = found.unwrap_or_else(|| ProgramResult::Written(to_fill()));
        Ok(CommandLine {
            program: ProgramStep {
                stdin,
                commands,
                result,
            },
            has_result,
            parameters: self.parameters,
            notes: self.notes,
        })
    }

    /// The program that `words` start. `place` is that of a refusal where there is none.
    fn command(
        &mut self,
        words: Vec<Word>,
        place: SourceSpan,
        is_piped: bool,
        found: &mut Option<ProgramResult>,
    ) -> Result<Command, LineFault> {
        use LineFaultKind as Kind;
        let mut words = words.into_iter().peekable();
        let mut env: Vec<(Box<str>, ProgramArgument)> = Vec::new();
        let mut set = None;
        while let Some((name, value)) = words.peek().and_then(assignment) {
            let mut word = words.next().expect("a word");
            if name == "PATH" {
                return Err(fault(Kind::SearchPath, word.span));
            }
            if env.iter().any(|(n, _)| **n == *name) {
                return Err(fault(Kind::VariableRepeated, word.span));
            }
            set = Some(word.span);
            word.text = value;
            env.push((name.into(), self.argument(&word)?));
        }
        env.sort_by(|a, b| a.0.cmp(&b.0));
        let Some(program) = words.next() else {
            return Err(match set {
                Some(span) => fault(Kind::Setup, span),
                None => fault(Kind::NoProgram, place),
            });
        };
        let text = program.text.as_str();
        let next = words.peek().map(|w| w.text.as_str());
        let kind = match text {
            _ if !program.is_quoted() && KEYWORDS.contains(&text) => Some(Kind::Script),
            _ if SETUP.contains(&text) => Some(Kind::Setup),
            "conda" | "mamba" if next == Some("activate") => Some(Kind::Setup),
            "cd" | "mkdir" | "pushd" | "popd" => Some(Kind::Folder),
            _ if !is_file_name(text) => Some(Kind::Path),
            _ => None,
        };
        if let Some(kind) = kind {
            return Err(fault(kind, program.span));
        }
        let mut args = Vec::new();
        while let Some(word) = words.next() {
            let option = matches!(&*word.text, "-o" | "--output") && !word.is_quoted();
            let output = words.next_if(|w| {
                let is_directory = w.text.ends_with('/');
                option && (is_directory || file_type(&w.text).is_some())
            });
            let Some(output) = output else {
                args.push(self.argument(&word)?);
                continue;
            };
            if is_piped {
                return Err(fault(Kind::EarlierOutput, output.span));
            }
            if found.is_some() {
                return Err(fault(Kind::SecondOutput, output.span));
            }
            let is_directory = matches!(
                file_type(&output.text),
                None | Some(FieldType::Directory { .. })
            );
            let result = self.output(&output, is_directory)?;
            let name = result.name.to_string();
            args.push(ProgramArgument::Text(word.text.clone().into()));
            args.push(ProgramArgument::Text(name.clone().into()));
            self.note(LineNote::Output {
                option: word.text,
                name,
            });
            *found = Some(ProgramResult::Written(result));
        }
        Ok(Command {
            program: program.text.into(),
            args,
            env,
            pass_env: Vec::new(),
        })
    }

    /// The argument that `word` is: a file of the workflow, or its text.
    fn argument(&mut self, word: &Word) -> Result<ProgramArgument, LineFault> {
        let text = &word.text;
        if word.is_quoted() {
            let of_file = |c: char| c.is_ascii_alphanumeric() || "._- ".contains(c);
            if has_ending(text) && text.chars().all(of_file) {
                self.note(LineNote::Quoted(text.clone()));
            }
            return Ok(ProgramArgument::Text(text.as_str().into()));
        }
        if let Some(ty) = file_type(text) {
            return Ok(ProgramArgument::Source(self.file(word, ty)));
        }
        let holds_file = |part: &str| file_type(part).is_some();
        if !text.contains("://") && text.split(['=', ',', ':']).any(holds_file) {
            return Err(fault(LineFaultKind::Joined, word.span));
        }
        Ok(ProgramArgument::Text(text.as_str().into()))
    }

    /// The parameter for the file `word`, of the type `ty` where it is a new one.
    fn file(&mut self, word: &Word, ty: FieldType) -> FieldPath {
        let plain = plain_word(&word.text);
        let mut parameters = self.parameters.iter();
        let known = parameters.find(|p| plain_word(&p.word) == plain);
        let name = known.map(|p| p.name.clone()).unwrap_or_else(|| {
            let name = self.name_of(&word.text);
            self.parameters.push(LineParameter {
                name: name.clone(),
                ty,
                word: word.text.clone(),
            });
            name
        });
        FieldPath::new(&[name.as_str()]).expect("a name")
    }

    /// The result that `word` names, without its folder.
    fn output(&mut self, word: &Word, is_directory: bool) -> Result<Output, LineFault> {
        let plain = plain_word(&word.text);
        let name = plain.rsplit('/').next().unwrap_or_default();
        if !is_file_name(name) {
            return Err(fault(LineFaultKind::OutputName, word.span));
        }
        if name.len() < plain.len() {
            self.note(LineNote::Folder(word.text.clone()));
        }
        let ty = if is_directory {
            directory()
        } else {
            FieldType::File {
                format: format_of_name(name).map(Into::into),
                secondary_files: [].into(),
            }
        };
        Ok(Output {
            name: name.into(),
            ty,
        })
    }

    /// A name for the file `word` that no parameter has: that of the file without its ending,
    /// `s1` of `data/s1.bam`, and with it where that is taken, `s1_bam`.
    fn name_of(&self, word: &str) -> Name {
        let plain = plain_word(word);
        let whole = plain.rsplit('/').next().unwrap_or_default();
        let whole = whole.trim_matches('.');
        let bare = whole.strip_suffix(".gz").unwrap_or(whole);
        let stem = bare.rsplit_once('.').map_or(bare, |(stem, _)| stem);
        let numbered = (2..).map(|i| format!("{stem}_{i}"));
        [stem.to_string(), whole.to_string()]
            .into_iter()
            .chain(numbered)
            .map(|text| named(&text))
            .find(|n| self.parameters.iter().all(|p| p.name != *n))
            .expect("a name that is free")
    }
}

/// `text -> name`, with `_` for each character that no name holds.
fn named(text: &str) -> Name {
    let of_name = |c: char| if c.is_ascii_alphanumeric() { c } else { '_' };
    let text: String = text.chars().map(of_name).collect();
    let text = text.trim_matches('_');
    if text.is_empty() {
        return Name::new("file").expect("a name");
    }
    Name::new(text)
        .or_else(|_| Name::new(format!("file_{text}")))
        .expect("a name")
}

/// The word by which two words of one file are equal: `./a.bam` and `a.bam`.
fn plain_word(word: &str) -> String {
    let word = word.strip_prefix("./").unwrap_or(word);
    match word.trim_end_matches('/') {
        "" => word.to_string(),
        plain => plain.to_string(),
    }
}

/// `NAME=value` as its name and its value, where the name stands without quotes.
fn assignment(word: &Word) -> Option<(String, String)> {
    let (name, value) = word.text.split_once('=')?;
    let is_plain = word.quoted_from.is_none_or(|i| i > name.len());
    (is_plain && is_variable(name)).then(|| (name.into(), value.into()))
}

fn file() -> FieldType {
    FieldType::File {
        format: None,
        secondary_files: [].into(),
    }
}

fn directory() -> FieldType {
    FieldType::Directory {
        must_contain: [].into(),
    }
}

/// `word -> type`: that of the file or the directory that `word` names, or `None` where it is
/// a text.
fn file_type(word: &str) -> Option<FieldType> {
    if word.contains("://") || word.starts_with('-') || word.starts_with("/dev/") {
        return None;
    }
    if word.rsplit('/').next().is_some_and(has_ending) {
        return Some(file());
    }
    let begins = ["/", "./", "../", "~/"].iter().any(|p| word.starts_with(p));
    (begins || matches!(word, "." | ".." | "~")).then(directory)
}

/// Whether `name` ends as the name of a file does: with a point, and letters and digits of
/// which the first is a small letter, or an ending of R. `v1.2` and `org.tool.Main` do not.
fn has_ending(name: &str) -> bool {
    let Some((stem, ending)) = name.rsplit_once('.') else {
        return false;
    };
    let is_plain = !name.contains(['=', ',', ':']) && !stem.trim_matches('.').is_empty();
    let is_known = matches!(ending, "R" | "Rmd" | "Rds" | "RDS" | "Rda" | "RData");
    let is_ending = ending.starts_with(|c: char| c.is_ascii_lowercase())
        && ending.len() <= 10
        && ending.bytes().all(|b| b.is_ascii_alphanumeric());
    is_plain && (is_known || is_ending)
}
