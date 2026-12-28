//! What the refusal of `system("...")` says to do: the call that takes the place of the line,
//! or the part of the line to change first.

use super::{CommandLine, LineFault, LineFaultKind, LineNote, LineParameter, has_ending, read};
use crate::diagnostic::call::{CallExpr, call, type_text, whole_type};
use crate::ir::FieldType;
use crate::message::in_backticks;
use crate::problem::{Syntax, and_list};

/// `(line, syntax) -> what to do`, without a period at its end; `None` for a line without a
/// command.
pub(crate) fn answer(line: &str, s: &dyn Syntax) -> Option<String> {
    let e = match read(line) {
        Ok(x) => {
            let mut text = vec![format!("write `{}` in its place", x.code(s))];
            text.extend(x.advice(s));
            return Some(text.join(". "));
        }
        Err(e) => e,
    };
    let part = &line[e.at.start as usize..e.at.end as usize];
    if e.kind == LineFaultKind::Several {
        let first = read(&line[..e.at.start as usize]).ok();
        let first = first.map(|x| format!(", the first one as `{}`", x.code(s)));
        let first = first.unwrap_or_default();
        return Some(format!("write each command as a step of its own{first}"));
    }
    // The place of a line without a command is the whole line.
    let is_empty = e.kind == LineFaultKind::NoProgram && part.len() == line.len();
    (!is_empty).then(|| e.advice(part, s))
}

impl CommandLine {
    /// The sentences that follow the call.
    fn advice(&self, s: &dyn Syntax) -> Vec<String> {
        let mut out = Vec::new();
        if !self.has_result {
            let (stdout, result) = (s.name("stdout"), s.name("result"));
            out.push(format!(
                "Give the name of the file that the program writes in place of `...`, and write {stdout} in place of {result} where the program prints its output"
            ));
        }
        let parameter = |p: &LineParameter| {
            let ty = whole_type(&p.ty).expect("a type of a file");
            let arg = s.argument(p.name.as_str(), &call("R8::arg", &[("", ty)]));
            format!("`{arg}` for `{}`", p.word)
        };
        let given: Vec<String> = self.parameters.iter().map(parameter).collect();
        if let [first, ..] = &*self.parameters {
            let text = s.call_line(&CallExpr::from(&*first.word));
            out.push(format!(
                "Add to the parameters of the workflow {}; a word that names no file is a text, as `{text}`",
                and_list(&given)
            ));
        }
        let is_file = |p: &LineParameter| matches!(p.ty, FieldType::File { .. });
        if let Some(p) = self.parameters.iter().find(|p| is_file(p)) {
            let ty = FieldType::File {
                format: None,
                secondary_files: [".bai".into()].into(),
            };
            out.push(format!(
                "Where a program also needs a file beside `{0}`, such as an index `{0}.bai`, state it in the type, as `{1}`",
                p.word,
                type_text(&ty, s)
            ));
        }
        out.extend(self.notes.iter().map(LineNote::sentence));
        out
    }
}

impl LineNote {
    fn sentence(&self) -> String {
        match self {
            LineNote::Output { option, name } => {
                format!("`{name}`, which follows `{option}`, is taken as the file that the program writes")
            }
            LineNote::Folder(word) => format!(
                "The result of `{word}` has a name without a folder, since each step runs in a new folder of its own"
            ),
            LineNote::Quoted(word) => format!(
                "`{word}` stands in quotes and was read as a text; if it is a file, make it a parameter of the workflow"
            ),
            LineNote::Errors => {
                "`2>` is left out, since the error output of each program is kept apart from its result"
                    .into()
            }
            LineNote::Pipe => {
                "The step fails where any program of the pipe fails; where a program ends with an exit code other than 0 without a failure, as `grep` does when no line matches, run it in a script that ends with `exit 0`"
                    .into()
            }
        }
    }
}

impl LineFault {
    /// What is wrong with `part`, the text at the place of the refusal, and what to write.
    fn advice(&self, part: &str, s: &dyn Syntax) -> String {
        use LineFaultKind as K;
        let program = s.call(&call("R8::program", &[]));
        let script = "write the line in a script, make the script a parameter of the workflow, and run it with `bash`";
        let (is, fix): (&str, String) = match self.kind {
            K::Several | K::NoProgram => (
                "must have a program on each side",
                "add the missing one".into(),
            ),
            K::NoFile => ("must be followed by a file", "add its name".into()),
            K::Unclosed if part == "\\" => ("must be followed by a character", "delete it".into()),
            K::Unclosed => (
                "opens a quote that does not end",
                "add the second one".into(),
            ),
            K::Variable => (
                "is a variable of the shell, which a step does not read",
                "make its value a parameter of the workflow".into(),
            ),
            K::Substitution => (
                "is the output of another command",
                "make that command a step of its own, or its output a parameter of the workflow"
                    .into(),
            ),
            K::Glob => {
                let ty = FieldType::Vec {
                    element: Box::new(super::file()),
                    min_length: None,
                    max_length: None,
                    unique: false,
                };
                let ty = whole_type(&ty).expect("a type of files");
                let arg = s.argument("files", &call("R8::arg", &[("", ty)]));
                (
                    "stands for several files",
                    format!(
                        "make them one parameter of the workflow that holds all of the files, as `{arg}`"
                    ),
                )
            }
            K::Braces => ("stands for several words", "write each word".into()),
            K::Home => (
                "begins in the home directory of another user",
                "write the whole path, from `/`".into(),
            ),
            K::ErrorsJoined => (
                "joins the error output of a program to its output, and a step keeps the two apart",
                match part {
                    "|&" => "write `|`".into(),
                    "&>" | ">&" => "write `>`".into(),
                    _ => "delete it".into(),
                },
            ),
            K::Append => (
                "adds to a file that exists, and a step writes a new file",
                "write `>`, and give the program the earlier file as an argument".into(),
            ),
            K::Script => (
                "is a part of the shell's language that no step has",
                script.into(),
            ),
            K::Folder => (
                "has no use in a step, which runs in a new folder of its own",
                "give the command that comes after it alone".into(),
            ),
            K::Setup => (
                "changes the shell for later commands, and each step starts its programs anew",
                format!("run it in the terminal before you start {}", s.host()),
            ),
            K::Path => {
                let name = part.rsplit('/').next().unwrap_or_default();
                let runs = match name.rsplit_once('.') {
                    Some((_, "py")) => "python3 ",
                    Some((_, "R")) => "Rscript ",
                    Some((_, "pl")) => "perl ",
                    _ if has_ending(name) => "bash ",
                    _ => "",
                };
                let path = if runs.is_empty() { name } else { part };
                (
                    "is a path, not the name of a program",
                    format!("write `{runs}{path}`"),
                )
            }
            K::Joined => {
                let two = part.split_once('=').map(|(a, b)| format!(", as `{a} {b}`"));
                (
                    "joins a file and other text in one word, and a step gives a program each file as a word of its own",
                    format!(
                        "write them as separate words where the program takes them{}, or {script}",
                        two.unwrap_or_default()
                    ),
                )
            }
            K::SearchPath => (
                "sets where programs are found, which a step does not change",
                format!("set it in the terminal before you start {}", s.host()),
            ),
            K::VariableRepeated => (
                "sets a variable a second time",
                "delete one of the two".into(),
            ),
            K::Input => (
                "must stand once, at the first program of a pipe",
                "delete it, or give the program the file as an argument".into(),
            ),
            K::EarlierOutput => (
                "takes the output of a program that a later one in the pipe reads",
                "end the step there, and give its result to a second step".into(),
            ),
            K::SecondOutput => ("names a second file that the step writes", script.into()),
            K::OutputName => (
                "is not the name of a file",
                "write one, such as `out.txt`".into(),
            ),
        };
        let part = in_backticks(part);
        format!("change the line first, then write it as `{program}`: {part} {is}; {fix}")
    }
}
