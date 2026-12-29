//! The commands that read scripts and run none: `r8 format`, which lays them out in r8's
//! one style, and `r8 lint`, which says what is wrong in them.

use std::ffi::OsString;
use std::path::Path;

use rtemis_r8::diagnostic::Severity;
use rtemis_r8::file::WriteError;
use rtemis_r8::message::pluralize;
use rtemis_r8_lang::{SourceSpan, marked, statements};
use rtemis_r8_shell::{Failure, Session, message_text, statements_in_prose, write_whole};

use crate::interrupt::{Ended, guarded};
use crate::{fault_text, print_line, print_message};

/// Whether `--check` stands first among `arguments`, and the files after it.
fn split(arguments: &[OsString]) -> (bool, &[OsString]) {
    match arguments {
        [first, files @ ..] if first == "--check" => (true, files),
        files => (false, files),
    }
}

/// Whether `arguments` of `r8 format` name a file, and no option but a first `--check`.
pub fn is_format(arguments: &[OsString]) -> bool {
    are_files(split(arguments).1)
}

/// Whether `arguments` name a file, and no option.
pub fn are_files(arguments: &[OsString]) -> bool {
    let is_option = |f: &OsString| f.to_string_lossy().starts_with('-');
    !arguments.is_empty() && !arguments.iter().any(is_option)
}

/// Formats the files that `arguments` name, or, with `--check` before them, says which of
/// them would change and writes none. The status is 0; 1 where a file would change; and 2
/// where one is not read, not written, or no script.
pub fn format(arguments: &[OsString]) -> u8 {
    let (is_check, files) = split(arguments);
    each(files, |file| {
        let change = format_file(file, is_check)?;
        let status = u8::from(is_check && change.is_some());
        Ok((status, change.unwrap_or_else(|| "no change".to_string())))
    })
}

/// Prints the errors and the warnings of `files`, as far as their texts tell. The status
/// is 0; 1 where there is one; and 2 where a file is not read. The warning of a statement in
/// prose alone leaves it 0, since the line may be an example.
pub fn lint(files: &[OsString]) -> u8 {
    each(files, |file| {
        let text = read(file)?;
        let text = text.strip_prefix(MARK).unwrap_or(&text);
        match guarded(|| findings(text)) {
            Ended::Whole((is_wrong, told)) => Ok((u8::from(is_wrong), told)),
            Ended::Fault(place) => Err(fault_text(&place, false)),
            Ended::Signal(_) => Err(format!("{} was not checked.", file.display())),
        }
    })
}

/// Prints what `of` gives of each of `files` after its name, or why it gives none, and
/// gives the highest status.
fn each(files: &[OsString], of: impl Fn(&Path) -> Result<(u8, String), String>) -> u8 {
    let one = |file: &OsString| match of(Path::new(file)) {
        Ok((status, told)) => {
            print_line(format_args!("{}: {told}", file.to_string_lossy()));
            status
        }
        Err(told) => {
            print_message(told);
            2
        }
    };
    files.iter().map(one).max().unwrap_or(0)
}

/// The byte-order mark that some editors write before a text.
const MARK: char = '\u{feff}';

fn read(file: &Path) -> Result<String, String> {
    let read = std::fs::read_to_string(file);
    read.map_err(|e| format!("r8 could not read {}: {e}", file.display()))
}

const NO_FINDING: &str = "no warning";

/// The count of the errors and the warnings of `text`, and each of them below it, after
/// whether one of them is more than a statement in prose.
fn findings(text: &str) -> (bool, String) {
    let mut session = Session::following();
    let mut counts = [0, 0];
    let mut told = String::new();
    let of_text = statements(text);
    let prose = statements_in_prose(text, &of_text);
    let in_prose = prose.len() as u64;
    let mut prose = prose.into_iter().peekable();
    let mut tell = |f: &Failure| {
        counts[usize::from(f.error.severity == Severity::Warning)] += 1;
        told += "\n";
        told += &message_text(&f.error);
    };
    for s in &of_text {
        let start = s.span().start;
        while let Some(f) = prose.next_if(|f| f.at.start < start) {
            tell(&f);
        }
        let followed = session.follow(s, text);
        for mut f in followed.failure.into_iter().chain(followed.warnings) {
            // The lines of the file, not those of the statement.
            let own = SourceSpan {
                start: f.at.start - start,
                end: f.at.end - start,
            };
            let statement = &text[start as usize..s.span().end as usize];
            let detail = f.error.detail.take().unwrap_or_default();
            let place = marked(text, f.at);
            f.error.detail = Some(detail.replacen(&marked(statement, own), &place, 1));
            tell(&f);
        }
    }
    prose.for_each(|f| tell(&f));
    let of = |n, one, many| (n > 0).then(|| pluralize(n, one, many));
    let [errors, warnings] = counts;
    let counts = [
        of(errors, "error", "errors"),
        of(warnings, "warning", "warnings"),
    ];
    let told = match counts.iter().flatten().count() {
        0 => NO_FINDING.to_string(),
        _ => {
            counts
                .into_iter()
                .flatten()
                .collect::<Vec<_>>()
                .join(" and ")
                + &told
        }
    };
    (errors + warnings > in_prose, told)
}

/// Formats `file`, or with `is_check` reads it alone, and gives what changes, or why the
/// file stays as it is.
fn format_file(file: &Path, is_check: bool) -> Result<Option<String>, String> {
    let name = file.display();
    let read = read(file)?;
    // The mark before the text stays.
    let text = read.strip_prefix(MARK).unwrap_or(&read);
    let new = match guarded(|| rtemis_r8_lang::format(text)) {
        Ended::Whole(Ok(new)) => new,
        Ended::Whole(Err(e)) => {
            let error = Session::new().syntax_failure(&e, text).error;
            let told = message_text(&error);
            return Err(format!(
                "{name} was not formatted: r8 cannot read it.\n{told}"
            ));
        }
        Ended::Fault(place) => return Err(fault_text(&place, false)),
        Ended::Signal(_) => return Err(format!("{name} was not formatted.")),
    };
    if new == text {
        return Ok(None);
    }
    if !is_check {
        let mark = &read[..read.len() - text.len()];
        write_whole(file, &[mark, &new].concat(), true).map_err(|e| {
            let why = match e {
                WriteError::Io(_, why) => why,
                _ => "it is no file".to_string(),
            };
            format!("r8 could not write {name}: {why}")
        })?;
    }
    let of = |text: &str| -> Vec<String> {
        let spans = statements(text).into_iter().map(|s| s.span());
        spans
            .map(|at| text[at.start as usize..at.end as usize].into())
            .collect()
    };
    let changed = of(text)
        .iter()
        .zip(of(&new))
        .filter(|(a, b)| *a != b)
        .count();
    let would = if is_check { "would change" } else { "changed" };
    Ok(Some(match changed {
        0 => format!("the lines between the statements {would}"),
        n => format!("{} {would}", pluralize(n as u64, "statement", "statements")),
    }))
}
