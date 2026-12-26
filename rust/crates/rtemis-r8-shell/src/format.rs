//! The command `r8 format`: scripts laid out in r8's one style, in place.

use std::ffi::OsString;
use std::path::Path;

use rtemis_r8::file::WriteError;
use rtemis_r8::message::pluralize;
use rtemis_r8_lang::{format, statements};
use rtemis_r8_shell::{Session, message_text, write_whole};

use crate::interrupt::{Ended, guarded};
use crate::{fault_text, print_line, print_message};

/// Whether `--check` stands first among `arguments`, and the files after it.
fn split(arguments: &[OsString]) -> (bool, &[OsString]) {
    match arguments {
        [first, files @ ..] if first == "--check" => (true, files),
        files => (false, files),
    }
}

/// Whether `arguments` name a file, and no option but a first `--check`.
pub fn is_use(arguments: &[OsString]) -> bool {
    let files = split(arguments).1;
    !files.is_empty() && !files.iter().any(|f| f.to_string_lossy().starts_with('-'))
}

/// Formats the files that `arguments` name, or, with `--check` before them, says which of
/// them would change and writes none. The status is 0; 1 where a file would change; and 2
/// where one is not read, not written, or no script.
pub fn run(arguments: &[OsString]) -> u8 {
    let (is_check, files) = split(arguments);
    let mut status = 0;
    for file in files {
        let name = file.to_string_lossy();
        match format_file(Path::new(file), is_check) {
            Ok(None) => print_line(format_args!("{name}: no change")),
            Ok(Some(change)) => {
                status = status.max(u8::from(is_check));
                print_line(format_args!("{name}: {change}"));
            }
            Err(told) => {
                status = 2;
                print_message(told);
            }
        }
    }
    status
}

/// Formats `file`, or with `is_check` reads it alone, and gives what changes, or why the
/// file stays as it is.
fn format_file(file: &Path, is_check: bool) -> Result<Option<String>, String> {
    let name = file.display();
    let read = std::fs::read_to_string(file);
    let read = read.map_err(|e| format!("r8 could not read {name}: {e}"))?;
    // Some editors write a byte-order mark before the text, which stays.
    let text = read.strip_prefix('\u{feff}').unwrap_or(&read);
    let new = match guarded(|| format(text)) {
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
