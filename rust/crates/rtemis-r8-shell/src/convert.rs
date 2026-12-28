//! `r8 convert`, which reads a table file and writes its table to another one, in the format
//! that the name of each ends in, by the shell's own functions.

use std::ffi::OsString;
use std::path::Path;
use std::time::{Duration, Instant};

use rtemis_r8::diagnostic::progress::Progress;
use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::file::{NotWritten, WriteError};
use rtemis_r8::message::pluralize;
use rtemis_r8::problem::{R8Syntax, Syntax};
use rtemis_r8::table::owned::Worded;
use rtemis_r8::text::format_size;
use rtemis_r8_io::format::{Access, FormArguments, file_form};
use rtemis_r8_io::records::text;
use rtemis_r8_lang::{SourceSpan, marked};
use rtemis_r8_shell::{Session, Sink, Value, message_text, reading};

use crate::{print_line, print_message};

/// The files of a conversion.
pub struct Conversion {
    from: String,
    to: String,
    /// Whether the file `to` is replaced where it exists.
    overwrite: bool,
}

/// The conversion that `arguments` ask for: `labs.csv labs.parquet`, or `labs.csv` alone for
/// `labs.r8d` beside it, and the option `--overwrite` at any place; `None` for others.
pub fn asked(arguments: &[OsString]) -> Option<Conversion> {
    let (options, files): (Vec<_>, Vec<_>) = (arguments.iter().map(|a| a.to_string_lossy()))
        .partition(|a| a.starts_with('-') && a.len() > 1);
    let (from, to) = match &files[..] {
        [from] => (from, None),
        [from, to] => (from, Some(to)),
        _ => return None,
    };
    if options.iter().any(|o| o != "--overwrite") {
        return None;
    }
    let beside = || {
        let is_gzip = from.to_ascii_lowercase().ends_with(".gz");
        let whole = if is_gzip {
            &from[..from.len() - 3]
        } else {
            from
        };
        let path = Path::new(whole).with_extension("r8d");
        path.to_string_lossy().into_owned()
    };
    Some(Conversion {
        from: from.to_string(),
        to: to.map_or_else(beside, |t| t.to_string()),
        overwrite: !options.is_empty(),
    })
}

/// The messages of the read and of the write, but for the line that names the file written.
struct Messages;

impl Sink for Messages {
    fn value(&mut self, _: &Value, _: SourceSpan) {}

    fn binding(&mut self, _: &Diagnostic, _: SourceSpan) {}

    fn message(&mut self, message: &Diagnostic, _: SourceSpan) {
        if message.code != Progress::FileWritten.code() {
            print_message(message_text(message));
        }
    }
}

/// Converts the file and prints one line, or why the new file is not written: both files with
/// their sizes, the rows and columns of the table, and the time. The result is whether the new
/// file is written.
pub fn convert(c: &Conversion) -> bool {
    match converted(c) {
        Ok(line) => print_line(line),
        Err(refused) => {
            print_message(message_text(&refused));
            return false;
        }
    }
    true
}

fn converted(c: &Conversion) -> Result<String, Box<Diagnostic>> {
    // A read can take long, so that the new file is judged by its name before it.
    let is_r8d = Path::new(&c.to)
        .extension()
        .is_some_and(|e| e.eq_ignore_ascii_case("r8d"));
    if !is_r8d {
        let given = FormArguments::default();
        let form = file_form(&c.to, Access::Write, given, &|_| text(&c.to));
        form.map_err(|r| {
            let refused = Worded::refusal(*r).diagnostic(&R8Syntax);
            Box::new(for_a_command(refused, &c.to))
        })?;
    }
    let place = |file: &str| std::fs::canonicalize(file).ok();
    if place(&c.from).is_some_and(|from| place(&c.to) == Some(from)) {
        let same = WriteError::Io((&c.to).into(), "it is the file to convert".into());
        let mut refused = NotWritten::of(&same, |_| c.to.clone()).record(None, &R8Syntax);
        let other = "give the new file another name, as in `r8 convert labs.r8d labs.parquet`";
        refused.suggestions = vec![Suggestion::words(other)];
        return Err(Box::new(refused));
    }
    if !c.overwrite && Path::new(&c.to).symlink_metadata().is_ok() {
        let exists = WriteError::Exists(vec![(&c.to).into()]);
        let refused = NotWritten::of(&exists, |_| c.to.clone()).record(None, &R8Syntax);
        return Err(Box::new(for_a_command(refused, &c.to)));
    }
    let mut session = Session::new();
    let mut run = |statement: &str| -> Result<Duration, Box<Diagnostic>> {
        let start = Instant::now();
        let ran = session.run(statement, &mut Messages);
        let time = start.elapsed();
        ran.map(|()| time).map_err(|f| {
            let mut refused = f.error;
            // The statement is none of the user's.
            let detail = refused.detail.take().map(|d| {
                let own = d.replacen(&marked(statement, f.at), "", 1);
                own.trim_matches('\n').to_string()
            });
            refused.detail = detail.filter(|d| !d.is_empty());
            Box::new(for_a_command(refused, &c.from))
        })
    };
    let (name, statement) = reading(&c.from);
    let read = run(&statement)?;
    let function = if is_r8d { "write" } else { "write_table" };
    let to = R8Syntax.string(&c.to);
    let overwrite = c.overwrite;
    let write = run(&format!(
        "{name} |> {function}({to}, overwrite = {overwrite})"
    ))?;
    let Some(Value::Table(table)) = session.get(&name) else {
        unreachable!("a read gives a table");
    };
    let size = |file: &str| std::fs::metadata(file).map_or(0, |m| m.len());
    Ok(format!(
        "{} ({}) to {} ({}): {} × {} in {} ({} to read, {} to write)",
        c.from,
        format_size(size(&c.from)),
        c.to,
        format_size(size(&c.to)),
        pluralize(table.rows() as u64, "row", "rows"),
        pluralize(table.columns().len() as u64, "column", "columns"),
        seconds(read + write),
        seconds(read),
        seconds(write),
    ))
}

/// The refusal `refused` of a call as the command states it: a file that exists with the
/// option `--overwrite`, and the name of `file`, which ends in no format, with every ending
/// that the command takes.
fn for_a_command(mut refused: Diagnostic, file: &str) -> Diagnostic {
    match &*refused.code {
        "file_exists" => {
            refused.headline = refused.headline.replace("`overwrite`", "`--overwrite`");
            let option = "repeat the command with `--overwrite` to replace the file";
            refused.suggestions = vec![Suggestion::words(option)];
        }
        "format_unknown" => {
            refused.headline =
                format!("The name of `{file}` must end in .r8d, .csv, .tsv, or .parquet.");
            (refused.expected, refused.received) = (None, None);
            refused.suggestions.clear();
        }
        _ => {}
    }
    refused
}

/// `1.24 s`, or below one second `38 ms`.
fn seconds(time: Duration) -> String {
    match time.as_millis() {
        0 => "under 1 ms".to_string(),
        ms @ ..1000 => format!("{ms} ms"),
        _ => format!("{:.2} s", time.as_secs_f64()),
    }
}
