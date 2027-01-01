//! The sessions of `tests/sessions`: each file holds what a user types at the
//! prompt, after `r8> ` and `  > `, and under it what the prompt prints. Lines
//! before the first prompt describe the file.
//!
//! Each file runs in a session of its own, in a directory with the files of
//! `tests/sessions/files`. `R8_UPDATE_SESSIONS=1 cargo test -p rtemis-r8-shell each_session` writes
//! what the shell prints into the files, for a review of their difference.

use std::path::Path;
use std::sync::Arc;

use rtemis_r8::ir::ParamDef;
use rtemis_r8::name::QualifiedName;
use rtemis_r8_lang::{SourceSpan, format};
use rtemis_r8_parser::{Mode, Token, Tokens};

use crate::call::Takes;
use crate::files::is_carried;
use crate::help::examples;
use crate::session::SYNTAX;
use crate::{
    FileColumns, FileRead, FunctionHelp, KnownFiles, Output, Session, Transcript, Value, editing,
    files_beside, message_text,
};

/// The path `path` as a statement takes it on every system: a string of r8 reads a `\`,
/// which stands between the folders of a path of Windows, as an escape.
pub(crate) fn path_text(path: impl AsRef<Path>) -> String {
    let path = path.as_ref().to_str().expect("a path of Unicode");
    crate::files::in_statement(path).into_owned()
}

/// `text` without the words of the system in its messages, as in `: No such file or
/// directory (os error 2)`, which differ by system.
fn without_system_words(text: &str) -> String {
    let line = |line: &str| {
        let cut = line.find(" (os error ").and_then(|end| {
            let start = line[..end].rfind(": ")?;
            let after = end + line[end..].find(')')? + 1;
            Some([&line[..start], &line[after..]].concat())
        });
        cut.unwrap_or_else(|| line.to_string()) + "\n"
    };
    text.lines().map(line).collect()
}

/// A path with a backslash, which a string writes as two: between two folders on Windows,
/// and in the name of a file on another system.
#[test]
fn a_file_is_read_by_a_path_with_backslashes() {
    let place = std::env::temp_dir().join(format!("r8-backslash-{}", std::process::id()));
    let file = place.join("visits\\labs.csv");
    std::fs::create_dir_all(file.parent().expect("a folder")).expect("a folder");
    std::fs::write(&file, "id\na\nb\n").expect("a file");
    let path = file.to_str().expect("a path").replace('\\', "\\\\");
    assert!(path.contains("visits\\\\labs.csv"));
    let mut session = Session::new();
    let text = format!("labs = read_table(\"{path}\")");
    let ran = session.run(&text, &mut Transcript::default());
    std::fs::remove_dir_all(&place).expect("the folder");
    ran.unwrap_or_else(|f| panic!("{text}: {}", f.error.headline));
    assert!(matches!(session.get("labs"), Some(Value::Table(t)) if t.rows() == 2));
}

/// A path of Windows whose backslashes begin escapes names no file, and its message gives the
/// path to write.
#[test]
fn a_path_read_with_escapes_has_its_correction() {
    for (typed, suggestion) in [
        (
            r#"read_table("new\table.csv")"#,
            "write the path with `/`, \"new/table.csv\", since in a string `\\t` is a tab",
        ),
        (
            r#"read("C:\new\table.r8d")"#,
            "write the path with `/`, \"C:/new/table.r8d\", since in a string `\\n` is a line break \
             and `\\t` is a tab",
        ),
    ] {
        let ran = Session::new().run(typed, &mut Transcript::default());
        let failure = ran.expect_err(typed);
        let given = &failure.error.suggestions;
        let given: Vec<_> = given.iter().map(|s| s.text(SYNTAX)).collect();
        assert_eq!(given, [suggestion], "{typed}");
    }
}

/// The files of the current directory, which a followed text knows at once.
#[derive(Debug)]
struct Files;

impl KnownFiles for Files {
    fn folder(&self) -> &Path {
        Path::new("")
    }

    fn columns(&self, read: &FileRead) -> Option<FileColumns> {
        read.columns(64 * 1024)
    }

    fn beside(&self, typed: &str, function: &str) -> Vec<String> {
        files_beside(self.folder(), typed, function)
    }
}

/// `(file's text, session) -> text`: the text with the output that `session`
/// gives. Each error of a text that is followed without a run is that of its run,
/// and the columns of a table that it knows are those of the run. `followed` counts both.
fn replayed(text: &str, session: &mut Session, followed: &mut (usize, usize)) -> String {
    let mut follow = Session::following().with_files(Arc::new(Files));
    follow.is_of_file = false;
    let mut refused = String::new();
    let start = text.find("r8> ").expect("a line of the prompt");
    let mut out = text[..start].to_string();
    let mut lines = text[start..].lines().peekable();
    while let Some(line) = lines.next() {
        // A line of the earlier output.
        let Some(first) = line.strip_prefix("r8> ") else {
            continue;
        };
        out += &format!("{line}\n");
        let mut typed = first.to_string();
        while let Some(line) = lines.next_if(|l| l.starts_with("  > ")) {
            out += &format!("{line}\n");
            typed += "\n";
            typed += &line[4..];
        }
        let open = rtemis_r8_lang::parse(&typed).is_err_and(|e| e.is_incomplete());
        assert!(!open, "the prompt reads on after: {typed}");
        let mut printed = Transcript::default();
        let ran = session.run(&typed, &mut printed);
        let statements = rtemis_r8_lang::statements(&typed);
        let of = statements.iter().map(|s| follow.follow(s, &typed));
        let of: Vec<_> = of.collect();
        // No session holds a mistake that runs.
        assert!(of.iter().all(|f| f.warnings.is_empty()), "{typed}");
        if let Some(f) = of.into_iter().find_map(|f| f.failure) {
            let Err(run) = &ran else {
                panic!("{typed}\n{}", f.error.headline);
            };
            let shown = |f: &crate::Failure| (f.error.headline.clone(), f.at);
            assert_eq!(shown(&f), shown(run), "{typed}");
            followed.0 += 1;
        }
        // Each table that is known has the columns of the run.
        for name in follow.names() {
            if let (Some(Value::Table(a)), Some(Value::Table(b))) =
                (follow.get(name), session.get(name))
                && ran.is_ok()
            {
                assert!(
                    a.names().iter().eq(b.names().iter()),
                    "{name} after {typed}"
                );
                followed.1 += 1;
            }
        }
        out += &printed.text();
        for (output, at) in &printed.outputs {
            let Output::Message(m) = output else { continue };
            for s in &m.suggestions {
                refused += &refused_again(&typed, *at, &s.text(SYNTAX), session);
            }
        }
        if let Err(failure) = ran {
            for s in &failure.error.suggestions {
                refused += &refused_again(&typed, failure.at, &s.text(SYNTAX), session);
            }
            out += &format!("{}\n", message_text(&failure.error));
        }
    }
    assert!(
        refused.is_empty(),
        "suggestions that are refused:\n{refused}"
    );
    out
}

/// The lines that `tests/sessions` types at the prompt.
pub(crate) fn typed() -> String {
    let directory = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/sessions");
    let mut out = String::new();
    for entry in std::fs::read_dir(directory).expect("the directory") {
        let path = entry.expect("an entry").path();
        if path.extension().is_some_and(|e| e == "session") {
            let text = std::fs::read_to_string(&path).expect("a text");
            let lines = text.lines();
            for line in lines.filter(|l| l.starts_with("r8> ") || l.starts_with("  > ")) {
                out += &format!("{}\n", &line[4..]);
            }
        }
    }
    out
}

/// The lines and the parts of a line that the suggestion `hint` of a message at
/// `at` gives to write and that the session refuses, each on a line of its own:
/// a line runs alone, and a part in place of the marked part of `typed`, after
/// `labs |> `, as a condition of its rows or of those of the table that `typed`
/// begins with, or as a calculation of its rows.
fn refused_again(typed: &str, at: SourceSpan, hint: &str, session: &Session) -> String {
    let runs = |line: &str| {
        let mut session = session.clone();
        // An example names `labs`, which a session may not have read yet.
        if session.get("labs").is_none() {
            let labs = "labs = read_table(\"labs.csv\")";
            session.run(labs, &mut Transcript::default()).expect(labs);
        }
        let ran = session.run(line, &mut Transcript::default());
        // An assertion that is tested runs, whatever the rows are, and so does a condition
        // that is missing in some of them, of a table or of an array in a calculation.
        let of_rows = ["assertion_failed", "condition_missing"];
        let of_data = |e: &rtemis_r8::diagnostic::Diagnostic| {
            of_rows.contains(&&*e.code) || e.headline.contains("for every item, not missing for")
        };
        ran.map_or_else(|f| of_data(&f.error), |()| true)
    };
    let written = hint.strip_prefix("write ");
    let written = written.filter(|c| !c.starts_with('`') && rtemis_r8_lang::parse(c).is_ok());
    // Words, such as "write `filter`", have their code in backticks.
    let pieces: Vec<&str> = match hint.contains(" `") || hint.contains("(`") || hint.contains("{`")
    {
        // Code that holds a name in backticks stands without a pair around it.
        true if hint.contains(" the condition `") => {
            let code = hint.split_once(" the condition ").map(|(_, c)| c);
            code.map(|c| match c.matches('`').count() {
                2 => c.trim_matches('`'),
                _ => c,
            })
            .into_iter()
            .collect()
        }
        true if written.is_some() => written.into_iter().collect(),
        true if hint.contains(", such as summarize(") => hint
            .split_once(", such as ")
            .map(|(_, c)| c)
            .into_iter()
            .collect(),
        true => hint.split('`').skip(1).step_by(2).collect(),
        false if rtemis_r8_lang::parse(hint).is_ok() => vec![hint],
        false => Vec::new(),
    };
    let (start, end) = (at.start as usize, at.end as usize);
    let mut out = String::new();
    for piece in pieces {
        let name = piece.trim_end_matches("()");
        // A name, a mark, a part of a date's format, a file, the command of a script,
        // and a write of a file, which stays unwritten.
        if name
            .chars()
            .all(|c| c.is_alphanumeric() || "_@=|>%{".contains(c))
            || piece.ends_with(".r8h")
            || piece.starts_with(":run ")
            || piece.contains("write_table")
        {
            continue;
        }
        // A command of the prompt is no statement.
        if let Some(topic) = piece.strip_prefix(":help ") {
            session.help(topic).expect(piece);
            continue;
        }
        if [":values", ":quit"].contains(&piece)
            || piece.starts_with(';')
            || piece.starts_with(":view ")
        {
            continue;
        }
        // The mark of an argument that a name gives is under its value.
        let named = piece.split_once(" = ").map(|(n, _)| format!("{n} = "));
        let before = &typed[..start];
        let before = named
            .and_then(|n| before.strip_suffix(&*n))
            .unwrap_or(before);
        // A part that the text lacks before the mark: the type of a parameter, after its name,
        // or that of a result.
        let parameter = piece.split_once(": ").map_or("", |(n, _)| n);
        let lacks = before.strip_suffix(parameter).unwrap_or(before);
        let table = typed.split(" |> ").next().unwrap_or(typed);
        let condition = piece.split_once(" || ").or(piece.split_once(" && "));
        let condition = condition.map_or(piece, |(c, _)| c);
        let lines = [
            piece.to_string(),
            format!("{before}{piece}{}", &typed[end..]),
            format!("{lacks}{piece} {}", &typed[start..]),
            // A name that the text takes in its backticks, or a condition that
            // goes on. A text that neither changes ran before.
            match typed.contains(piece) {
                true => typed.replace(piece, &format!("`{piece}`")),
                false => typed.replace(condition, piece),
            },
            // A call whose names the text writes without the mark `@`.
            typed.replace(&piece.replace('@', ""), piece),
            format!("labs |> {piece}"),
            format!("{table} |> {piece}"),
            format!("labs |> filter({piece})"),
            format!("{table} |> filter({piece})"),
            format!("labs |> summarize({{x: {piece}}})"),
            // A function of an item, or a part of one.
            format!("map([1, 2], {piece})"),
            format!("map(labs |> select([age, crp]), {piece})"),
            format!(
                "{} |> map({piece})",
                typed.rsplit_once(" |> ").map_or("", |(t, _)| t)
            ),
            // A calculation of the strings `x`, which write numbers, dates, date-times,
            // or logicals here, or of those of a column.
            format!("labs |> set({{x: concat(crp)}}) |> set({{y: {piece}}})"),
            format!("labs |> set({{x: concat(visit)}}) |> set({{y: {piece}}})"),
            format!("labs |> set({{x: \"31/1/2026\"}}) |> set({{y: {piece}}})"),
            format!("labs |> set({{x: \"2026-01-31 10:00\"}}) |> set({{y: {piece}}})"),
            format!("labs |> set({{x: \"2026-01-31 10:00Z\"}}) |> set({{y: {piece}}})"),
            format!("labs |> set({{x: \"yes\"}}) |> set({{y: {piece}}})"),
            format!("labs |> set({{x: \"true\"}}) |> set({{y: {piece}}})"),
            format!("labs |> set({{site: \"north\"}}) |> set({{y: {piece}}})"),
            format!("labs |> set({{site: \"2026-01-31 10:00\"}}) |> set({{y: {piece}}})"),
            format!("labs |> set({{site: \"true\"}}) |> set({{y: {piece}}})"),
        ];
        if !lines.iter().any(|l| l != typed && runs(l)) {
            out += &format!("  {typed}\n    {piece}\n");
        }
    }
    out
}

#[test]
fn each_session_prints_what_its_file_holds() {
    let directory = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/sessions");
    let update = std::env::var_os("R8_UPDATE_SESSIONS").is_some();
    let (mut files, mut followed) = (0, (0, 0));
    let place = std::env::temp_dir().join(format!("r8-sessions-{}", std::process::id()));
    // A run that failed leaves its folder, and a later process can have its number.
    let _ = std::fs::remove_dir_all(&place);
    std::fs::create_dir_all(&place).expect("a directory");
    for entry in std::fs::read_dir(directory.join("files")).expect("the files") {
        let file = entry.expect("an entry");
        std::fs::copy(file.path(), place.join(file.file_name())).expect("a copy");
    }
    std::fs::create_dir_all(place.join("runs/s1")).expect("a directory");
    for (file, text) in [
        ("genome.fa", ">chr1\nACGT\n"),
        ("genome.fa.fai", "chr1\t4\t6\t4\t5\n"),
        ("runs/s1/quant.sf", "Name\tNumReads\ntp53\t12\n"),
        ("runs/s1/run.txt", "done\n"),
    ] {
        std::fs::write(place.join(file), text).expect("a file");
    }
    std::fs::write(place.join("reads.bam"), "@HD\tVN:1.6\n").expect("a file");
    // A file whose index was made before its last change.
    for (file, seconds) in [("old.fa", 2_000_000_000), ("old.fa.fai", 1_000_000_000)] {
        let made = std::fs::File::create(place.join(file)).expect("a file");
        let time = std::time::UNIX_EPOCH + std::time::Duration::from_secs(seconds);
        made.set_modified(time).expect("the time of a file");
    }
    // The one test of the crate that reads a path of no root.
    std::env::set_current_dir(&place).expect("the directory");
    // A message that states a whole path states another one in each run.
    let here = std::env::current_dir().expect("the directory");
    let here = format!("{}{}", here.display(), std::path::MAIN_SEPARATOR);
    for entry in std::fs::read_dir(directory).expect("the directory") {
        let path = entry.expect("an entry").path();
        // A build without the feature `program` writes no chart and no line for a terminal.
        let name = path.file_name().and_then(|n| n.to_str());
        let needs_program = matches!(name, Some("chart.session" | "format-shell.session"));
        if path.is_dir() || needs_program && !cfg!(feature = "program") {
            continue;
        }
        let text = std::fs::read_to_string(&path).expect("a text");
        let found = replayed(&text, &mut Session::new(), &mut followed);
        let found = found.replace(&here, "/data/study/");
        files += 1;
        if update {
            std::fs::write(&path, found).expect("a file that is written");
            continue;
        }
        let (text, found) = (without_system_words(&text), without_system_words(&found));
        let differs = text.lines().zip(found.lines()).position(|(a, b)| a != b);
        let line = differs.unwrap_or_else(|| text.lines().count().min(found.lines().count()));
        assert!(
            text == found,
            "{}:{}\n  the file: {:?}\n  the shell: {:?}",
            path.display(),
            line + 1,
            text.lines().nth(line),
            found.lines().nth(line)
        );
    }
    // The examples of the help, in a session with its tables, of which the first
    // writes the file that a session wrote.
    std::fs::remove_file("labs.r8d").expect("the file of a session");
    // Every value is there, so that the condition of each example has an answer in every row.
    let labs = std::fs::read_to_string("labs.csv").expect("a table");
    let labs = labs.replace(",,", ",5.5,").replace(",NA\n", ",47\n");
    std::fs::write("labs.csv", labs).expect("a table");
    let mut session = Session::new();
    for line in [
        "sites = read_table(\"sites.csv\")",
        "trial = read_table(\"trial.csv\")",
        "high = 10",
        "of_sites = read_table(\"labs.csv\") |> set_levels(site, [\"south\", \"north\", \"east\"])",
    ]
    .into_iter()
    .chain(examples())
    {
        // `rename_levels()` takes a categorical column, and `site` of `labs` holds texts.
        let line = &match line.contains("rename_levels(") {
            true => line.replace("labs", "of_sites"),
            false => line.to_string(),
        };
        let ran = session.run(line, &mut Transcript::default());
        ran.unwrap_or_else(|e| panic!("{line}: {}", message_text(&e.error)));
    }
    no_optional_argument_is_refused_when_it_is_left_out();
    std::env::set_current_dir(env!("CARGO_MANIFEST_DIR")).expect("the directory");
    std::fs::remove_dir_all(&place).expect("the copies");
    assert!(
        files > 0 && followed.0 > 60 && followed.1 > 200,
        "{followed:?} errors and tables without a run"
    );
}

/// Each example of the help runs without the arguments that the help calls optional, over the
/// tables of the current directory.
fn no_optional_argument_is_refused_when_it_is_left_out() {
    let mut functions = 0;
    let helps: Vec<_> = Session::new().function_helps().collect();
    for help in &helps {
        functions += 1;
        let mut session = Session::new();
        for line in [
            "labs = read_table(\"labs.csv\")",
            "sites = read_table(\"sites.csv\")",
            "trial = read_table(\"trial.csv\")",
            "high = 10",
            "of_visits = labs |> deduplicate(by = visit)",
            "of_sites = labs |> set_levels(site, [\"south\", \"north\", \"east\"])",
        ] {
            let ran = session.run(line, &mut Transcript::default());
            ran.unwrap_or_else(|e| panic!("{line}: {}", message_text(&e.error)));
        }
        for example in help.examples {
            let example = match help.function {
                "rename_levels" => example.replace("labs", "of_sites"),
                // Several rows of one visit are the points of several lines, which `group` tells
                // apart.
                "draw_line" => example.replace("labs", "of_visits"),
                // A pattern with a group in parentheses needs `group`, as the help says.
                "extract_match" => example.replace(['(', ')'], "").replace(
                    "labs |> set{number: extract_matchid, \"p[0-9]+\", group = 1}",
                    "labs |> set({number: extract_match(id, \"p[0-9]+\", group = 0)})",
                ),
                // Every column, which `each()` selects, has no mean where it holds strings.
                "each" => "labs |> select(each(crp, age))".to_string(),
                _ => example.to_string(),
            };
            let line = without_optional(&example, help);
            // `overwrite` has a default, by which a call that finds its file is refused.
            let is_writer = help.function.starts_with("write");
            for file in ["labs.r8d", "copy.csv"].iter().filter(|_| is_writer) {
                let _ = std::fs::remove_file(file);
            }
            let ran = session.run(&line, &mut Transcript::default());
            ran.unwrap_or_else(|e| panic!("{line}: {}", message_text(&e.error)));
        }
    }
    assert_eq!(functions, 111);
}

/// `example`, a statement with a call of the function of `help`, without the arguments of that
/// call that the help calls optional.
fn without_optional(example: &str, help: &FunctionHelp) -> String {
    let call = format!("{}(", help.function);
    let is_name = |c: char| c.is_alphanumeric() || c == '_';
    let mut places = example.match_indices(&call);
    let (at, _) = places
        .find(|(at, _)| !example[..*at].ends_with(is_name))
        .unwrap_or_else(|| panic!("{example}: no call of {}", help.function));
    let from = at + call.len();
    let mut tokens = Tokens::new(&example[from..], Mode::Statements).expect("the tokens");
    // The arguments, each with its name where the call gives one.
    let mut given: Vec<(Option<String>, &str)> = Vec::new();
    let (mut start, mut open, mut name, mut last) = (from, 0, None, None);
    let end = loop {
        let (token, span) = tokens.next();
        let span = from + span.start as usize..from + span.end as usize;
        if open == 0 && (token.is(",") || token.is(")")) {
            let text = example[start..span.start].trim();
            if !text.is_empty() {
                given.push((name.take(), text));
            }
            start = span.end;
        }
        match &token {
            Token::End => panic!("{example}: a call without its end"),
            t if t.is(")") && open == 0 => break span.start,
            t if ["(", "[", "{"].iter().any(|p| t.is(p)) => open += 1,
            t if [")", "]", "}"].iter().any(|p| t.is(p)) => open -= 1,
            t if t.is("=") && open == 0 => name = last.take(),
            _ => {}
        }
        last = match token {
            Token::Name(n) => Some(n),
            _ => None,
        };
    };
    // A table before `|>` is the first argument, or `data` of a chart.
    let is_piped = example[..at].trim_end().ends_with("|>");
    let has_table = help.arguments.iter().all(|a| a.name != "data");
    let mut position = usize::from(is_piped && has_table);
    let mut kept = Vec::new();
    for (name, text) in given {
        let argument = match &name {
            Some(name) => help.arguments.iter().find(|a| a.name == *name),
            None => {
                let first = help.arguments.first().filter(|a| a.is_repeated);
                let by_position = help.arguments.iter().filter(|a| !a.is_by_name_alone);
                position += 1;
                first.or_else(|| by_position.into_iter().nth(position - 1))
            }
        };
        let a = argument.unwrap_or_else(|| panic!("{example}: no argument for {text}"));
        // A program gives its result by `result` or by `stdout`, as the help says of both.
        let is_result = help.function == "program" && matches!(&*a.name, "result" | "stdout");
        if a.is_required || a.default.is_some() || is_result {
            kept.push(text);
        }
    }
    format!("{}{}{}", &example[..from], kept.join(", "), &example[end..])
}

/// No output of a session names an argument of `read_table()` or `set()` that the shell
/// refuses, but for the refusal of the argument and the text that the user wrote.
#[test]
fn no_message_suggests_an_argument_that_the_shell_refuses() {
    let session = Session::new();
    let mut refused = Vec::new();
    for function in ["read_table", "set"] {
        let name = QualifiedName::parse(&format!("R8::{function}")).expect("a name");
        let (params, ..) = session.declared(&name).expect("a declaration");
        let is_read =
            |p: &&ParamDef| is_carried(function, p) && !matches!(Takes::of(p), Takes::Unread);
        refused.extend(params.iter().filter(|p| !is_read(p)).map(|p| p.name()));
    }
    assert!(refused.contains(&"recode_in") && refused.contains(&"round_to_microsecond"));
    let directory = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/sessions");
    for entry in std::fs::read_dir(directory).expect("the directory") {
        let path = entry.expect("an entry").path();
        let Ok(text) = std::fs::read_to_string(&path) else {
            continue;
        };
        let mut typed = "";
        for line in text.lines() {
            if let Some(t) = line.strip_prefix("r8> ") {
                typed = t;
            } else if !line.contains("must be left out") && !typed.contains(line.trim()) {
                let line = format!(" {line}");
                let names = |a: &&&str| {
                    [format!("`{a}`"), format!(" {a} = "), format!("`{a} = ")]
                        .iter()
                        .any(|form| line.contains(form))
                };
                assert_eq!(
                    refused.iter().find(names),
                    None,
                    "{}: {line}",
                    path.display()
                );
            }
        }
    }
}

/// The output of a file is replaced, and its description and its input stay.
#[test]
fn a_replay_replaces_the_output_alone() {
    let text = "About.\n\nr8> a = [1,\n  > 2]\nold\nr8> a\nr8> # b\nolder\n";
    let found = replayed(text, &mut Session::new(), &mut (0, 0));
    let expected = "About.\n\nr8> a = [1,\n  > 2]\na: 2 values\nr8> a\n[1, 2]\nr8> # b\n";
    assert_eq!(found, expected);
}

/// `text` with its lines joined, as it is typed at the prompt.
fn on_one_line(text: &str) -> String {
    let join = |mut out: String, line: &str| {
        let is_last = line.starts_with([')', ']', '}']);
        out.truncate(out.trim_end_matches(|c| is_last && c == ',').len());
        let is_apart = !is_last && !out.is_empty() && !out.ends_with(['(', '[', '{']);
        out + if is_apart { " " } else { "" } + line
    };
    text.lines().map(str::trim).fold(String::new(), join)
}

/// The script of the extension's page is laid out in r8's one style. The examples of
/// the help are lines to type at the prompt, with the spaces of that style, and have no
/// warning.
#[test]
fn the_examples_are_formatted() {
    for example in examples() {
        let formatted = format(example).expect(example);
        // An example of several lines, such as a workflow, stands as the formatter lays it out.
        match example.contains('\n') {
            true => assert_eq!(formatted.trim_end(), example),
            false => assert_eq!(on_one_line(&formatted), example),
        }
        // The head of a cell holds no statement.
        for s in &rtemis_r8_lang::statements(example) {
            let warnings = Session::following().follow(s, example).warnings;
            assert!(warnings.is_empty(), "{example}");
        }
    }
    let page = include_str!("../../../../editors/vscode/README.md");
    let mut scripts = page.split("```\n").filter(|t| t.starts_with("# %%"));
    let script = scripts.next().expect("a script");
    assert_eq!(format(script).as_deref(), Ok(script));
}

/// The key Enter and the closing brackets of the prompt indent as the formatter does.
#[test]
fn the_prompt_indents_as_the_formatter() {
    let laid_out = "\
high = labs |>
  filter(
    crp > @cutoff && age >= 18 && is_fasting && !is_missing(the_last_visit) ||
      site == \"Oslo\",
  ) |>
  set(
    {
      group: if age >= 65 {
        \"older\"
      } else {
        \"younger, or without a date of birth in the table of the visits\"
      },
      middle: mean(
        crp_at_the_first_visit_of_the_patient,
        crp_at_the_second_visit_of_the_patient
      ),
    },
    unit = {
      crp: \"mg/L\",
    },
  )
is_high = crp_at_the_first_visit_of_the_patient > 10 &&
  crp_at_the_second_visit_of_the_patient > 10
";
    assert_eq!(format(laid_out).as_deref(), Ok(laid_out));
    let mut typed = String::new();
    for line in laid_out.split_inclusive('\n') {
        let words = line.trim();
        if words.starts_with([')', ']', '}']) {
            let step = editing::step_of_closer(&typed, typed.len());
            typed.truncate(typed.len() - step);
        }
        typed += words;
        typed += &editing::new_line(&typed, typed.len()).0;
    }
    assert_eq!(typed, laid_out);
}

#[test]
fn a_table_prints_with_plots_where_the_command_says_so() {
    let mut session = Session::new();
    let off = Ok("Tables print without plots.".to_string());
    assert_eq!(
        (session.set_plots(""), session.plots()),
        (off.clone(), false)
    );
    let on = session.set_plots("on");
    assert_eq!((session.set_plots(""), session.plots()), (on, true));
    let refused = session.set_plots("yes").expect_err("a refusal");
    assert!(refused.contains("not `yes`") && session.plots());
    assert_eq!((session.set_plots("off"), session.plots()), (off, false));
}
