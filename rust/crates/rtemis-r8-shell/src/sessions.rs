//! The sessions of `tests/sessions`: each file holds what a user types at the
//! prompt, after `r8> ` and `  > `, and under it what the prompt prints. Lines
//! before the first prompt describe the file.
//!
//! Each file runs in a session of its own, in a directory with the files of
//! `tests/sessions/files`. `R8_UPDATE_SESSIONS=1 cargo test -p rtemis-r8-shell sessions` writes
//! what the shell prints into the files, for a review of their difference.

use std::path::Path;

use crate::{Session, Transcript, message_text};

/// `(file's text, session) -> text`: the text with the output that `session`
/// gives.
fn replayed(text: &str, session: &mut Session) -> String {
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
        out += &printed.text();
        if let Err(failure) = ran {
            out += &format!("{}\n", message_text(&failure.error));
        }
    }
    out
}

#[test]
fn each_session_prints_what_its_file_holds() {
    let directory = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/sessions");
    let update = std::env::var_os("R8_UPDATE_SESSIONS").is_some();
    let mut files = 0;
    let place = std::env::temp_dir().join(format!("r8-sessions-{}", std::process::id()));
    std::fs::create_dir_all(&place).expect("a directory");
    for entry in std::fs::read_dir(directory.join("files")).expect("the files") {
        let file = entry.expect("an entry");
        std::fs::copy(file.path(), place.join(file.file_name())).expect("a copy");
    }
    // The one test of the crate that reads a path of no root.
    std::env::set_current_dir(&place).expect("the directory");
    for entry in std::fs::read_dir(directory).expect("the directory") {
        let path = entry.expect("an entry").path();
        if path.is_dir() {
            continue;
        }
        let text = std::fs::read_to_string(&path).expect("a text");
        let found = replayed(&text, &mut Session::new());
        files += 1;
        if update {
            std::fs::write(&path, found).expect("a file that is written");
            continue;
        }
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
    std::env::set_current_dir(env!("CARGO_MANIFEST_DIR")).expect("the directory");
    std::fs::remove_dir_all(&place).expect("the copies");
    assert!(files > 0);
}

/// The output of a file is replaced, and its description and its input stay.
#[test]
fn a_replay_replaces_the_output_alone() {
    let text = "About.\n\nr8> a = [1,\n  > 2]\nold\nr8> a\nr8> # b\nolder\n";
    let found = replayed(text, &mut Session::new());
    let expected = "About.\n\nr8> a = [1,\n  > 2]\na: 2 values\nr8> a\n[1, 2]\nr8> # b\n";
    assert_eq!(found, expected);
}
