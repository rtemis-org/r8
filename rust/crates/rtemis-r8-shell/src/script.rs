//! The commands `:log` and `:save`: the statements of a session's log as a text, and as
//! a file that r8 runs again.

use std::io::Write;
use std::path::{Component, Path, PathBuf};
use std::sync::Arc;

use rtemis_r8::file::{NotWritten, Replacement, WriteError};
use rtemis_r8::message::pluralize;
use rtemis_r8_lang::{SourceSpan, shown};
use rtemis_r8_parser::{Mode, Token, Tokens};

use crate::files::expanded;
use crate::log::{Entry, FileUse, Log, place_of};
use crate::refusal::unknown_name;
use crate::session::SYNTAX;
use crate::{Session, message_text};

/// The files that a session saved, each with the text that it wrote. A copy shares them.
#[derive(Debug, Clone, Default)]
pub(crate) struct Saved(Arc<Vec<(PathBuf, String)>>);

impl Saved {
    /// Whether the session saved the file at `place`, and the file holds what it wrote;
    /// `None` for a file that the session did not save.
    fn is_as_written(&self, place: &Path) -> Option<bool> {
        let (_, text) = self.0.iter().find(|(p, _)| p == place)?;
        Some(std::fs::read(place).is_ok_and(|held| held == text.as_bytes()))
    }

    fn keep(&mut self, place: PathBuf, text: String) {
        let saved = Arc::make_mut(&mut self.0);
        saved.retain(|(p, _)| *p != place);
        saved.push((place, text));
    }
}

/// A script of statements of a log.
struct Script {
    text: String,
    /// The number of paths written as seen from the directory of the save.
    moved: usize,
}

impl Log {
    /// The statements as the command `:log` prints them: each after its number, from 1,
    /// and before the numbers of those that it reads. An empty log gives a sentence that
    /// says so.
    pub fn text(&self) -> String {
        let entries = self.entries();
        if entries.is_empty() {
            return "No statement has run yet.\n  Suggestion: run one first, such as \
                    `labs = read_table(\"labs.csv\")`\n"
                .to_string();
        }
        let width = entries.len().to_string().len();
        let line = |(i, e): (usize, &Entry)| {
            let text = shown(e.text()).replace('\n', &format!("\n{:width$}  ", ""));
            let reads: Vec<_> = e.reads().iter().map(|r| (r + 1).to_string()).collect();
            let reads = match &reads[..] {
                [] => String::new(),
                reads => format!("  (reads {})", reads.join(", ")),
            };
            format!("{:>width$}  {text}{reads}\n", i + 1)
        };
        entries.iter().enumerate().map(line).collect()
    }

    /// The script of the statements at `positions`, each under a cell mark with the name
    /// that it binds, whose relative paths are those seen from the directory `now`; the
    /// error is the message of a path that the script cannot hold.
    fn script(&self, positions: &[usize], now: &Path) -> Result<Script, String> {
        let mut out = Script {
            text: String::new(),
            moved: 0,
        };
        for i in positions {
            let e = &self.entries()[*i];
            let mut text = e.text().to_string();
            let mut files: Vec<&FileUse> = e.files().iter().collect();
            files.sort_by_key(|f| std::cmp::Reverse(f.at.start));
            for f in files {
                let path = expanded(&f.path);
                if f.from == now || Path::new(&*path).is_absolute() {
                    continue;
                }
                let at = f.at.start as usize..f.at.end as usize;
                if !is_string(&text[at.clone()]) {
                    let first = e.text().lines().next().unwrap_or_default();
                    return Err(format!(
                        "The directory has changed since statement {}, `{}`, ran, and `:save` \
                         can correct only a path that is written in the call.\n  Suggestion: go \
                         back with `; cd {}`, then save",
                        i + 1,
                        shown(first),
                        f.from.display()
                    ));
                }
                text.replace_range(at, &SYNTAX.string(&seen_from(now, &f.from, &path)));
                out.moved += 1;
            }
            if !out.text.is_empty() {
                out.text.push('\n');
            }
            out.text += "# %%";
            if let Some(name) = e.name() {
                out.text.push(' ');
                out.text += name;
            }
            for part in ["\n", &text, "\n"] {
                out.text += part;
            }
        }
        Ok(out)
    }

    /// The files that a statement of `positions` read and a later statement, of `positions`
    /// or not, wrote, each with the positions of the two. A run of the script reads there
    /// what the later one wrote. A file that a statement wrote before the read is none of
    /// them: the script holds that statement too.
    fn written_after_read(&self, positions: &[usize]) -> Vec<(&str, usize, usize)> {
        let entries = self.entries();
        let writes = |i: usize, read: &FileUse| {
            let mut files = entries[i].files().iter();
            files.any(|w| w.is_written && w.place == read.place)
        };
        let mut found = Vec::new();
        for r in positions {
            for read in entries[*r].files().iter().filter(|f| !f.is_written) {
                if (0..*r).any(|i| writes(i, read)) {
                    continue;
                }
                if let Some(w) = (*r..entries.len()).rfind(|i| writes(*i, read)) {
                    found.push((&*read.path, *r, w));
                }
            }
        }
        found
    }
}

/// Whether `text` is one string and no calculation.
fn is_string(text: &str) -> bool {
    let Ok(mut tokens) = Tokens::new(text, Mode::Statements) else {
        return false;
    };
    matches!(tokens.next().0, Token::String(_)) && matches!(tokens.next().0, Token::End)
}

/// `path`, which is relative to the directory `from`, as seen from the directory `now`.
/// Both directories are whole and without links, so that `..` leaves each of their parts.
fn seen_from(now: &Path, from: &Path, path: &str) -> String {
    let mut whole = from.to_path_buf();
    let mut rest = Path::new(path).components().peekable();
    while let Some(c) = rest.next_if(|c| matches!(c, Component::ParentDir | Component::CurDir)) {
        if c == Component::ParentDir {
            whole.pop();
        }
    }
    whole.extend(rest);
    let shared = now.components().zip(whole.components());
    let shared = shared.take_while(|(a, b)| a == b).count();
    // Two drives of Windows share no part.
    if shared == 0 {
        return whole.to_string_lossy().into_owned();
    }
    let up = now.components().skip(shared).map(|_| "..".into());
    let down = whole.components().skip(shared);
    let down = down.map(|c| c.as_os_str().to_string_lossy());
    up.chain(down).collect::<Vec<_>>().join("/")
}

/// `clean.r8 high -> ("clean.r8", "high")`: the file and the rest of the arguments of
/// `:save`. A path with a space stands in quotes.
fn file_and_rest(arguments: &str) -> Option<(String, &str)> {
    let arguments = arguments.trim();
    if arguments.starts_with('"') {
        let mut tokens = Tokens::new(arguments, Mode::Statements).ok()?;
        let (Token::String(file), at) = tokens.next() else {
            return None;
        };
        return Some((file, arguments[at.end as usize..].trim()));
    }
    let end = arguments.find(char::is_whitespace);
    let (file, rest) = arguments.split_at(end.unwrap_or(arguments.len()));
    (!file.is_empty()).then(|| (file.to_string(), rest.trim()))
}

impl Session {
    /// `"clean.r8 high" -> message`: writes the statements that make the value of `high`
    /// again to the file `clean.r8`, or every statement of the log where `arguments` holds
    /// a file alone, as the command `:save` does. The message states what the file leaves
    /// out and what differs in it; `commands` is the number of commands of the system's
    /// shell that ran beside the statements. The error is the message of a refusal, which
    /// writes nothing.
    ///
    /// A file that exists is replaced only where this session saved it and it still holds
    /// what the session wrote, so that no edit of the user is lost.
    pub fn save(&mut self, arguments: &str, commands: usize) -> Result<String, String> {
        const FORM: &str = "Suggestion: write `:save clean.r8`, or `:save clean.r8 high` for the \
                            statements that `high` needs";
        let (file, name) = file_and_rest(arguments)
            .ok_or_else(|| format!("`:save` must be given a file.\n  {FORM}"))?;
        if name.contains(char::is_whitespace) {
            return Err(
                "`:save` must be given one file, in quotes where its path has a space, and at \
                 most one name.\n  Suggestion: write `:save \"my script.r8\" high`"
                    .to_string(),
            );
        }
        let label = shown(&file);
        if !file.ends_with(".r8") {
            let of = if self.get(&file).is_some() {
                &file
            } else {
                name
            };
            let line = format!(":save {} {of}", quoted(&format!("{file}.r8")));
            return Err(format!(
                "The name of `{label}` must end in .r8.\n  Suggestion: write `{}`",
                shown(line.trim_end())
            ));
        }
        let log = self.log();
        let all = log.entries().len();
        if all == 0 {
            return Err(log.text().trim_end().to_string());
        }
        let positions = match name {
            "" => (0..all).collect(),
            name => log.needed_by(name).ok_or_else(|| {
                let at = SourceSpan {
                    start: 0,
                    end: name.len() as u32,
                };
                let refused = unknown_name(name, at, false, self.names());
                let mut error = refused.failure(name).error;
                // The place in the command, which the name alone shows.
                error.detail = None;
                message_text(&error)
            })?,
        };
        let now = std::env::current_dir().unwrap_or_default();
        let script = log.script(&positions, &now)?;
        let place = place_of(&*expanded(&file));
        let is_ours = match self.saved.is_as_written(&place) {
            _ if place.symlink_metadata().is_err() => false,
            Some(true) => true,
            Some(false) => {
                return Err(format!(
                    "`{label}` was changed after this session saved it, and `:save` leaves it as \
                     it is.\n  Suggestion: save to another file"
                ));
            }
            None => {
                return Err(format!(
                    "`{label}` exists, and `:save` replaces only a file that this session \
                     saved.\n  Suggestion: save to another file"
                ));
            }
        };
        write(&place, &script.text, is_ours).map_err(|e| {
            let refused = NotWritten::of(&e, |_| label.to_string());
            message_text(&refused.record(None, SYNTAX))
        })?;

        let statements = pluralize(all as u64, "statement", "statements");
        let mut message = match positions.len() {
            n if n == all => format!("Wrote {statements} to {label}."),
            n => format!("Wrote {n} of {statements} to {label}."),
        };
        if script.moved > 0 {
            message += &format!(
                "\n  Run {label} from `{}`: the directory changed in this session, and {} \
                 rewritten to start there.",
                now.display(),
                pluralize(script.moved as u64, "path was", "paths were"),
            );
        }
        for i in &positions {
            let files = log.entries()[*i].files().iter();
            for f in files.filter(|f| f.is_written && !f.is_replaced && f.place.exists()) {
                message += &format!(
                    "\n  Statement {} writes `{}`, which exists: a run of {label} stops there, \
                     unless you remove the file or add `overwrite = true` to the call.",
                    i + 1,
                    shown(&f.path)
                );
            }
        }
        for (path, read, write) in log.written_after_read(&positions) {
            message += &format!(
                "\n  Statement {} read `{}`, and statement {} wrote it afterwards: a run of \
                 {label} reads the new file.",
                read + 1,
                shown(path),
                write + 1
            );
        }
        if commands > 0 {
            message += &format!(
                "\n  {} of the system's shell {} left out.",
                pluralize(commands as u64, "command", "commands"),
                if commands == 1 { "was" } else { "were" }
            );
        }
        // The links of its directory are followed once the file exists.
        self.saved.keep(place_of(place), script.text);
        Ok(message)
    }
}

/// The path `file` as `:save` reads it.
fn quoted(file: &str) -> String {
    match file.contains(char::is_whitespace) || file.starts_with('"') {
        true => SYNTAX.string(file),
        false => file.to_string(),
    }
}

/// Writes `text` to the file at `place`, whole or not at all.
fn write(place: &Path, text: &str, overwrite: bool) -> Result<(), WriteError> {
    let (mut file, new) = Replacement::open(place, overwrite)?;
    file.write_all(text.as_bytes())
        .map_err(|e| WriteError::Io(place.to_path_buf(), e.to_string()))?;
    drop(file);
    new.place().map(|_| ())
}

#[cfg(test)]
mod tests {
    use std::path::{Path, PathBuf};

    use super::{file_and_rest, seen_from};
    use crate::{Session, Transcript};

    fn run(session: &mut Session, text: &str) {
        let ran = session.run(text, &mut Transcript::default());
        ran.unwrap_or_else(|f| panic!("{text}: {}", f.error.headline));
    }

    /// An empty directory of the test `of`, which a drop removes.
    struct Directory(PathBuf);

    impl Directory {
        fn new(of: &str) -> Directory {
            let place = std::env::temp_dir().join(format!("r8-{of}-{}", std::process::id()));
            std::fs::create_dir_all(&place).expect("a directory");
            Directory(place)
        }

        fn file(&self, name: &str) -> String {
            self.0.join(name).to_str().expect("a path").to_string()
        }
    }

    impl Drop for Directory {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    #[test]
    fn the_log_numbers_statements_and_their_reads() {
        let mut session = Session::new();
        assert!(
            session
                .log()
                .text()
                .starts_with("No statement has run yet.")
        );
        run(
            &mut session,
            "cutoff = 10\nhigh = [\n  1,\n  2\n]\n@cutoff + 1",
        );
        run(&mut session, "low = @cutoff * @cutoff\n[@low, @cutoff]");
        assert_eq!(
            session.log().text(),
            "1  cutoff = 10\n2  high = [\n     1,\n     2\n   ]\n3  @cutoff + 1  (reads 1)\n\
             4  low = @cutoff * @cutoff  (reads 1)\n5  [@low, @cutoff]  (reads 1, 4)\n"
        );
    }

    /// The file of a name holds what makes its value, and gives the same value.
    #[test]
    fn a_saved_file_makes_the_value_again() {
        let place = Directory::new("save");
        let file = place.file("clean.r8");
        let mut session = Session::new();
        run(
            &mut session,
            "cutoff = 10\nhigh = @cutoff * 2\ncutoff = 20\n@high",
        );
        let message = session.save(&format!("{file} high"), 0).expect("a file");
        assert_eq!(message, format!("Wrote 2 of 4 statements to {file}."));
        let text = std::fs::read_to_string(&file).expect("the file");
        assert_eq!(
            text,
            "# %% cutoff\ncutoff = 10\n\n# %% high\nhigh = @cutoff * 2\n"
        );
        let mut again = Session::new();
        run(&mut again, &text);
        let value = |s: &Session| s.get("high").map(|v| v.text());
        assert_eq!(value(&again), value(&session));

        let message = session.save(&file, 2).expect("a file");
        let left = "2 commands of the system's shell were left out.";
        assert_eq!(message, format!("Wrote 4 statements to {file}.\n  {left}"));
        let text = std::fs::read_to_string(&file).expect("the file");
        assert!(text.ends_with("\n\n# %%\n@high\n"), "{text}");
    }

    #[test]
    fn a_file_of_the_user_is_never_replaced() {
        let place = Directory::new("kept");
        let mut session = Session::new();
        run(&mut session, "a = 1");
        let file = place.file("own.r8");
        std::fs::write(&file, "b = 2\n").expect("a file");
        let refused = session.save(&file, 0).expect_err("a refusal");
        assert!(
            refused.starts_with(&format!("`{file}` exists")),
            "{refused}"
        );
        assert_eq!(std::fs::read_to_string(&file).expect("the file"), "b = 2\n");

        let file = place.file("clean.r8");
        session.save(&file, 0).expect("a file");
        session.save(&file, 0).expect("the same file");
        std::fs::write(&file, "a = 1 # mine\n").expect("an edit");
        let refused = session.save(&file, 0).expect_err("a refusal");
        assert!(refused.contains("was changed after"), "{refused}");
        assert_eq!(
            std::fs::read_to_string(&file).expect("the file"),
            "a = 1 # mine\n"
        );
        // A file that the user removed is written again.
        std::fs::remove_file(&file).expect("the file");
        session.save(&file, 0).expect("a file");
    }

    #[test]
    fn a_wrong_save_is_refused() {
        let place = Directory::new("wrong");
        let mut session = Session::new();
        let file = place.file("clean.r8");
        let refused = |session: &mut Session, text: &str| {
            let refused = session.save(text, 0).expect_err("a refusal");
            refused.replace(&file, "clean.r8")
        };
        assert!(refused(&mut session, &file).starts_with("No statement has run yet"));
        run(&mut session, "high = 1");
        assert!(refused(&mut session, "").starts_with("`:save` must be given a file."));
        assert!(refused(&mut session, "a.r8 b c").contains("at most one name"));
        assert!(refused(&mut session, "high").ends_with("write `:save high.r8 high`"));
        assert!(refused(&mut session, "\"a b\"").ends_with("write `:save \"a b.r8\"`"));
        assert_eq!(
            refused(&mut session, &format!("{file} hihg")),
            "`hihg` must name a value that the session holds. [session_value_unknown]\n  \
             Suggestion: write `high`"
        );
        let nowhere = refused(&mut session, &place.file("none/a.r8"));
        assert!(nowhere.contains("is not written: "), "{nowhere}");
        assert!(!Path::new(&file).exists());
    }

    /// The table read is that of the file before the write.
    #[test]
    fn a_file_written_after_its_read_is_stated() {
        let place = Directory::new("written");
        let (labs, clean) = (place.file("labs.csv"), place.file("clean.r8"));
        std::fs::write(&labs, "id,crp\n1,2.5\n2,30\n").expect("a file");
        let mut session = Session::new();
        run(&mut session, &format!("labs = read_table(\"{labs}\")"));
        session.save(&clean, 0).expect("a file");
        run(
            &mut session,
            &format!("labs |> filter(crp > 10) |> write_table(\"{labs}\", overwrite = true)"),
        );
        let message = session.save(&format!("{clean} labs"), 0).expect("a file");
        let stated = format!("Statement 1 read `{labs}`, and statement 2 wrote it afterwards");
        assert!(message.contains(&stated), "{message}");
        // The write before a read is part of the script.
        run(&mut session, &format!("again = read_table(\"{labs}\")"));
        let message = session.save(&format!("{clean} again"), 0).expect("a file");
        assert_eq!(
            message.matches("wrote it afterwards").count(),
            1,
            "{message}"
        );
        // The write replaces the file, and one without `overwrite` is refused again.
        assert!(!message.contains("stops there"), "{message}");
        run(
            &mut session,
            &format!("labs |> write_table(\"{}\")", place.file("b.csv")),
        );
        let message = session.save(&clean, 0).expect("a file");
        assert!(message.contains("Statement 4 writes"), "{message}");
    }

    #[test]
    fn a_path_is_seen_from_another_directory() {
        for (now, from, path, seen) in [
            ("/a", "/a/data", "labs.csv", "data/labs.csv"),
            ("/a/data", "/a", "labs.csv", "../labs.csv"),
            ("/a/data", "/a", "data/labs.csv", "labs.csv"),
            ("/a", "/a/data", "../labs.csv", "labs.csv"),
            ("/a/b", "/a/c/d", "./../x/../labs.csv", "../c/x/../labs.csv"),
            ("/a", "/b", "labs.csv", "../b/labs.csv"),
        ] {
            assert_eq!(seen_from(Path::new(now), Path::new(from), path), seen);
        }
    }

    #[test]
    fn a_path_with_a_space_stands_in_quotes() {
        let read = |t| file_and_rest(t).map(|(f, rest)| (f, rest.to_string()));
        let of = |f: &str, rest: &str| Some((f.to_string(), rest.to_string()));
        assert_eq!(read(" a.r8 "), of("a.r8", ""));
        assert_eq!(read("a.r8  high"), of("a.r8", "high"));
        assert_eq!(read("\"my script.r8\" high"), of("my script.r8", "high"));
        assert_eq!((read(""), read("\"a.r8")), (None, None));
    }
}
