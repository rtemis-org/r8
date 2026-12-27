//! The records of scripts that the command `:hash` makes: the text of a script as it was, and
//! its hash, by which r8 tells that the script has changed.

use std::io::{self, Write};
use std::path::{Path, PathBuf};

use rtemis_r8::canonical::sha256;
use rtemis_r8::file::{NOT_A_FILE, Replacement, WriteError};
use rtemis_r8::identity::hex;
use rtemis_r8::message::pluralize;
use rtemis_r8_lang::{parse, shown};

use crate::Session;
use crate::changes::{Change, Changes, Part, changes};
use crate::script::{ScriptFile, quoted};
use crate::session::SYNTAX;

/// The folder of the user's records, one file for each script, which the user alone reads. The
/// name of a file is the SHA-256 of the script's path, so that no path is too long for it.
#[derive(Debug, Clone)]
pub(crate) struct Records(PathBuf);

impl Records {
    /// The folder `scripts` of the one that `R8_DATA_DIR` names, or else of r8's own in the
    /// user's folder of data; `None` where the user has none.
    pub fn of_user() -> Option<Records> {
        let set = |name| std::env::var_os(name).filter(|v| !v.is_empty());
        let data = set("R8_DATA_DIR").map(PathBuf::from).or_else(|| {
            let data = match cfg!(windows) {
                true => PathBuf::from(set("LOCALAPPDATA")?),
                false => std::env::home_dir()
                    .filter(|h| !h.as_os_str().is_empty())?
                    .join(".local/share"),
            };
            Some(data.join("r8"))
        });
        Some(Records(data?.join("scripts")))
    }

    /// `(script, text) -> hash`: records the text of the script at the path `script`, in place
    /// of its earlier record, and gives the hash of its bytes. The first lines of a record are
    /// the hash and the path, and the text stands after an empty line.
    pub fn write(&self, script: &Path, text: &str) -> io::Result<String> {
        let (script, place) = self.place(script)?;
        let hash = hex(&sha256(text.as_bytes()));
        self.make()?;
        let (mut file, new) = Replacement::open(&place, true).map_err(of_file)?;
        let path = SYNTAX.string(&script.to_string_lossy());
        for_user_alone(&file)?;
        write!(file, "sha256 {hash}\npath {path}\n\n{text}")?;
        drop(file);
        new.place().map_err(of_file)?;
        Ok(hash)
    }

    /// The whole path of `script`, and that of its record.
    fn place(&self, script: &Path) -> io::Result<(PathBuf, PathBuf)> {
        let script = std::fs::canonicalize(script)?;
        let name = hex(&sha256(script.as_os_str().as_encoded_bytes()));
        Ok((script, self.0.join(name)))
    }

    /// The hash and the text of the record of `script`; `None` where it has none.
    fn read(&self, script: &Path) -> io::Result<Option<(String, String)>> {
        // A pipe that a shell names as a file, `r8 <(program)`, has no path to record.
        let Ok((_, place)) = self.place(script) else {
            return Ok(None);
        };
        let held = match std::fs::read(place) {
            Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(None),
            held => String::from_utf8_lossy(&held?).into_owned(),
        };
        let (head, text) = held.split_once("\n\n").unwrap_or_default();
        let hash = head.lines().next().and_then(|l| l.strip_prefix("sha256 "));
        Ok(Some((hash.unwrap_or_default().into(), text.into())))
    }

    /// The script `file` at `place` where its text `now` differs from its record in more than
    /// comments and layout.
    fn changed(
        &self,
        file: &str,
        place: &Path,
        now: &str,
    ) -> Result<Option<ChangedScript>, String> {
        let label = shown(file);
        let read = self.read(place);
        let read = read.map_err(|e| format!("r8 could not read the record of {label}: {e}."))?;
        let Some((hash, before)) = read else {
            return Ok(None);
        };
        // A text with a syntax error runs no statement, and the run says what is wrong.
        if hash == hex(&sha256(now.as_bytes())) || parse(without_mark(now)).is_err() {
            return Ok(None);
        }
        let is_whole = hash == hex(&sha256(before.as_bytes()));
        let of = || changes(without_mark(&before), without_mark(now)).ok();
        let changes = is_whole.then(of).flatten();
        if changes.as_ref().is_some_and(Changes::is_empty) {
            return Ok(None);
        }
        Ok(Some(ChangedScript {
            file: file.into(),
            place: place.into(),
            now: now.into(),
            changes,
            records: self.clone(),
        }))
    }

    /// Makes the folder, which the user alone reads.
    fn make(&self) -> io::Result<()> {
        let mut folder = std::fs::DirBuilder::new();
        folder.recursive(true);
        #[cfg(unix)]
        std::os::unix::fs::DirBuilderExt::mode(&mut folder, 0o700);
        folder.create(&self.0)
    }
}

/// `text` without the byte-order mark that some editors write before it.
fn without_mark(text: &str) -> &str {
    text.strip_prefix('\u{feff}').unwrap_or(text)
}

/// `(file, place, text) -> changed script`: the script `file`, which stands at `place` and holds
/// `text`, where it differs from its record in more than comments and layout; `None` where it
/// has no record. The error is that of a record that is not read.
pub fn changed_script(
    file: &str,
    place: &Path,
    text: &str,
) -> Result<Option<ChangedScript>, String> {
    Records::of_user().map_or(Ok(None), |records| records.changed(file, place, text))
}

/// A script that differs from its record, which a host asks about before it runs the script.
#[derive(Debug)]
pub struct ChangedScript {
    /// The path as the user wrote it.
    file: String,
    place: PathBuf,
    now: String,
    /// What differs; `None` where the recorded text does not read.
    changes: Option<Changes>,
    records: Records,
}

impl ChangedScript {
    /// What differs: a sentence, and each statement and field of `metadata` as recorded and
    /// as it is.
    pub fn text(&self) -> String {
        self.told("")
    }

    fn told(&self, code: &str) -> String {
        let label = shown(&self.file);
        let Some(changes) = &self.changes else {
            return format!(
                "{label} has changed since `:hash` recorded it, and r8 cannot show how, since the \
                 record is damaged or of another version of r8.{code}"
            );
        };
        let (n, m) = (changes.statements.len(), changes.metadata.len());
        let mut counts = Vec::new();
        for (n, one, many) in [
            (n, "statement", "statements"),
            (m, "field of `metadata`", "fields of `metadata`"),
        ] {
            if n > 0 {
                counts.push(pluralize(n as u64, one, many));
            }
        }
        let verb = if n + m == 1 { "differs" } else { "differ" };
        let mut told = format!(
            "{label} has changed since `:hash` recorded it: {} {verb}.{code}",
            counts.join(" and ")
        );
        for change in &changes.metadata {
            let name = change.name.as_deref().unwrap_or_default();
            told += &shown_change(change, &format!("`metadata`, `{name}`"));
        }
        for change in &changes.statements {
            let of = |p: &Part| format!("Line {}", p.line);
            told += &shown_change(change, &change.now.as_ref().map_or("Removed".into(), of));
        }
        told
    }

    /// The refusal of a run in a notebook, which asks no question.
    pub fn refusal_in_notebook(&self) -> String {
        let file = quoted(&self.file);
        self.refusal(&format!("write `:hash {file}`, which records it as it is"))
    }

    /// The refusal of a run whose program has no terminal for a question.
    pub fn refusal_without_terminal(&self) -> String {
        let file = quoted(&self.file);
        self.refusal(&format!("run `r8 --allow-changed {file}`"))
    }

    fn refusal(&self, then: &str) -> String {
        format!(
            "{}\n  Suggestion: read what differs, and then {then}",
            self.told(" r8 ran no statement of it. [script_changed]")
        )
    }

    /// Records the script as it is, and says so.
    pub fn record(&self) -> Result<String, String> {
        written(&self.records, &self.file, &self.place, &self.now)
    }

    /// Removes the record of the script, and says so.
    pub fn forget(&self) -> Result<String, String> {
        let label = shown(&self.file);
        let place = self.records.place(&self.place);
        place
            .and_then(|(_, record)| std::fs::remove_file(record))
            .map_err(|e| format!("r8 could not remove the record of {label}: {e}."))?;
        Ok(format!(
            "Removed the record of {label}. r8 runs it without a question until `:hash` records it again."
        ))
    }

    /// The message of a run that the user declined.
    pub fn nothing_ran(&self) -> String {
        format!("r8 ran no statement of {}.", shown(&self.file))
    }
}

/// The lines of one change under `place`, such as "Line 3".
fn shown_change(change: &Change, place: &str) -> String {
    let lines = |label: &str, part: &Part| -> String {
        let lines = part.text.lines().enumerate();
        let line = |(i, l)| {
            let label = if i == 0 { label } else { "" };
            format!("\n    {label:<8}{}", shown(l))
                .trim_end()
                .to_string()
        };
        lines.map(line).collect()
    };
    match (&change.before, &change.now) {
        (Some(before), Some(now)) if change.is_moved => {
            format!(
                "\n  {place}, moved from line {}:{}",
                before.line,
                lines("", now)
            )
        }
        (before, now) => {
            let before = before.as_ref().map(|p| lines("before:", p));
            let now = now.as_ref().map(|p| lines("now:", p));
            let what = if before.is_none() { ", new" } else { "" };
            let (before, now) = (before.unwrap_or_default(), now.unwrap_or_default());
            format!("\n  {place}{what}:{before}{now}")
        }
    }
}

/// The error of the file system that `e` holds.
fn of_file(e: WriteError) -> io::Error {
    io::Error::other(match e {
        WriteError::Io(_, why) => why,
        _ => NOT_A_FILE.to_string(),
    })
}

/// Lets the user alone read `file`. Elsewhere than on Unix, the folder of the user's data does.
fn for_user_alone(file: &std::fs::File) -> io::Result<()> {
    #[cfg(unix)]
    file.set_permissions(std::os::unix::fs::PermissionsExt::from_mode(0o600))?;
    let _ = file;
    Ok(())
}

impl Session {
    /// `"clean.r8" -> message`: records the file `clean.r8` as it is, and states the SHA-256 of
    /// its bytes, as `shasum -a 256` gives it. The error is that of a file that is not read or
    /// of a record that is not written.
    pub fn hash_file(&self, arguments: &str) -> Result<String, String> {
        record(arguments, Records::of_user())
    }
}

fn record(arguments: &str, records: Option<Records>) -> Result<String, String> {
    let script = ScriptFile::read(arguments, ":hash")?;
    let label = &script.label;
    let records = records.ok_or_else(|| {
        format!(
            "r8 could not record {label}, since it found no folder for its records.\n  \
             Suggestion: set the environment variable `R8_DATA_DIR` to a folder, and start r8 again"
        )
    })?;
    let told = written(&records, &script.file, &script.place, &script.text)?;
    Ok(told + "\n  r8 asks before it runs the whole file once a statement differs.")
}

/// Records the text of the script `file` at `place`, and says so.
fn written(records: &Records, file: &str, place: &Path, text: &str) -> Result<String, String> {
    let label = shown(file);
    let hash = records.write(place, text);
    let hash = hash.map_err(|e| format!("r8 could not record {label}: {e}."))?;
    Ok(format!("Recorded {label}, sha256 `{hash}`."))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::script::tests::Directory;

    /// The files of the folder `records`, each its name and its text.
    fn held(records: &Path) -> Vec<(String, String)> {
        let entries = std::fs::read_dir(records).expect("a folder");
        let mut held: Vec<_> = entries
            .map(|e| e.expect("an entry").path())
            .map(|p| {
                let name = p.file_name().expect("a name").to_string_lossy().into();
                (name, std::fs::read_to_string(p).expect("a record"))
            })
            .collect();
        held.sort();
        held
    }

    #[test]
    fn a_record_holds_the_hash_the_path_and_the_text() {
        let place = Directory::new("records");
        let folder = Path::new(&place.file("data")).join("scripts");
        let record = |file: &str| record(file, Some(Records(folder.clone())));
        let script = place.file("my script.r8");
        let text = "\u{feff}a = 1\r\n\n# é\n";
        std::fs::write(&script, text).expect("a file");
        let told = record(&format!("\"{script}\"")).expect("a record");
        let hash = hex(&sha256(text.as_bytes()));
        assert!(told.starts_with("Recorded "), "{told}");
        assert!(told.contains(&format!(", sha256 `{hash}`.\n")), "{told}");
        let path = std::fs::canonicalize(&script).expect("a path");
        let path = path.to_str().expect("a path of UTF-8");
        let name = hex(&sha256(path.as_bytes()));
        let written = format!("sha256 {hash}\npath {}\n\n{text}", SYNTAX.string(path));
        assert_eq!(held(&folder), [(name.clone(), written)]);

        // The user alone reads the folder and the record, also one that takes the place of another.
        std::fs::write(&script, "a = 2\n").expect("a file");
        record(&format!("\"{script}\"")).expect("a record");
        let [(again, written)] = &held(&folder)[..] else {
            panic!("one record");
        };
        assert_eq!(again, &name);
        assert!(written.ends_with("\n\na = 2\n"), "{written}");
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = |p: &Path| std::fs::metadata(p).expect("it").permissions().mode() & 0o777;
            assert_eq!((mode(&folder), mode(&folder.join(&name))), (0o700, 0o600));
            // Another path of the file has its record.
            let link = place.file("link.r8");
            std::os::unix::fs::symlink(&script, &link).expect("a link");
            record(&link).expect("a record");
            assert_eq!(held(&folder).len(), 1);
        }
        let other = place.file("other.r8");
        std::fs::write(&other, "a = 2\n").expect("a file");
        record(&other).expect("a record");
        assert_eq!(held(&folder).len(), 2);
    }

    #[test]
    fn a_record_that_is_not_made_is_refused() {
        let place = Directory::new("no-records");
        let script = place.file("clean.r8");
        std::fs::write(&script, "a = 1\n").expect("a file");
        let refused = |file: &str, records| record(file, records).expect_err("a refusal");
        let of = |folder: &str| Some(Records(PathBuf::from(folder)));
        for wrong in ["", "a.r8 b.r8"] {
            let refused = refused(wrong, None);
            let start = "`:hash` must be given one file, in quotes where its path has a space.";
            assert!(refused.starts_with(start), "{refused}");
            assert!(refused.contains("write `:hash clean.r8`"), "{refused}");
        }
        let near = refused(&place.file("claen.r8"), None).replace('\\', "/");
        assert!(near.contains("Suggestion: write `:hash "), "{near}");
        let none = refused(&script, None);
        assert!(
            none.contains("set the environment variable `R8_DATA_DIR`"),
            "{none}"
        );
        // A file stands where the folder must.
        let refused = refused(&script, of(&script));
        assert!(refused.starts_with("r8 could not record "), "{refused}");
        assert_eq!(std::fs::read_to_string(&script).expect("it"), "a = 1\n");
    }

    #[test]
    fn a_change_is_shown_before_and_now() {
        let place = Directory::new("changed");
        let records = Records(Path::new(&place.file("data")).join("scripts"));
        let file = place.file("clean.r8");
        let write = |text: &str| std::fs::write(&file, text).expect("a file");
        let changed = |now: &str| records.changed("clean.r8", Path::new(&file), now);
        let told = |now: &str| changed(now).expect("a record").expect("a change").text();
        let before = "metadata {title: \"Labs\"}\nlow = 1\nhigh = low +\n  2\nhigh\n";
        write(before);
        assert!(changed("b").expect("no record").is_none());
        record(&file, Some(records.clone())).expect("a record");
        // The same bytes, another layout, and a text that does not read.
        let layout = "\u{feff}# why\nmetadata {title: \"Labs\"}\nlow = 1\nhigh = low + 2\nhigh";
        for same in [before, layout, "low = "] {
            assert!(changed(same).expect("a record").is_none(), "{same}");
        }
        assert_eq!(
            told("metadata {title: \"A\"}\nhigh = low +\n  3\nhigh\nlow = 1\nnew = 2"),
            "clean.r8 has changed since `:hash` recorded it: 3 statements and 1 field of `metadata` differ.\n\
             \x20 `metadata`, `title`:\n    before: \"Labs\"\n    now:    \"A\"\n\
             \x20 Line 2:\n    before: high = low +\n              2\n    now:    high = low +\n              3\n\
             \x20 Line 4, moved from line 5:\n            high\n\
             \x20 Line 6, new:\n    now:    new = 2"
        );
        let removed = "metadata {title: \"Labs\"}\nlow = 1\nhigh = low + 2";
        assert_eq!(
            told(removed),
            "clean.r8 has changed since `:hash` recorded it: 1 statement differs.\n  Removed:\n    before: high"
        );
        let refused = changed(removed).expect("a record").expect("a change");
        for (refusal, then) in [
            (
                refused.refusal_in_notebook(),
                "write `:hash clean.r8`, which records it as it is",
            ),
            (
                refused.refusal_without_terminal(),
                "run `r8 --allow-changed clean.r8`",
            ),
        ] {
            assert!(
                refusal
                    .contains("1 statement differs. r8 ran no statement of it. [script_changed]\n"),
                "{refusal}"
            );
            assert!(refusal.ends_with(then), "{refusal}");
        }

        // `yes` records the new text, and `draft` leaves no record.
        refused.record().expect("a record");
        assert!(changed(removed).expect("a record").is_none());
        assert!(changed(before).expect("a record").is_some());
        refused.forget().expect("no record");
        assert!(changed(before).expect("no record").is_none());
        assert!(refused.forget().is_err());
    }

    #[test]
    fn a_damaged_record_is_a_change_that_r8_cannot_show() {
        let place = Directory::new("damaged");
        let folder = Path::new(&place.file("data")).join("scripts");
        let records = Records(folder.clone());
        let file = place.file("clean.r8");
        std::fs::write(&file, "a = 1\n").expect("a file");
        record(&file, Some(records.clone())).expect("a record");
        let held = folder.join(&held(&folder)[0].0);
        let whole = std::fs::read_to_string(&held).expect("a record");
        for damaged in ["", "sha256", &whole.replace("a = 1", "a = 2")] {
            std::fs::write(&held, damaged).expect("a record");
            let changed = records.changed("clean.r8", Path::new(&file), "a = 3");
            let text = changed.expect("a record").expect("a change").text();
            assert!(text.contains("r8 cannot show how"), "{text}");
        }
    }
}
