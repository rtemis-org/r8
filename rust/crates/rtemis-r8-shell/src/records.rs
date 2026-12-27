//! The records of scripts that the command `:hash` makes: the text of a script as it was, and
//! its hash, by which r8 tells that the script has changed.

use std::io::Write;
use std::path::{Path, PathBuf};

use rtemis_r8::canonical::sha256;
use rtemis_r8::file::{NOT_A_FILE, Replacement, WriteError};
use rtemis_r8::identity::hex;

use crate::Session;
use crate::script::ScriptFile;
use crate::session::SYNTAX;

/// The folder of the user's records, one file for each script, which the user alone reads. The
/// name of a file is the SHA-256 of the script's path, so that no path is too long for it.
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
    pub fn write(&self, script: &Path, text: &str) -> std::io::Result<String> {
        let script = std::fs::canonicalize(script)?;
        let hash = hex(&sha256(text.as_bytes()));
        let place = self
            .0
            .join(hex(&sha256(script.as_os_str().as_encoded_bytes())));
        self.make()?;
        let (mut file, new) = Replacement::open(&place, true).map_err(of_file)?;
        let path = SYNTAX.string(&script.to_string_lossy());
        for_user_alone(&file)?;
        write!(file, "sha256 {hash}\npath {path}\n\n{text}")?;
        drop(file);
        new.place().map_err(of_file)?;
        Ok(hash)
    }

    /// Makes the folder, which the user alone reads.
    fn make(&self) -> std::io::Result<()> {
        let mut folder = std::fs::DirBuilder::new();
        folder.recursive(true);
        #[cfg(unix)]
        std::os::unix::fs::DirBuilderExt::mode(&mut folder, 0o700);
        folder.create(&self.0)
    }
}

/// The error of the file system that `e` holds.
fn of_file(e: WriteError) -> std::io::Error {
    std::io::Error::other(match e {
        WriteError::Io(_, why) => why,
        _ => NOT_A_FILE.to_string(),
    })
}

/// Lets the user alone read `file`. Elsewhere than on Unix, the folder of the user's data does.
fn for_user_alone(file: &std::fs::File) -> std::io::Result<()> {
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
    let hash = records
        .write(&script.place, &script.text)
        .map_err(|e| format!("r8 could not record {label}: {e}."))?;
    Ok(format!(
        "Recorded {label}, sha256 `{hash}`.\n  \
         r8 asks before it runs the whole file once a statement differs."
    ))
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
}
