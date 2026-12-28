//! `r8 kernel install`: names r8 to Jupyter, by files in the user's own Jupyter folder.

use std::ffi::OsStr;
use std::io::ErrorKind;
use std::path::{Path, PathBuf};

use rtemis_r8::file::WriteError;
use rtemis_r8_shell::write_whole;
use serde_json::{Map, Value as Json, json};

/// The logo that Jupyter shows for the kernel, by the names under which it looks for one: the
/// drawing, and a picture for a page that shows no SVG.
const LOGOS: [(&str, &[u8]); 2] = [
    ("logo-svg.svg", include_bytes!("logo/logo-svg.svg")),
    ("logo-64x64.png", include_bytes!("logo/logo-64x64.png")),
];

/// Writes the file `kernel.json` that names the program to Jupyter, and the logo beside it,
/// and gives the message that says where the file is, or why one is not written.
pub fn install() -> Result<String, String> {
    let program = program().ok_or(
        "r8 must be started by its whole path here, since it could not find its own file.\n  \
         Suggestion: write the path before the command, such as \
         `/usr/local/bin/r8 kernel install`",
    )?;
    let folder = data_folder().ok_or(
        "r8 could not find your home folder, where Jupyter looks for kernels.\n  Suggestion: \
         set the variable `JUPYTER_DATA_DIR` to the folder that `jupyter --data-dir` prints, \
         and run `r8 kernel install` again",
    )?;
    install_in(&folder, &program)
}

fn install_in(folder: &Path, program: &Path) -> Result<String, String> {
    let folder = folder.join("kernels").join("r8");
    let file = folder.join("kernel.json");
    let failed_at = |file: &Path, why: &str| {
        format!(
            "r8 could not write {}: {why}.\n  Suggestion: set the variable `JUPYTER_DATA_DIR` to a \
             folder that you can write to, for r8 and for Jupyter",
            file.display()
        )
    };
    let failed = |why: &str| failed_at(&file, why);
    let program = program.to_str().ok_or_else(|| {
        format!(
            "Jupyter cannot start r8 from {}, whose name is not in Unicode.\n  Suggestion: move \
             r8 to another folder",
            program.display()
        )
    })?;
    // What a user added to the file, such as variables of the environment, stays.
    let mut of: Map<String, Json> = match std::fs::read_to_string(&file) {
        Ok(text) => serde_json::from_str(&text).map_err(|_| {
            format!(
                "{} must be a file of JSON that Jupyter can read. r8 left it as it was.\n  Suggestion: \
                 correct the file or delete it, and run `r8 kernel install` again",
                file.display()
            )
        })?,
        Err(e) if e.kind() == ErrorKind::NotFound => Map::new(),
        Err(e) => return Err(failed(&e.to_string())),
    };
    of.insert(
        "argv".into(),
        json!([program, "kernel", "{connection_file}"]),
    );
    of.entry("display_name").or_insert(json!("r8"));
    of.insert("language".into(), json!("r8"));
    of.insert("interrupt_mode".into(), json!("message"));
    let text = format!("{:#}\n", Json::Object(of));
    std::fs::create_dir_all(&folder).map_err(|e| failed(&e.to_string()))?;
    write_whole(&file, &text, true).map_err(|e| match e {
        WriteError::Io(_, why) => failed(&why),
        _ => failed("it is no file"),
    })?;
    for (name, logo) in LOGOS {
        let file = folder.join(name);
        std::fs::write(&file, logo).map_err(|e| failed_at(&file, &e.to_string()))?;
    }
    Ok(format!(
        "Jupyter has the kernel r8, which starts {program}.\nr8 wrote {}.",
        file.display()
    ))
}

/// The user's folder of Jupyter's data, as Jupyter finds it.
fn data_folder() -> Option<PathBuf> {
    let set = |name: &str| {
        Some(PathBuf::from(
            std::env::var_os(name).filter(|v| !v.is_empty())?,
        ))
    };
    let home = || std::env::home_dir().filter(|h| !h.as_os_str().is_empty());
    set("JUPYTER_DATA_DIR").or_else(|| {
        if cfg!(target_os = "macos") {
            Some(home()?.join("Library/Jupyter"))
        } else if cfg!(windows) {
            Some(set("APPDATA")?.join("jupyter"))
        } else {
            let data = set("XDG_DATA_HOME").or_else(|| Some(home()?.join(".local/share")));
            Some(data?.join("jupyter"))
        }
    })
}

/// The program as the user started it. A link stays a link, since an installer of new
/// versions moves the link and removes the file behind it.
fn program() -> Option<PathBuf> {
    let written = std::env::args_os().next();
    let paths = std::env::var_os("PATH").unwrap_or_default();
    let found = written.and_then(|written| found(&written, &paths));
    found.or_else(|| std::env::current_exe().ok())
}

/// `(written, paths) -> program`: the file that a shell starts for `written`: the path
/// itself, or the first file of that name in the folders `paths`.
fn found(written: &OsStr, paths: &OsStr) -> Option<PathBuf> {
    let path = Path::new(written);
    let of = |folder: PathBuf| {
        let file = folder.join(path);
        let with_suffix = file.with_extension(std::env::consts::EXE_EXTENSION);
        [file, with_suffix].into_iter().find(|f| f.is_file())
    };
    match path.components().count() {
        0 => None,
        1 => std::env::split_paths(paths).find_map(of),
        _ => of(PathBuf::new()),
    }
    .and_then(|f| std::path::absolute(f).ok())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// An empty folder of a test, which its drop removes.
    struct Folder(PathBuf);

    impl Folder {
        fn new(name: &str) -> Folder {
            let place = std::env::temp_dir().join(format!("r8-{name}-{}", std::process::id()));
            std::fs::create_dir_all(&place).expect("a folder");
            Folder(place)
        }
    }

    impl Drop for Folder {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    #[test]
    fn an_install_keeps_what_the_user_added() {
        let folder = Folder::new("install");
        let read = || -> Json {
            let text = std::fs::read_to_string(folder.0.join("kernels/r8/kernel.json"));
            serde_json::from_str(&text.expect("a file")).expect("JSON")
        };
        let told = install_in(&folder.0, Path::new("/old/r8")).expect("a message");
        assert!(told.contains("starts /old/r8.\n"), "{told}");
        let mut file = read();
        assert_eq!(
            file["argv"],
            json!(["/old/r8", "kernel", "{connection_file}"])
        );
        assert_eq!(file["interrupt_mode"], "message");
        for (name, logo) in LOGOS {
            let written = std::fs::read(folder.0.join("kernels/r8").join(name));
            assert_eq!(written.expect("a logo"), logo);
        }
        file["env"] = json!({"NO_COLOR": "1"});
        file["display_name"] = json!("r8 of the clinic");
        let place = folder.0.join("kernels").join("r8").join("kernel.json");
        std::fs::write(&place, file.to_string()).expect("a file");
        install_in(&folder.0, Path::new("/new/r8")).expect("a message");
        let file = read();
        assert_eq!(
            (&file["argv"][0], &file["env"]["NO_COLOR"]),
            (&json!("/new/r8"), &json!("1"))
        );
        assert_eq!(file["display_name"], "r8 of the clinic");
        for text in ["{\"env\": {\"A\": 1},", "[]", ""] {
            std::fs::write(&place, text).expect("a file");
            let refused = install_in(&folder.0, Path::new("/r8")).expect_err("a refusal");
            assert!(refused.starts_with(&*place.to_string_lossy()), "{refused}");
            assert_eq!(std::fs::read_to_string(&place).expect("a file"), text);
        }
        // A file stands where the folder must be.
        let refused = install_in(&place, Path::new("/r8")).expect_err("a refusal");
        assert!(refused.contains("`JUPYTER_DATA_DIR`"), "{refused}");
    }

    #[test]
    fn a_program_is_found_as_a_shell_finds_it() {
        let folder = Folder::new("found");
        let file = folder.0.join(format!("r8{}", std::env::consts::EXE_SUFFIX));
        std::fs::write(&file, "").expect("a file");
        let paths = std::env::join_paths([Path::new("/none"), &folder.0]).expect("paths");
        assert_eq!(found("r8".as_ref(), &paths), Some(file.clone()));
        assert_eq!(found(file.as_os_str(), "".as_ref()), Some(file));
        assert_eq!(found("r8".as_ref(), "".as_ref()), None);
        assert_eq!(found("".as_ref(), &paths), None);
    }
}
