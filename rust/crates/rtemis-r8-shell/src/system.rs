//! The system's shell at the prompt: the commands that the user types after `;`.
//!
//! A command runs in the user's own shell with the terminal, so that a pager or an
//! editor works. Its output is no value of r8.

use std::path::{Path, PathBuf};
use std::process::{Command, ExitStatus, Stdio};

use crate::{print_line, print_message};

/// The system's shell, of which `cd` changes r8's own directory.
#[derive(Default)]
pub struct System {
    /// The directory before the last `cd`, for `cd -`.
    earlier: Option<PathBuf>,
    /// The number of commands that ran, `cd` left out.
    pub commands: usize,
}

impl System {
    /// Runs the command `line`, and prints its status where it is a failure.
    /// Ctrl-C reaches the command, as each program of the terminal, and ends r8's
    /// statements alone.
    pub fn run(&mut self, line: &str) {
        let line = line.trim();
        if line.is_empty() {
            return;
        }
        let ran = match directory(line) {
            Some(to) => self.change(line, to),
            None => {
                self.commands += 1;
                shell(line).status()
            }
        };
        match ran {
            Ok(status) if status.success() => {}
            Ok(status) => print_message(failure(status)),
            Err(e) => print_message(format_args!("r8 could not run the command: {e}")),
        }
    }

    /// `cd`, whose argument `to` the shell expands, so that `~`, a variable, and
    /// quotes read as in a command.
    fn change(&mut self, line: &str, to: &str) -> std::io::Result<ExitStatus> {
        let earlier = std::env::current_dir().ok();
        let (status, target) = match (&self.earlier, to) {
            (Some(back), "-") => {
                print_line(back.display());
                (ExitStatus::default(), back.clone())
            }
            _ => {
                let print = if cfg!(windows) {
                    let rest = to
                        .strip_prefix('~')
                        .filter(|r| r.is_empty() || r.starts_with('/'));
                    match (to, rest) {
                        ("", _) => "cd /d %USERPROFILE% && cd".to_string(),
                        (_, Some(rest)) => format!("cd /d %USERPROFILE%{rest} && cd"),
                        _ => format!("cd /d {to} && cd"),
                    }
                } else {
                    format!("{line} && pwd")
                };
                let out = shell(&print).stderr(Stdio::inherit()).output()?;
                // `cd` prints a directory that it finds elsewhere, before `pwd` does.
                let text = String::from_utf8_lossy(&out.stdout);
                let last = text.lines().last().unwrap_or_default();
                (out.status, Path::new(last).to_path_buf())
            }
        };
        if status.success() {
            std::env::set_current_dir(target)?;
            self.earlier = earlier;
        }
        Ok(status)
    }
}

/// The user's shell with the command `line`.
fn shell(line: &str) -> Command {
    let (program, option) = if cfg!(windows) {
        ("cmd".into(), "/C")
    } else {
        let own = std::env::var_os("SHELL").filter(|s| !s.is_empty());
        (own.unwrap_or_else(|| "/bin/sh".into()), "-c")
    };
    let mut command = Command::new(program);
    command.args([option, line]);
    command
}

/// The argument of the command `line` where it is `cd` alone, and not the first
/// of several commands, whose directory the shell keeps to itself.
fn directory(line: &str) -> Option<&str> {
    let to = line.strip_prefix("cd")?;
    let is_alone = !to.contains([';', '&', '|', '<', '>', '\n']);
    (is_alone && (to.is_empty() || to.starts_with(char::is_whitespace))).then(|| to.trim())
}

/// The line under a command that failed.
fn failure(status: ExitStatus) -> String {
    match status.code() {
        Some(code) => format!("The command ended with status {code}."),
        // A signal, such as that of Ctrl-C, ended it.
        None => "The command was stopped.".to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_change_of_the_directory_is_cd_alone() {
        for (line, to) in [
            ("cd", Some("")),
            ("cd ~/data", Some("~/data")),
            ("cd  -", Some("-")),
            ("cd \"a b\"", Some("\"a b\"")),
            ("cdx", None),
            ("cd data && ls", None),
            ("ls", None),
        ] {
            assert_eq!(directory(line), to, "{line}");
        }
    }
}
