//! The charts of a prompt whose terminal belongs to no editor: each a page in the user's
//! browser.
//!
//! A page is a file that its user alone can read, in a folder of the session among the
//! system's temporary files. The folder goes when the prompt ends. Where a signal ends the
//! program at once, as a closed terminal does, the next session that draws a chart removes
//! it once it is a day old.

use std::fs::{DirBuilder, OpenOptions};
use std::io::{self, IsTerminal, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::time::{Duration, Instant, SystemTime};

use rtemis_r8::chart::Chart;
use rtemis_r8_shell::chart_page;

/// How the name of a session's folder begins.
const FOLDER: &str = "r8-charts-";
/// The time that a browser has to read a page before the end of r8 removes it.
const READ: Duration = Duration::from_secs(2);
/// The time that a statement waits for the program that opens a page, whose failure it then
/// states.
const OPENED: Duration = Duration::from_secs(1);
/// The age at which the folder of a session that a signal ended is removed.
const LEFT: Duration = Duration::from_secs(24 * 60 * 60);

/// The pages of a session.
#[derive(Default)]
pub struct Pages {
    folder: Option<PathBuf>,
    count: usize,
    last: Option<Instant>,
}

impl Pages {
    /// Opens `chart` in the browser, and gives what the prompt says of it: nothing where the
    /// output is no terminal.
    pub fn show(&mut self, chart: &Chart) -> Option<String> {
        if !io::stdout().is_terminal() {
            return None;
        }
        let Some(browser) = Browser::of(|name| std::env::var(name).ok()) else {
            return Some(
                "The chart is not drawn, since r8 finds no browser here.\n  \
                 Suggestion: write it to a page with `write(\"chart.html\")`, and open the page \
                 in a browser"
                    .to_string(),
            );
        };
        let place = match self.write(&chart_page(chart)) {
            Ok(place) => place,
            Err(e) => {
                return Some(format!(
                    "The chart is not drawn, since its page could not be written: {e}.\n  \
                     Suggestion: write it to a folder of yours with `write(\"chart.html\")`"
                ));
            }
        };
        let place_text = place.display();
        Some(match browser.open(&place) {
            Err(e) => format!(
                "The browser did not open: {e}.\n  Suggestion: open the chart yourself, \
                 the file {place_text}"
            ),
            Ok(()) if self.count == 1 => format!(
                "The chart opens in your browser, from a file that r8 deletes when it ends: \
                 {place_text}\n  Suggestion: keep a chart with `write(\"chart.html\")`"
            ),
            Ok(()) => format!("The chart opens in your browser: {place_text}"),
        })
    }

    /// Writes `page` to the next file of the session.
    fn write(&mut self, page: &str) -> io::Result<PathBuf> {
        // The system or the user can have cleared the temporary files.
        let folder = match self.folder.take().filter(|f| f.is_dir()) {
            Some(folder) => folder,
            None => new_folder(&std::env::temp_dir())?,
        };
        let place = folder.join(format!("chart-{}.html", self.count + 1));
        self.folder = Some(folder);
        let mut options = OpenOptions::new();
        options.write(true).create_new(true);
        #[cfg(unix)]
        std::os::unix::fs::OpenOptionsExt::mode(&mut options, 0o600);
        options.open(&place)?.write_all(page.as_bytes())?;
        self.count += 1;
        self.last = Some(Instant::now());
        Ok(place)
    }
}

impl Drop for Pages {
    fn drop(&mut self) {
        if let Some(folder) = &self.folder {
            let since = self.last.map_or(READ, |at| at.elapsed());
            std::thread::sleep(READ.saturating_sub(since));
            let _ = std::fs::remove_dir_all(folder);
        }
    }
}

/// A new folder in `within`, which its user alone can read, after the removal of those of
/// sessions that a signal ended.
fn new_folder(within: &Path) -> io::Result<PathBuf> {
    remove_left(within, SystemTime::now());
    let mut builder = DirBuilder::new();
    #[cfg(unix)]
    std::os::unix::fs::DirBuilderExt::mode(&mut builder, 0o700);
    let mut k = 0;
    loop {
        let folder = within.join(format!("{FOLDER}{}-{k}", std::process::id()));
        match builder.create(&folder) {
            Err(e) if e.kind() == io::ErrorKind::AlreadyExists && k < 1000 => k += 1,
            made => return made.map(|()| folder),
        }
    }
}

/// Removes the folders of charts in `within` that are a day old at `now`. The system lets a
/// user remove those of the user alone.
fn remove_left(within: &Path, now: SystemTime) {
    for entry in std::fs::read_dir(within).into_iter().flatten().flatten() {
        let is_ours = entry.file_name().to_string_lossy().starts_with(FOLDER);
        // The metadata of an entry are those of a link itself, whose target stays.
        let is_old = entry.metadata().is_ok_and(|m| {
            m.is_dir()
                && (m.modified()).is_ok_and(|at| now.duration_since(at).is_ok_and(|d| d > LEFT))
        });
        if is_ours && is_old {
            let _ = std::fs::remove_dir_all(entry.path());
        }
    }
}

/// The program that opens a page, with its arguments, of which `%s` is the page.
#[derive(Debug, PartialEq)]
struct Browser(Vec<String>);

impl Browser {
    /// The browser that the environment `variable` names: the first of `BROWSER`, or else the
    /// system's own; `None` for a session over SSH, and for one of Linux without a display.
    fn of(variable: impl Fn(&str) -> Option<String>) -> Option<Browser> {
        let is_set = |name: &str| variable(name).is_some_and(|v| !v.is_empty());
        let words = |line: &str| line.split_whitespace().map(String::from).collect();
        if let Some(line) = variable("BROWSER") {
            let first = if cfg!(windows) {
                Some(&*line)
            } else {
                line.split(':').next()
            };
            let named: Vec<String> = first.map(words).unwrap_or_default();
            if !named.is_empty() {
                return Some(Browser(named));
            }
        }
        if is_set("SSH_CONNECTION") {
            return None;
        }
        Some(Browser(words(if cfg!(target_os = "macos") {
            "open"
        } else if cfg!(windows) {
            "explorer"
        } else if is_set("DISPLAY") || is_set("WAYLAND_DISPLAY") {
            "xdg-open"
        } else {
            return None;
        })))
    }

    /// The arguments of the program with `page` in the place of `%s`, or at the end.
    fn arguments(&self, page: &str) -> Vec<String> {
        let mut arguments: Vec<String> =
            self.0[1..].iter().map(|a| a.replace("%s", page)).collect();
        if !self.0.iter().any(|a| a.contains("%s")) {
            arguments.push(page.to_string());
        }
        arguments
    }

    /// Opens `page`. A browser that goes on running leaves the prompt free.
    fn open(&self, page: &Path) -> io::Result<()> {
        let program = &self.0[0];
        let mut child = Command::new(program)
            .args(self.arguments(&page.to_string_lossy()))
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .spawn()
            .map_err(|e| io::Error::new(e.kind(), format!("{program}: {e}")))?;
        let start = Instant::now();
        loop {
            match child.try_wait()? {
                // The Explorer of Windows gives 1 for a page that it opens.
                Some(status) if status.success() || cfg!(windows) => return Ok(()),
                Some(status) => return Err(io::Error::other(format!("{program}: {status}"))),
                None if start.elapsed() > OPENED => {
                    std::thread::spawn(move || child.wait());
                    return Ok(());
                }
                None => std::thread::sleep(Duration::from_millis(10)),
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn browser(variables: &[(&str, &str)]) -> Option<Browser> {
        Browser::of(|name| {
            let found = variables.iter().find(|(n, _)| *n == name);
            found.map(|(_, value)| value.to_string())
        })
    }

    #[test]
    fn the_environment_names_the_browser() {
        let named = browser(&[("BROWSER", "firefox --new-tab %s"), ("SSH_CONNECTION", "a")]);
        let named = named.expect("a browser");
        assert_eq!(named.0[0], "firefox");
        assert_eq!(named.arguments("/a b.html"), ["--new-tab", "/a b.html"]);
        let named = browser(&[("BROWSER", "w3m")]).expect("a browser");
        assert_eq!(named.arguments("a.html"), ["a.html"]);
        assert_eq!(browser(&[("BROWSER", ""), ("SSH_CONNECTION", "a")]), None);
        assert!(browser(&[("DISPLAY", ":0")]).is_some());
        assert_eq!(browser(&[]).is_none(), cfg!(target_os = "linux"));
    }

    #[test]
    fn the_pages_of_a_session_go_with_it() {
        let mut pages = Pages::default();
        let [a, b] = ["a", "b"].map(|text| pages.write(text).expect("a page"));
        assert_eq!(std::fs::read_to_string(&b).expect("a file"), "b");
        let folder = a.parent().expect("a folder").to_path_buf();
        #[cfg(unix)]
        for (place, mode) in [(&*folder, 0o700), (&*a, 0o600)] {
            use std::os::unix::fs::PermissionsExt;
            let held = std::fs::metadata(place).expect("a file").permissions();
            assert_eq!(held.mode() & 0o777, mode);
        }
        drop(pages);
        assert!(!folder.exists());
    }

    #[test]
    fn a_folder_that_a_session_left_goes_after_a_day() {
        let within = std::env::temp_dir().join(format!("r8-left-{}", std::process::id()));
        std::fs::create_dir_all(&within).expect("a folder");
        let left = new_folder(&within).expect("a folder");
        let other = within.join("other");
        std::fs::create_dir(&other).expect("a folder");
        let now = SystemTime::now();
        remove_left(&within, now);
        assert!(left.exists());
        remove_left(&within, now + LEFT + Duration::from_secs(60));
        assert!(!left.exists() && other.exists());
        std::fs::remove_dir_all(&within).expect("the folder goes");
    }
}
