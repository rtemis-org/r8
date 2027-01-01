//! The commands `:log`, `:save`, `:run`, and `:reset`: the statements of a session's log as a text,
//! and as a file that r8 runs again.

use std::io::Write;
use std::ops::Range;
use std::path::{Component, Path, PathBuf};
use std::sync::Arc;

use rtemis_r8::diagnostic::Suggestion;
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::file::{NotWritten, Replacement, WriteError};
use rtemis_r8::message::{cut_text, group_digits, pluralize};
use rtemis_r8::problem::and_list;
use rtemis_r8_lang::{SourceSpan, Statement, format, line_column, parse, shown};
use rtemis_r8_parser::{Aside, Mode, Token, Tokens, asides};

use crate::arguments::{ARGS, words_of};
use crate::block;
use crate::files::{beside, expanded, nearest_file};
use crate::log::{Entry, FileUse, Log, place_of};
use crate::output::Outdated;
use crate::records::{ChangedScript, changed_script};
use crate::refusal::unknown_name;
use crate::script_help::{asks_help, script_help};
use crate::session::SYNTAX;
use crate::{Command, Completion, Session, Sink, message_text};

/// The files that a session saved, each with the text that it wrote and the positions in the
/// log of the statements in it. A copy shares them.
#[derive(Debug, Clone, Default)]
pub(crate) struct Saved(Arc<Vec<(PathBuf, String, Vec<usize>)>>);

impl Saved {
    /// Whether the session saved the file at `place`, and the file holds what it wrote;
    /// `None` for a file that the session did not save.
    fn is_as_written(&self, place: &Path) -> Option<bool> {
        let (_, text, _) = self.0.iter().find(|(p, ..)| p == place)?;
        Some(std::fs::read(place).is_ok_and(|held| held == text.as_bytes()))
    }

    fn keep(&mut self, place: PathBuf, text: String, positions: Vec<usize>) {
        let saved = Arc::make_mut(&mut self.0);
        saved.retain(|(p, ..)| *p != place);
        saved.push((place, text, positions));
    }

    /// Whether a file has the statement at `position` of the log.
    fn holds(&self, position: usize) -> bool {
        self.0.iter().any(|(.., of)| of.contains(&position))
    }
}

/// A script of statements of a log.
struct Script {
    /// The block `args`, which stands before the statements; empty where the log has none.
    arguments: String,
    text: String,
    /// The number of paths written as seen from the directory of the save.
    moved: usize,
}

impl Entry {
    /// The statement with each path as `written` gives it, where it gives one, and the number
    /// of those; the error is a file whose path the call takes from a name or a calculation,
    /// which no text can take the place of.
    fn with_paths(
        &self,
        written: impl Fn(&FileUse) -> Option<String>,
    ) -> Result<(String, usize), &FileUse> {
        let mut text = self.text().to_string();
        let mut moved = 0;
        let mut files: Vec<&FileUse> = self.files().iter().collect();
        files.sort_by_key(|f| std::cmp::Reverse(f.at.start));
        for f in files {
            let Some(path) = written(f) else { continue };
            let at = f.at.start as usize..f.at.end as usize;
            if !is_string(&text[at.clone()]) {
                return Err(f);
            }
            text.replace_range(at, &SYNTAX.string(&path));
            moved += 1;
        }
        Ok((text, moved))
    }
}

impl Log {
    /// The statement at `at` after those that make the values it reads, each on lines of its
    /// own: a script that gives the same value in a new session, from any directory, as long
    /// as the files that it reads stay as they are. So a relative path is written whole, from
    /// `~` in the user's home directory, and a comment names the directory of a path that the
    /// call takes from a name. The statement that wrote a file is left out, since the file is
    /// there, and a second write would be refused; a comment above the read says so.
    pub fn code_of(&self, at: usize) -> String {
        let whole = |f: &FileUse| {
            let path = expanded(&f.path);
            let is_relative = !Path::new(&*path).is_absolute();
            is_relative.then(|| below_home(&whole_of(&f.from, &path)))
        };
        self.code_with(at, whole)
    }

    /// The same script as `code_of()` gives, with each path as the user wrote it: the code for
    /// a page of a browser, whose files have names and no directory of the user's.
    pub fn code_as_written(&self, at: usize) -> String {
        self.code_with(at, |_| None)
    }

    /// The statement at `at` after those that it needs, with each path as `written` gives it,
    /// where it gives one.
    fn code_with(&self, at: usize, written: impl Fn(&FileUse) -> Option<String>) -> String {
        // A statement that binds no name gives another one nothing but a file.
        let is_kept = |e: &Entry| e.name().is_some();
        let needed = self.needed_from(at, is_kept);
        // A value can need two definitions of a constant, which no text holds. Without `const`,
        // each gives the name its value for the statements after it.
        let once = defined_again(self.entries(), &needed);
        let mut begun: Vec<&str> = Vec::new();
        let mut arguments = Vec::new();
        let statements = needed.into_iter().map(|i| {
            let e = &self.entries()[i];
            let left_out = match e.reads().iter().all(|r| is_kept(&self.entries()[*r])) {
                true => "",
                false => {
                    "# The next line reads a file that an earlier statement wrote. That statement is \
                     left out, since the file is there.\n"
                }
            };
            let text = e.with_paths(&written).map_or_else(
                |f| {
                    let from = shown(&below_home(&f.from)).to_string();
                    format!(
                        "# The path in the next line starts at {from}. Start r8 in that folder to run \
                         this code.\n{}\n",
                        e.with_rationale(e.text())
                    )
                },
                |(text, _)| {
                    if e.is_argument() && !e.name().is_some_and(|n| once.contains(&n)) {
                        arguments.push((e, text));
                        return String::new();
                    }
                    let again = e.name().filter(|n| once.contains(n));
                    let is_again = again.is_some();
                    let replaces = match again.filter(|n| begun.contains(n)) {
                        Some(name) => format!(
                            "# The next line replaces the value of `{name}`, which the lines above \
                             read.\n"
                        ),
                        None => String::new(),
                    };
                    begun.extend(again);
                    let plain = text.strip_prefix("const").filter(|_| is_again && e.is_constant());
                    let binding = e.binding(&text);
                    let plain = binding.as_deref().or(plain.map(str::trim_start));
                    replaces + &e.with_rationale(plain.unwrap_or(&text)) + "\n"
                },
            );
            format!("{left_out}{text}")
        });
        let statements: String = statements.collect();
        args_block(&arguments) + &statements
    }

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

    /// The statements of `positions` as a file holds them, which defines a constant once: the
    /// last definition of each, at the place of the first where a statement between them reads
    /// the name, and else at its own. A statement written again for the last definition, which
    /// is then the same as an earlier one, stands once.
    ///
    /// The error is the message of a last definition that cannot stand at the first place, since it
    /// reads what a later statement makes.
    fn as_file(&self, positions: &[usize]) -> Result<Arranged<'_>, String> {
        let entries = self.entries();
        let names = defined_again(entries, positions);
        // The place of each entry in the file, and the entry that stands for it.
        let mut place: Vec<usize> = (0..entries.len()).collect();
        let mut stands: Vec<usize> = place.clone();
        for name in &names {
            let of = positions.iter().copied();
            let defined: Vec<usize> = of.filter(|i| entries[*i].name() == Some(name)).collect();
            let (first, last) = (defined[0], defined[defined.len() - 1]);
            let reads = |i: usize| entries[i].reads().iter().any(|r| defined.contains(r));
            let between = || {
                positions
                    .iter()
                    .copied()
                    .filter(|i| (first..last).contains(i))
            };
            for i in between().filter(|i| reads(*i) && is_removal(&entries[*i])) {
                stands[i] = last;
            }
            let reader = between().find(|i| reads(*i) && stands[*i] == *i);
            let at = if reader.is_some() { first } else { last };
            let is_there = |r: &usize| place[*r] < at;
            if reads(last) || !entries[last].reads().iter().all(is_there) {
                let written = |i: usize| {
                    let line = entries[i].text().lines().next().unwrap_or_default();
                    format!("statement {}, `{}`", i + 1, shown(line))
                };
                let mut needs = entries[last].reads().iter().filter(|r| !is_there(r));
                let why = match (reader, needs.next()) {
                    (Some(r), Some(&needed)) if !reads(last) => format!(
                        "needs {}, which comes after {}, and that one reads `{name}`",
                        written(needed),
                        written(r)
                    ),
                    _ => format!(
                        "reads the earlier value of `{name}`, which the file would not hold"
                    ),
                };
                return Err(format!(
                    "`:save` cannot write this session: a file defines the constant `{name}` once, \
                     above every line that reads it. The last definition, {}, {why}.\n  Suggestion: \
                     run {} again, give the last value a name of its own, such as `{name}_2`, and \
                     save",
                    written(last),
                    written(first)
                ));
            }
            for i in defined {
                (place[i], stands[i]) = (at, last);
            }
        }
        let is_kept = |stands: &[usize], i: usize| stands[i] == i;
        let mut order: Vec<usize> = positions.to_vec();
        order.retain(|i| is_kept(&stands, *i));
        order.sort_by_key(|i| place[*i]);
        // Without a constant defined again, each repeat is the user's own.
        for n in (1..order.len()).filter(|_| !names.is_empty()) {
            let e = &entries[order[n]];
            let binds = |i: &&usize| is_kept(&stands, **i) && entries[**i].name() == e.name();
            let Some(&i) = order[..n]
                .iter()
                .rfind(binds)
                .filter(|_| e.name().is_some())
            else {
                continue;
            };
            let made_of = |e: &Entry| e.reads().iter().map(|r| stands[*r]).collect::<Vec<_>>();
            let is_same = entries[i].text() == e.text() && made_of(&entries[i]) == made_of(e);
            if is_same && e.files().is_empty() {
                stands[order[n]] = i;
            }
        }
        order.retain(|i| is_kept(&stands, *i));
        Ok(Arranged {
            order,
            stands,
            names,
        })
    }

    /// The script of the statements at `positions`, each under a cell mark with the name
    /// that it binds, whose relative paths are those seen from the directory `now`; the
    /// error is the message of a path that the script cannot hold.
    fn script(&self, positions: &[usize], now: &Path) -> Result<(Script, Arranged<'_>), String> {
        let arranged = self.as_file(positions)?;
        let mut arguments = Vec::new();
        let mut out = Script {
            arguments: String::new(),
            text: String::new(),
            moved: 0,
        };
        for i in &arranged.order {
            let e = &self.entries()[*i];
            // The prose above a statement that another one stands for is kept.
            let prose = positions.iter().filter(|p| arranged.stands[**p] == *i);
            let prose: String = prose.map(|p| self.entries()[*p].prose()).collect();
            let seen = |f: &FileUse| {
                let path = expanded(&f.path);
                let is_there = f.from == now || Path::new(&*path).is_absolute();
                (!is_there).then(|| seen_from(now, &f.from, &path))
            };
            let (text, moved) = e.with_paths(seen).map_err(|f| {
                let first = e.text().lines().next().unwrap_or_default();
                format!(
                    "The directory has changed since statement {}, `{}`, ran, and `:save` can \
                     correct only a path that is written in the call.\n  Suggestion: go back \
                     with `; cd {}`, then save",
                    i + 1,
                    shown(first),
                    f.from.display()
                )
            })?;
            out.moved += moved;
            if e.is_argument() {
                out.arguments += &prose;
                arguments.push((e, text));
                continue;
            }
            if !out.text.is_empty() {
                out.text.push('\n');
            }
            out.text += "# %%";
            if let Some(name) = e.name() {
                out.text.push(' ');
                out.text += name;
            }
            for part in ["\n", &prose, &e.with_rationale(&text), "\n"] {
                out.text += part;
            }
        }
        out.arguments += &args_block(&arguments);
        Ok((out, arranged))
    }

    /// The files that a statement of `positions` read and a later statement, of `positions`
    /// or not, wrote, each with the positions of the two. A run of the script reads there
    /// what the later one wrote. A file that a statement wrote before the read is none of
    /// them: the script holds that statement too.
    fn written_after_read(&self, positions: &[usize]) -> Vec<(&str, usize, usize)> {
        let entries = self.entries();
        let writes = |i: usize, read: &FileUse| entries[i].writes(&read.place);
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

/// The statements of a log as a file holds them ([`Log::as_file()`]).
struct Arranged<'a> {
    /// The positions of the statements, in the order of the file.
    order: Vec<usize>,
    /// For each entry of the log, the one that stands for it, which is itself for most.
    stands: Vec<usize>,
    /// The names of which the file holds one definition of several.
    names: Vec<&'a str>,
}

/// The names that several of the entries at `positions` bind, one of them as a constant, in
/// the order of their first statements.
fn defined_again<'a>(entries: &'a [Entry], positions: &[usize]) -> Vec<&'a str> {
    let mut names: Vec<(&str, usize, bool)> = Vec::new();
    for e in positions.iter().map(|i| &entries[*i]) {
        let Some(name) = e.name() else { continue };
        match names.iter_mut().find(|(n, ..)| *n == name) {
            Some((_, n, is_constant)) => {
                *n += 1;
                *is_constant |= e.is_constant();
            }
            None => names.push((name, 1, e.is_constant())),
        }
    }
    let again = names
        .into_iter()
        .filter(|(_, n, is_constant)| *n > 1 && *is_constant);
    again.map(|(name, ..)| name).collect()
}

/// The block `args` of the entries `arguments`, each with its text, and an empty line after it;
/// empty for no entry. The default of each argument is the value that its run took.
fn args_block(arguments: &[(&Entry, String)]) -> String {
    if arguments.is_empty() {
        return String::new();
    }
    let item = |(e, text): &(&Entry, String)| {
        let own = text.strip_prefix(ARGS).unwrap_or(text).trim_start();
        let own = own.strip_prefix('{').and_then(|t| t.strip_suffix('}'));
        e.with_rationale(own.unwrap_or_default()) + ",\n"
    };
    let items: String = arguments.iter().map(item).collect();
    let text = format!("{ARGS} {{\n{items}}}\n");
    format(&text).unwrap_or(text) + "\n"
}

/// Whether `e` is a statement `remove(...)`, which no value depends on.
fn is_removal(e: &Entry) -> bool {
    let rest = e.text().strip_prefix(crate::remove::REMOVE);
    rest.is_some_and(|r| r.trim_start().starts_with('(')) && e.name().is_none()
}

/// Whether `text` is one string and no calculation.
fn is_string(text: &str) -> bool {
    let Ok(mut tokens) = Tokens::new(text, Mode::Statements) else {
        return false;
    };
    matches!(tokens.next().0, Token::String(_)) && matches!(tokens.next().0, Token::End)
}

/// `path`, which is relative to the directory `from`, from the root of the disk. The directory
/// is whole and without links, so that `..` leaves each of its parts.
fn whole_of(from: &Path, path: &str) -> PathBuf {
    let mut whole = from.to_path_buf();
    let mut rest = Path::new(path).components().peekable();
    while let Some(c) = rest.next_if(|c| matches!(c, Component::ParentDir | Component::CurDir)) {
        if c == Component::ParentDir {
            whole.pop();
        }
    }
    whole.extend(rest);
    whole
}

/// The whole path `path`, with `~` for the user's home directory.
fn below_home(path: &Path) -> String {
    let home = std::env::home_dir().filter(|h| h.parent().is_some());
    // The directory of a session has its links followed.
    let homes = home.iter().cloned().chain(home.as_ref().map(place_of));
    let below = homes.into_iter().find_map(|h| path.strip_prefix(h).ok());
    match below {
        Some(below) => {
            let parts = below.components().map(|c| c.as_os_str().to_string_lossy());
            std::iter::once("~".into())
                .chain(parts)
                .collect::<Vec<_>>()
                .join("/")
        }
        None => path.to_string_lossy().into_owned(),
    }
}

/// `path`, which is relative to the directory `from`, as seen from the directory `now`.
/// Both directories are whole and without links. The directory `now` itself is `.`.
fn seen_from(now: &Path, from: &Path, path: &str) -> String {
    let whole = whole_of(from, path);
    let shared = now.components().zip(whole.components());
    let shared = shared.take_while(|(a, b)| a == b).count();
    // Two drives of Windows share no part.
    if shared == 0 {
        return whole.to_string_lossy().into_owned();
    }
    let up = now.components().skip(shared).map(|_| "..".into());
    let down = whole.components().skip(shared);
    let down = down.map(|c| c.as_os_str().to_string_lossy());
    let parts: Vec<_> = up.chain(down).collect();
    match &parts[..] {
        [] => ".".to_string(),
        parts => parts.join("/"),
    }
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
        let mut positions = match name {
            "" => (0..all).collect(),
            name => log.needed_by(name).ok_or_else(|| {
                let at = SourceSpan {
                    start: 0,
                    end: name.len() as u32,
                };
                let refused = unknown_name(name, at, false, self);
                let mut error = refused.failure(name).error;
                // The place in the command, which the name alone shows.
                error.detail = None;
                message_text(&error)
            })?,
        };
        let now = std::env::current_dir().unwrap_or_default();
        let (mut script, arranged) = log.script(&positions, &now)?;
        // The file holds the value of each statement that another one stands for.
        let saved = std::mem::replace(&mut positions, arranged.order);
        let names = arranged.names;
        let is_left_out = |i: &&usize| !positions.contains(i);
        let left_out: Vec<_> = saved
            .iter()
            .filter(is_left_out)
            .map(|i| group_digits(*i as u64 + 1))
            .collect();
        let head = block::text(self.block.as_ref(), self.title());
        script.text.insert_str(0, &script.arguments);
        script.text.insert_str(0, &head);
        if name.is_empty() && !log.last_prose().is_empty() {
            script.text += "\n";
            script.text += log.last_prose();
        }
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
        write_whole(&place, &script.text, is_ours).map_err(|e| {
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
        if !left_out.is_empty() {
            message += &format!(
                "\n  Left out: {} {}, which other lines of the file replace.",
                if left_out.len() == 1 {
                    "statement"
                } else {
                    "statements"
                },
                and_list(&left_out)
            );
        }
        for name in names {
            message += &format!("\n  {label} defines `{name}` once, with its last value.");
            let outdated = self.outdated(name);
            let mut made: Vec<_> = outdated.iter().map(Outdated::made).collect();
            let files = log.files_outdated_by(name);
            made.extend(files.iter().map(|f| format!("`{}` was written", shown(f))));
            if !made.is_empty() {
                message += &format!(
                    " Here, {} with an earlier value, so a run of {label} gives another result.",
                    and_list(&made)
                );
            }
            if let Some(outdated) = outdated {
                message += &format!("\n  Suggestion: {}", outdated.again());
            }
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
        let is_in = |of: &Range<usize>| positions.iter().any(|i| of.contains(i));
        let mut commented: Vec<_> = self.commented.iter().filter(|(of, _)| is_in(of)).collect();
        commented.dedup_by(|(_, a), (_, b)| a == b);
        for (_, of) in commented {
            message += &format!("\n  The comments of {} were left out.", shown(of));
        }
        if self.block.as_ref().is_some_and(|b| b.has_comments) {
            message += "\n  The comments of the block `metadata` were left out.";
        }
        for i in &positions {
            let e = &log.entries()[*i];
            if let (Some(name), Some(value)) = (e.name(), e.changed_value()) {
                let value = cut_text(&shown(value), 60);
                message += &format!("\n  `{name}` is saved with `{value}`, the value of this run.");
            }
        }
        if self.has_argument_comments && !script.arguments.is_empty() {
            message += "\n  The comments of the block `args` were left out.";
        }
        if commands > 0 {
            message += &format!(
                "\n  {} of the system's shell {} left out.",
                pluralize(commands as u64, "command", "commands"),
                if commands == 1 { "was" } else { "were" }
            );
        }
        // The links of its directory are followed once the file exists.
        self.saved.keep(place_of(place), script.text, saved);
        Ok(message)
    }
}

/// The columns of the help of a script at the prompt.
const HELP_COLUMNS: usize = 80;

impl Session {
    /// `"clean.r8" -> message`: runs the file `clean.r8` in a session of its own, which
    /// holds no name of this one, so that the file gives what it gives when r8 runs it
    /// alone. Then binds its names here, and adds its statements to the log. The message
    /// states the names. The error is that of a file that is not read or of a statement
    /// that failed, after which this session is as it was.
    ///
    /// The words after the file give values to the arguments of its block `args`, as in
    /// `study.r8 --cutoff=50`. With `--help` among them nothing runs, and the message is the
    /// help of the script ([`script_help()`]).
    ///
    /// A file that differs from its record, which `:hash` makes, runs where `allow` admits it;
    /// the error of `allow` is that of the run.
    pub fn run_file(
        &mut self,
        arguments: &str,
        sink: &mut dyn Sink,
        allow: &mut dyn FnMut(&ChangedScript) -> Result<(), String>,
    ) -> Result<String, String> {
        let (script, words) = ScriptFile::with_words(arguments, ":run")?;
        let ScriptFile {
            file,
            label,
            place,
            text,
        } = script;
        let words = words_of(&words);
        if asks_help(&words) {
            let text = text.strip_prefix('\u{feff}').unwrap_or(&text);
            return script_help(text, ":run", &file, HELP_COLUMNS)
                .map_err(|f| message_text(&f.error));
        }
        if let Some(changed) = changed_script(&file, &place, &text)? {
            allow(&changed)?;
        }
        // Some editors write a byte-order mark before the text.
        let text = text.strip_prefix('\u{feff}').unwrap_or(&text);
        let read = parse(text).ok();
        let statements = read.iter().flat_map(|s| s.statements());
        let is_kept = |s: &&Statement| self.keeps_constant(s, text).is_err();
        if let Some(s) = { statements }.find(is_kept)
            && let Some(name) = crate::changes::bound(s)
        {
            let (name, (line, _)) = (name.name(), line_column(text, s.span().start));
            return Err(format!(
                "`{name}` is a constant of this session, and line {line} of {label} gives it a \
                 value without `const`.\n  Suggestion: write `const` before the name in {label}, or \
                 run `remove({name})` first"
            ));
        }
        let mut own = Session::of_file();
        own.take_host(self);
        own.set_script(&place);
        own.take_arguments(text, &words, &file, sink)
            .map_err(|errors| {
                let texts: Vec<_> = errors.iter().map(message_text).collect();
                texts.join("\n")
            })?;
        #[cfg(feature = "program")]
        {
            own.programs.options.caller = crate::ProgramCaller::Script(file.clone());
            own.ask_before(text, sink)
                .map_err(|e| e.text(Some(&file)))?;
        }
        sink.script(&std::path::absolute(&place).unwrap_or(place), text);
        if let Err(mut failure) = own.run(text, sink) {
            // The value of the prompt's session that the file does not see.
            let at = failure.at.start as usize..failure.at.end as usize;
            let name = text.get(at).unwrap_or_default().trim_start_matches('@');
            if failure.error.code == "session_value_unknown" && self.get(name).is_some() {
                failure.error.headline = format!(
                    "`{name}` has no value in {label}. A file cannot read a name that was given \
                     a value at the prompt."
                );
                let hint = "give the name a value on a line before this one";
                failure.error.suggestions = vec![Suggestion::words(hint)];
            }
            let nothing = format!("  {label} stopped at this statement and bound no name.");
            let detail = failure.error.detail.take();
            failure.error.detail =
                Some(detail.map_or(nothing.clone(), |d| format!("{d}\n{nothing}")));
            return Err(message_text(&failure.error));
        }

        let start = self.log.entries().len();
        self.log.append(&own.log);
        self.has_argument_comments = own.has_argument_comments;
        if has_comments(text) {
            let of = start..self.log.entries().len();
            self.commented.push((of, label.as_str().into()));
        }
        let (mut new, mut replaced) = (Vec::new(), Vec::new());
        let constants: Vec<Box<str>> = own
            .names()
            .filter(|n| own.is_constant(n))
            .map(Into::into)
            .collect();
        for (name, value, rationale) in own.into_bindings() {
            let of = if self.get(&name).is_some() {
                &mut replaced
            } else {
                &mut new
            };
            of.push(format!("`{name}`"));
            self.bind(&name, value);
            self.set_rationale(&name, rationale.as_deref());
            self.set_constant(&name, constants.contains(&name));
        }
        // The block `args` is one statement, with an entry for each argument.
        let (of_block, others): (Vec<_>, Vec<_>) = self.log.entries()[start..]
            .iter()
            .partition(|e| e.is_argument());
        let count = others.len() + usize::from(!of_block.is_empty());
        let ran = pluralize(count as u64, "statement", "statements");
        let mut message = format!("Ran {ran} of {label}.");
        for (what, names) in [("New", new), ("Replaced", replaced)] {
            if !names.is_empty() {
                message += &format!("\n  {what}: {}.", and_list(&names));
            }
        }
        for outdated in constants.iter().filter_map(|n| self.outdated(n)) {
            message += &format!("\n  {}", outdated.text(SYNTAX));
        }
        Ok(message)
    }

    /// What the text `before` the cursor, a question for help or the command `:run`, `:hash`, or
    /// `:save`, can go on with; `None` for another text.
    pub(crate) fn after_command(&self, before: &str) -> Option<Vec<Completion>> {
        let line = before.trim_start();
        if let Some(Command::Help { topic, .. }) = Command::of(line) {
            let at = SourceSpan {
                start: (before.trim_end().len() - topic.len()) as u32,
                end: before.len() as u32,
            };
            // A topic stands apart from `:help`.
            let lead = if line == ":help" { " " } else { "" };
            let completion = |(name, about): (&str, String)| Completion {
                text: [lead, name].concat(),
                at,
                about,
            };
            let topics = self.help_topics(topic).into_iter();
            return Some(topics.map(completion).collect());
        }
        let (typed, texts) = if let Some(typed) =
            (line.strip_prefix(":run ")).or_else(|| line.strip_prefix(":hash "))
        {
            let typed = typed.trim_start();
            let path = typed.strip_prefix('"').unwrap_or(typed);
            let files = beside(Path::new(""), path, ":run").filter(|f| f.starts_with(path));
            let text = |f: String| match typed.starts_with('"') || f.contains(' ') {
                // The path of a directory goes on, without its closing quote.
                true if f.ends_with('/') => SYNTAX.string(&f).trim_end_matches('"').to_string(),
                true => SYNTAX.string(&f),
                false => f,
            };
            (
                typed,
                files.map(text).filter(|f| f != typed).collect::<Vec<_>>(),
            )
        } else {
            let (file, name) = line
                .strip_prefix(":save ")?
                .rsplit_once(' ')
                .unwrap_or_default();
            let file = file.trim();
            let is_whole = match file.strip_prefix('"') {
                Some(rest) => rest.ends_with('"'),
                None => !file.is_empty() && !file.contains(' '),
            };
            let names = self.names().filter(|n| is_whole && n.starts_with(name));
            (
                name,
                names.filter(|n| *n != name).map(String::from).collect(),
            )
        };
        let at = SourceSpan {
            start: (before.len() - typed.len()) as u32,
            end: before.len() as u32,
        };
        let completion = |text| Completion {
            text,
            at,
            about: String::new(),
        };
        Some(texts.into_iter().map(completion).collect())
    }
}

impl Session {
    /// `saves -> message`: starts the session over, as the command `:reset` does: with no
    /// value, an empty log, and the settings of a new session. A file that it saved counts
    /// as one that another session wrote, which `:save` leaves as it is.
    ///
    /// Statements that no `:save` wrote are lost with the log, so the first call where there
    /// are any is refused, and the next one resets unless [`Session::forget_reset()`] stands
    /// between them. `saves` states whether the host has the command `:save`, which the
    /// refusal suggests.
    pub fn reset(&mut self, saves: bool) -> Result<String, String> {
        let ran = self.log.entries().len();
        let unsaved = (0..ran).filter(|i| !self.saved.holds(*i)).count();
        if unsaved > 0 && !std::mem::replace(&mut self.is_reset_refused, true) {
            let first = match saves {
                true => "save them, such as by `:save clean.r8`, or ",
                false => "",
            };
            return Err(format!(
                "`:reset` removes every value and every statement, and {} not saved.\n  \
                 Suggestion: {first}write `:reset` again to remove them",
                pluralize(unsaved as u64, "statement is", "statements are")
            ));
        }
        if ran == 0 {
            self.start_over();
            return Ok("The session started over.".to_string());
        }
        let values = pluralize(self.names().count() as u64, "value", "values");
        let statements = pluralize(ran as u64, "statement", "statements");
        self.start_over();
        Ok(format!(
            "The session started over. {values} and {statements} were removed."
        ))
    }

    /// Takes an input that is no `:reset`, after which the next one is refused again.
    pub fn forget_reset(&mut self) {
        self.is_reset_refused = false;
    }
}

/// Whether `text`, a script that ran, has a comment outside its statements that is no
/// cell mark, which `:save` writes itself.
fn has_comments(text: &str) -> bool {
    let Ok(script) = parse(text) else {
        return false;
    };
    let mut start = 0;
    let mut between = Vec::new();
    for s in script.statements() {
        between.push(&text[start..s.span().start as usize]);
        start = s.span().end as usize;
    }
    between.push(&text[start..]);
    let is_comment = |t: &&str, (aside, place): (Aside, Range<usize>)| {
        aside == Aside::Comment && !t[place].starts_with("# %%")
    };
    let mut gaps = between.iter();
    gaps.any(|t| asides(t).into_iter().any(|a| is_comment(t, a)))
}

/// A script that a command reads.
pub(crate) struct ScriptFile {
    /// The path as the user wrote it.
    pub file: String,
    /// The path as a message shows it.
    pub label: String,
    pub place: PathBuf,
    /// The text with the byte-order mark that some editors write before it.
    pub text: String,
}

impl ScriptFile {
    /// `("clean.r8", ":run") -> script`: the script that the user gives to `command`. The error
    /// is that of the arguments or of a file that is not read.
    pub fn read(arguments: &str, command: &str) -> Result<ScriptFile, String> {
        let file = file_and_rest(arguments).filter(|(_, rest)| rest.is_empty());
        ScriptFile::of(file.map(|(file, _)| file), command)
    }

    /// `("study.r8 --cutoff=50", ":run") -> (script, "--cutoff=50")`: the script, and the
    /// arguments that `command` gives it.
    fn with_words(arguments: &str, command: &str) -> Result<(ScriptFile, String), String> {
        let file = file_and_rest(arguments).filter(|(_, rest)| match rest.chars().next() {
            // Another word is a second file, or a part of a path with a space.
            Some(c) => c == '-' || rest.starts_with("\"--") || rest.starts_with("'--"),
            None => true,
        });
        let words = file.as_ref().map_or("", |(_, rest)| rest).to_string();
        let file = ScriptFile::of(file.map(|(file, _)| file), command)?;
        Ok((file, words))
    }

    fn of(file: Option<String>, command: &str) -> Result<ScriptFile, String> {
        let file = file.ok_or_else(|| {
            format!(
                "`{command}` must be given one file, in quotes where its path has a space.\n  \
                 Suggestion: write `{command} clean.r8`, or `{command} \"my script.r8\"`"
            )
        })?;
        let label = shown(&file);
        let place = PathBuf::from(&*expanded(&file));
        let text = std::fs::read_to_string(&place).map_err(|e| {
            let near = nearest_file(&file)
                .map(|n| format!("\n  Suggestion: write `{command} {}`", quoted(&n)));
            format!(
                "r8 could not read {label}: {e}.{}",
                near.unwrap_or_default()
            )
        })?;
        Ok(ScriptFile {
            file,
            label,
            place,
            text,
        })
    }
}

/// The path `file` as `:save` and `:run` read it.
pub(crate) fn quoted(file: &str) -> String {
    match file.contains(char::is_whitespace) || file.starts_with('"') {
        true => SYNTAX.string(file),
        false => file.to_string(),
    }
}

/// Writes `text` to the file at `place`, whole or not at all; a file that exists is
/// replaced where `overwrite`, and keeps its permissions.
pub fn write_whole(place: &Path, text: &str, overwrite: bool) -> Result<(), WriteError> {
    let (mut file, new) = Replacement::open(place, overwrite)?;
    file.write_all(text.as_bytes())
        .map_err(|e| WriteError::Io(place.to_path_buf(), e.to_string()))?;
    drop(file);
    new.place().map(|_| ())
}

#[cfg(test)]
pub(crate) mod tests {
    use std::path::{Path, PathBuf};

    use rtemis_r8_lang::SourceSpan;

    use super::{below_home, file_and_rest, seen_from};
    use crate::log::{FileUse, Log, place_of};
    use crate::tests::path_text;
    use crate::{Session, Transcript, Value};

    fn run(session: &mut Session, text: &str) {
        let ran = session.run(text, &mut Transcript::default());
        ran.unwrap_or_else(|f| panic!("{text}: {}", f.error.headline));
    }

    /// An empty directory of the test `of`, which a drop removes.
    pub(crate) struct Directory(PathBuf);

    impl Directory {
        pub(crate) fn new(of: &str) -> Directory {
            let place = std::env::temp_dir().join(format!("r8-{of}-{}", std::process::id()));
            std::fs::create_dir_all(&place).expect("a directory");
            Directory(place)
        }

        pub(crate) fn file(&self, name: &str) -> String {
            path_text(self.0.join(name))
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
            "cutoff = 10\nhigh = [\n  1,\n  2\n]\ncutoff + 1",
        );
        run(&mut session, "low = cutoff * cutoff\n[low, cutoff]");
        assert_eq!(
            session.log().text(),
            "1  cutoff = 10\n2  high = [\n     1,\n     2\n   ]\n3  cutoff + 1  (reads 1)\n\
             4  low = cutoff * cutoff  (reads 1)\n5  [low, cutoff]  (reads 1, 4)\n"
        );
    }

    /// Only a file that still has a statement keeps it, and the second `:reset` in a row
    /// resets.
    #[test]
    fn a_reset_is_refused_once_where_statements_are_not_saved() {
        let place = Directory::new("reset");
        let file = place.file("clean.r8");
        let mut session = Session::new();
        let started = Ok("The session started over.".to_string());
        assert_eq!(session.reset(true), started);
        run(&mut session, "a = 1\nb = 2\na");
        session.set_plots("on").expect("a state");
        session.save(&format!("{file} b"), 0).expect("a file");
        let refused = session.reset(true).expect_err("a refusal");
        assert_eq!(
            refused,
            "`:reset` removes every value and every statement, and 2 statements are not \
             saved.\n  Suggestion: save them, such as by `:save clean.r8`, or write `:reset` \
             again to remove them"
        );
        session.forget_reset();
        let on_a_page = session.reset(false).expect_err("a refusal");
        assert!(on_a_page.ends_with("Suggestion: write `:reset` again to remove them"));
        assert!(session.get("a").is_some() && session.plots());
        let told = "The session started over. 2 values and 3 statements were removed.";
        assert_eq!(session.reset(true), Ok(told.to_string()));
        assert_eq!((session.names().count(), session.plots()), (0, false));
        assert!(session.log().entries().is_empty());

        // The file has statements that the log lost, so the new session leaves it.
        run(&mut session, "a = 1");
        let refused = session.save(&file, 0).expect_err("a refusal");
        assert!(
            refused.contains("exists, and `:save` replaces only"),
            "{refused}"
        );
        let other = place.file("other.r8");
        session.save(&other, 0).expect("a file");
        run(&mut session, "b = 2");
        session.save(&other, 0).expect("a file");
        assert!(session.reset(true).is_ok());
    }

    /// A run of the file gives the session nothing of its block.
    #[test]
    fn a_title_stands_in_the_block_of_a_saved_file() {
        let place = Directory::new("title");
        let mut session = Session::new();
        assert!(
            session
                .set_title("")
                .starts_with("The session has no title.")
        );
        let told = "The title of the session is `Labs, \"clean\"`.";
        assert_eq!(session.set_title(" Labs,\u{1b}\n \"clean\" "), told);
        assert_eq!(session.set_title("\t"), told);
        run(&mut session, "a = 1\nb = 2");
        for (name, of) in [("all.r8", ""), ("b.r8", "b")] {
            let file = place.file(name);
            session.save(&format!("{file} {of}"), 0).expect("a file");
            let text = std::fs::read_to_string(&file).expect("the file");
            let head = "metadata {\n  title: \"Labs, \\\"clean\\\"\",\n}\n\n# %% ";
            assert!(text.starts_with(head), "{text}");
            assert_eq!(rtemis_r8_lang::format(&text).as_deref(), Ok(&*text));
            let mut other = Session::new();
            other
                .run_file(&file, &mut Transcript::default(), &mut |_| Ok(()))
                .expect("a run");
            assert_eq!(other.title(), None);
            let again = place.file(&format!("again-{name}"));
            other.save(&again, 0).expect("a file");
            let text = std::fs::read_to_string(&again).expect("the file");
            assert!(text.starts_with("# %% "), "{text}");
        }
    }

    /// The last block of a session is its metadata, `:title` sets the title of it, and a run
    /// of the saved file reads the same fields.
    #[test]
    fn a_block_of_a_session_stands_in_its_file() {
        let place = Directory::new("block");
        let mut session = Session::new();
        let fields = "data_sources: [{name: \"The \\\"lab\\\"\"}, {version: \"3.1\", name: \"b\"}], \
                      custom: {`site code`: \"a\\\\b\", n: [1, 2.5, 1e30], on: true, `none`: []}";
        run(&mut session, "metadata {goal: \"a\"}\na = 1");
        run(
            &mut session,
            &format!("metadata {{question: \"b\", {fields}}}"),
        );
        assert_eq!(session.title(), None);
        session.set_title("Labs");
        let file = place.file("clean.r8");
        for of in ["", " a"] {
            let told = session.save(&format!("{file}{of}"), 0).expect("a file");
            assert_eq!(told, format!("Wrote 1 statement to {file}."));
            let text = std::fs::read_to_string(&file).expect("the file");
            let block = format!("metadata {{title: \"Labs\", question: \"b\", {fields}}}\n");
            let block = rtemis_r8_lang::format(&block).expect("a block");
            assert_eq!(text, format!("{block}\n# %% a\na = 1\n"));
        }
        let ran = Session::new().run_file(&file, &mut Transcript::default(), &mut |_| Ok(()));
        assert!(ran.is_ok(), "{ran:?}");

        // A title in its place, and the comments of a block.
        let block = "metadata {\n  # why\n  goal: \"a # b\",\n  title: \"One\",\n}";
        run(&mut session, block);
        assert_eq!(session.title(), Some("One"));
        session.set_title("Two");
        let told = session.save(&file, 0).expect("a file");
        let left = "\n  The comments of the block `metadata` were left out.";
        assert!(told.ends_with(left), "{told}");
        let text = std::fs::read_to_string(&file).expect("the file");
        let head = "metadata {\n  goal: \"a # b\",\n  title: \"Two\",\n}\n\n# %% a\n";
        assert!(text.starts_with(head), "{text}");
        run(&mut session, "metadata {}");
        assert_eq!(session.title(), None);
        session.save(&file, 0).expect("a file");
        let text = std::fs::read_to_string(&file).expect("the file");
        assert_eq!(text, "metadata {}\n\n# %% a\na = 1\n");
        session.reset(true).expect("a reset");
        run(&mut session, "a = 1");
        session.save(&place.file("new.r8"), 0).expect("a file");
        let text = std::fs::read_to_string(place.file("new.r8")).expect("the file");
        assert_eq!(text, "# %% a\na = 1\n");
    }

    /// A refused block stops the file before its first statement.
    #[test]
    fn a_run_checks_the_block_of_a_file() {
        let place = Directory::new("metadata");
        let file = place.file("clean.r8");
        let mut session = Session::new();
        let mut run = |block: &str| {
            std::fs::write(&file, format!("metadata {{{block}}}\na = 1\n")).expect("a file");
            session.run_file(&file, &mut Transcript::default(), &mut |_| Ok(()))
        };
        let told = run("tilte: \"Labs\"").expect_err("a refusal");
        assert!(told.contains("[unknown_field]"), "{told}");
        assert!(told.contains("1 | metadata {tilte: \"Labs\"}"), "{told}");
        let told = run("title: \"Labs\"").expect("a run");
        assert_eq!(told, format!("Ran 1 statement of {file}.\n  New: `a`."));
        assert_eq!((session.title(), session.log().entries().len()), (None, 1));
    }

    /// The file of a name holds what makes its value, and gives the same value.
    #[test]
    fn a_saved_file_makes_the_value_again() {
        let place = Directory::new("save");
        let file = place.file("clean.r8");
        let mut session = Session::new();
        run(
            &mut session,
            "cutoff = 10\nhigh = cutoff * 2\ncutoff = 20\nhigh",
        );
        let message = session.save(&format!("{file} high"), 0).expect("a file");
        assert_eq!(message, format!("Wrote 2 of 4 statements to {file}."));
        let text = std::fs::read_to_string(&file).expect("the file");
        assert_eq!(
            text,
            "# %% cutoff\ncutoff = 10\n\n# %% high\nhigh = cutoff * 2\n"
        );
        let mut again = Session::new();
        run(&mut again, &text);
        let value = |s: &Session| s.get("high").map(|v| v.text());
        assert_eq!(value(&again), value(&session));

        let message = session.save(&file, 2).expect("a file");
        let left = "2 commands of the system's shell were left out.";
        assert_eq!(message, format!("Wrote 4 statements to {file}.\n  {left}"));
        let text = std::fs::read_to_string(&file).expect("the file");
        assert!(text.ends_with("\n\n# %%\nhigh\n"), "{text}");
    }

    /// The lines of `///` belong to the name until it takes a new value, and a saved script and a
    /// run of it keep them.
    #[test]
    fn a_name_and_a_saved_file_hold_the_lines_of_slashes() {
        let place = Directory::new("slashes");
        let file = place.file("clean.r8");
        let mut session = Session::new();
        let text = "/// The limit # of 2025.\n///\n/// Section \"4\".\na = 1\n/// Twice.\nb = a * 2\nc = a\n";
        run(&mut session, text);
        let limit = "The limit # of 2025.\n\nSection \"4\".";
        let rationales = |s: &Session| ["a", "b", "c"].map(|n| s.rationale(n).map(str::to_string));
        let want = [Some(limit.to_string()), Some("Twice.".into()), None];
        assert_eq!(rationales(&session), want);
        assert_eq!(session.log().entries()[0].rationale(), limit);

        session.save(&file, 0).expect("a file");
        let saved = "# %% a\n/// The limit # of 2025.\n///\n/// Section \"4\".\na = 1\n\n\
                     # %% b\n/// Twice.\nb = a * 2\n\n# %% c\nc = a\n";
        assert_eq!(std::fs::read_to_string(&file).expect("the file"), saved);
        assert!(
            session
                .log()
                .code_of(1)
                .ends_with("/// Twice.\nb = a * 2\n")
        );
        let mut again = Session::new();
        let told = again.run_file(&file, &mut Transcript::default(), &mut |_| Ok(()));
        told.expect("a run");
        assert_eq!(rationales(&again), want);

        // A failed statement leaves the name as it was, and a new value ends the text.
        let failed = again.run("/// No.\nb = d", &mut Transcript::default());
        assert!(failed.is_err());
        assert_eq!(again.rationale("b"), Some("Twice."));
        run(&mut again, "b = 3\nremove(a)");
        assert_eq!(rationales(&again), [None, None, None]);
    }

    /// A saved script holds each passage of prose before the statement that it stood before,
    /// and a run of the script gives the same script.
    #[test]
    fn a_saved_file_holds_the_prose() {
        let place = Directory::new("prose");
        let file = place.file("clean.r8");
        let mut session = Session::new();
        run(&mut session, "\"\"\"\nThe limit.\n\"\"\"");
        run(
            &mut session,
            "\"\"\"\nOf 2025.\n\"\"\"\n# no\na = 1\nb = 2\n\n\"\"\"\"\nThe end\n\"\"\"\"",
        );
        let first = "# %% a\n\"\"\"\nThe limit.\n\"\"\"\n\"\"\"\nOf 2025.\n\"\"\"\na = 1\n";
        let whole = format!("{first}\n# %% b\nb = 2\n\n\"\"\"\"\nThe end\n\"\"\"\"\n");
        for (of, expected) in [("", &*whole), (" a", first)] {
            session.save(&format!("{file}{of}"), 0).expect("a file");
            let text = std::fs::read_to_string(&file).expect("the file");
            assert_eq!(text, expected);
        }
        let mut again = Session::new();
        run(&mut again, &whole);
        let file = place.file("again.r8");
        again.save(&file, 0).expect("a file");
        let text = std::fs::read_to_string(&file).expect("the file");
        assert_eq!(text, whole);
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

    /// A file holds a constant once, with the last value, where the statements that read it stand.
    #[test]
    fn a_saved_file_defines_a_constant_once() {
        let place = Directory::new("constant");
        let file = place.file("clean.r8");
        let csv = place.file("b.csv");
        let saved = |inputs: &[&str]| {
            let _ = std::fs::remove_file(&file);
            let _ = std::fs::remove_file(&csv);
            let mut session = Session::new();
            inputs.iter().for_each(|text| run(&mut session, text));
            let message = session
                .save(&file, 0)
                .map(|m| m.replace(&file, "clean.r8"))?;
            assert!(
                !session
                    .log()
                    .entries()
                    .iter()
                    .enumerate()
                    .any(|(i, _)| !session.saved.holds(i))
            );
            let text = std::fs::read_to_string(&file).expect("the file");
            let _ = std::fs::remove_file(&csv);
            let mut again = Session::of_file();
            run(&mut again, &text);
            let lines = text
                .lines()
                .filter(|l| !l.is_empty() && !l.starts_with("# %%"));
            Ok::<_, String>((message, lines.collect::<Vec<_>>().join("; "), again))
        };
        // The repeat for the new value stands once.
        let (message, text, again) = saved(&[
            "/// Old.\nconst a = 1",
            "b = a + 1",
            "/// New.\nconst a = 5",
            "b = a + 1",
            "c = b",
        ])
        .expect("a file");
        assert_eq!(text, "/// New.; const a = 5; b = a + 1; c = b");
        assert_eq!(again.get("c").map(Value::text).as_deref(), Some("6"));
        assert_eq!(
            message,
            "Wrote 3 of 5 statements to clean.r8.\n  Left out: statements 1 and 4, which other \
             lines of the file replace.\n  clean.r8 defines `a` once, with its last value."
        );
        // What still holds a result of the earlier value.
        let labs = "labs = [1, 2] |> filter(.x > a)";
        let (message, text, _) = saved(&["const a = 1", labs, "const a = 0"]).expect("a file");
        assert_eq!(text, format!("const a = 0; {labs}"));
        assert!(
            message.ends_with(&format!(
                "Here, `labs` was made with an earlier value, so a run of clean.r8 gives another \
                 result.\n  Suggestion: run this statement again: `{labs}`"
            )),
            "{message}"
        );
        let labs = "labs = read_table(\"L\")".replace(
            'L',
            &crate::tests::path_text(concat!(
                env!("CARGO_MANIFEST_DIR"),
                "/tests/sessions/files/labs.csv"
            )),
        );
        let write = format!("labs |> filter(age > @a ?? false) |> write_table(\"{csv}\")");
        let (message, ..) = saved(&["const a = 50", &labs, &write, "const a = 0"]).expect("a file");
        let stated = format!("Here, `{csv}` was written with an earlier value");
        assert!(message.contains(&stated), "{message}");
        // Without a reader between the two, the definition stands where it ran.
        let texts = ["const a = 1", "b = 2", "const a = b * 2", "c = a"];
        let (_, text, again) = saved(&texts).expect("a file");
        assert_eq!(text, "b = 2; const a = b * 2; c = a");
        assert_eq!(again.get("c").map(Value::text).as_deref(), Some("4"));
        let (_, text, _) = saved(&["const a = 1", "b = a", "remove(a)", "a = 3"]).expect("a file");
        assert_eq!(text, "a = 3; b = a");
        // Two constants, of which one reads the other.
        let texts = [
            "const a = 1",
            "const b = a * 2",
            "c = b",
            "const a = 5",
            "const b = a * 2",
        ];
        let (_, text, again) = saved(&texts).expect("a file");
        assert_eq!(text, "const a = 5; const b = a * 2; c = b");
        assert_eq!(again.get("c").map(Value::text).as_deref(), Some("10"));
        for (texts, why) in [
            (
                &["const a = 1", "b = a", "c = 7", "const a = c * 2"][..],
                "needs statement 3, `c = 7`, which comes after statement 2, `b = a`, and that one reads `a`",
            ),
            (
                &["const a = 1", "const a = a + 1"],
                "statement 2, `const a = a + 1`, reads the earlier value of `a`",
            ),
        ] {
            let refused = saved(texts).expect_err("a refusal");
            assert!(refused.contains(why), "{refused}");
            assert!(!Path::new(&file).exists());
        }
        // What the first refusal suggests.
        let texts = [
            "const a = 1",
            "b = a",
            "c = 7",
            "const a = c * 2",
            "const a = 1",
            "const a_2 = c * 2",
        ];
        let (_, text, _) = saved(&texts).expect("a file");
        assert_eq!(text, "const a = 1; b = a; c = 7; const a_2 = c * 2");
    }

    /// The code of a value that two values of a constant made runs as it stands.
    #[test]
    fn the_code_of_a_value_holds_two_values_of_a_constant() {
        let mut session = Session::new();
        for text in ["const a = 1", "b = a", "const a = 5", "a + b"] {
            run(&mut session, text);
        }
        let code = session.log().code_of(3);
        assert_eq!(
            code,
            "a = 1\nb = a\n# The next line replaces the value of `a`, which the lines above \
             read.\na = 5\na + b\n"
        );
        let mut out = Transcript::default();
        Session::of_file().run(&code, &mut out).expect("a run");
        assert!(out.text().ends_with("\n6\n"));
        assert_eq!(session.log().code_of(2), "const a = 5\n");
    }

    /// `:run` gives the arguments of a file, and `:save` writes the block with the values that
    /// the run took.
    #[test]
    fn a_saved_file_holds_the_arguments_of_the_run() {
        let place = Directory::new("arguments");
        let (file, saved) = (place.file("study.r8"), place.file("saved.r8"));
        let text = "metadata {title: \"Labs\"}\n\nargs {\n  # A comment.\n  /// Why.\n  \
                    #[description(\"The cutoff.\")]\n  cutoff: double = 0.5,\n  site: string,\n  \
                    unused: integer = 1\n}\n\nb = cutoff * 2\nc = site";
        std::fs::write(&file, text).expect("a file");
        let mut session = Session::new();
        let mut of = |words: &str| {
            let given = format!("{file} {words}");
            let ran = session.run_file(&given, &mut Transcript::default(), &mut |_| Ok(()));
            ran.map(|m| m.replace(&file, "study.r8"))
        };
        let help = of("--cutoff=low --help").expect("the help");
        let usage = "Labs\n\nUsage: :run study.r8 --site=VALUE [--NAME=VALUE]...\n";
        assert!(help.starts_with(usage), "{help}");
        let refused = of("--cutoff=low").expect_err("two refusals");
        assert!(refused.contains("`--cutoff` must be a number"), "{refused}");
        assert!(refused.contains("`--site` must be given"), "{refused}");
        assert!(of("labs.csv").is_err());
        assert_eq!(
            of("--cutoff=50 --site=\"New York\"").as_deref(),
            Ok("Ran 3 statements of study.r8.\n  New: `cutoff`, `site`, `unused`, `b`, and `c`.")
        );
        assert!(session.is_constant("cutoff"));
        let message = session.save(&saved, 0).expect("a file");
        assert!(
            message.contains("The comments of the block `args` were left out."),
            "{message}"
        );
        // The default of `unused` is the script's own.
        let changed = "\n  `cutoff` is saved with `50`, the value of this run.\n  `site` is saved with \
                       `\"New York\"`, the value of this run.\n";
        assert!(
            message.contains(changed) && !message.contains("`unused`"),
            "{message}"
        );
        let written = std::fs::read_to_string(&saved).expect("the file");
        let block = "args {\n  /// Why.\n  #[description(\"The cutoff.\")]\n  cutoff: double = \
                     50,\n  site: string = \"New York\",\n  unused: integer = 1,\n}\n\n# %% b\n";
        assert!(written.starts_with(block), "{written}");
        let mut again = Session::of_file();
        run(&mut again, &written);
        assert_eq!(again.get("b").map(Value::text).as_deref(), Some("100.0"));
        // The arguments that a value needs alone, and a later value of one.
        run(&mut session, "const cutoff = 1.5");
        run(&mut session, "b = cutoff * 2");
        session.save(&saved, 0).expect("a file");
        let written = std::fs::read_to_string(&saved).expect("the file");
        assert!(written.starts_with("args {\n  site: string"), "{written}");
        assert!(written.contains("const cutoff = 1.5\n"), "{written}");
        session.save(&format!("{saved} c"), 0).expect("a file");
        let written = std::fs::read_to_string(&saved).expect("the file");
        assert_eq!(
            written,
            "args {\n  site: string = \"New York\",\n}\n\n# %% c\nc = site\n"
        );
        // A long value is saved whole.
        let long: Vec<_> = (0..500).map(|i| format!("\"site {i}\"")).collect();
        let long = format!("[{}]", long.join(", "));
        std::fs::write(&file, "args {sites: Array<string>}").expect("a file");
        let mut other = Session::new();
        let given = format!("{file} --sites={long}");
        other
            .run_file(&given, &mut Transcript::default(), &mut |_| Ok(()))
            .expect("a run");
        let many = place.file("many.r8");
        other.save(&many, 0).expect("a file");
        let mut again = Session::of_file();
        let text = std::fs::read_to_string(&many).expect("the file");
        run(&mut again, &text);
        assert_eq!(again.get("sites").map(Value::text), Some(long));
    }

    /// A file gives a constant of the session a value by `const` alone.
    #[test]
    fn a_file_keeps_the_constants_of_the_session() {
        let place = Directory::new("kept-constant");
        let file = place.file("clean.r8");
        let mut session = Session::new();
        run(&mut session, "const a = 1");
        run(&mut session, "b = a");
        let mut of_file = |text: &str| {
            std::fs::write(&file, text).expect("a file");
            let ran = session.run_file(&file, &mut Transcript::default(), &mut |_| Ok(()));
            let a = session.get("a").map(Value::text).unwrap_or_default();
            let of = |m: String| {
                (
                    m.replace(&file, "clean.r8"),
                    a.clone(),
                    session.is_constant("a"),
                )
            };
            ran.map(of).map_err(of)
        };
        let (refused, a, _) = of_file("c = 1\na = 2").expect_err("a refusal");
        assert_eq!(
            (refused.as_str(), a.as_str()),
            (
                "`a` is a constant of this session, and line 2 of clean.r8 gives it a value without \
                 `const`.\n  Suggestion: write `const` before the name in clean.r8, or run \
                 `remove(a)` first",
                "1"
            )
        );
        let (message, a, is_constant) = of_file("const a = 2").expect("a run");
        assert!(message.ends_with("Replaced: `a`.\n  `b` was made with an earlier value of `a`."));
        assert_eq!((a.as_str(), is_constant), ("2", true));
    }

    /// A file runs without the names of the session, whose names and log it then joins.
    #[test]
    fn a_file_runs_in_a_session_of_its_own() {
        let place = Directory::new("run");
        let file = place.file("clean.r8");
        let write = |text: &str| std::fs::write(&file, text).expect("a file");
        let mut session = Session::new();
        run(&mut session, "limit = 5\nhigh = 1");
        write("\u{feff}# %% cutoff\ncutoff = 10 # mg/L\n\nhigh = cutoff * 2\nhigh\n");
        let mut out = Transcript::default();
        let message = session
            .run_file(&file, &mut out, &mut |_| Ok(()))
            .expect("a run");
        let names = "New: `cutoff`.\n  Replaced: `high`.";
        assert_eq!(message, format!("Ran 3 statements of {file}.\n  {names}"));
        assert!(out.text().ends_with("20\n"), "{}", out.text());
        assert_eq!(session.log().needed_by("high"), Some(vec![2, 3]));
        assert_eq!(session.log().entries()[4].reads(), [3]);

        let saved = format!("{} high", place.file("saved.r8"));
        let message = session.save(&saved, 0).expect("a file");
        assert!(message.ends_with("clean.r8 were left out."), "{message}");
        let saved = format!("{} limit", place.file("limit.r8"));
        let message = session.save(&saved, 0).expect("a file");
        assert!(!message.contains("left out"), "{message}");

        // A failure leaves the session as it was.
        write("cutoff = 30\nlow = limit\n");
        let refused = session
            .run_file(&file, &mut out, &mut |_| Ok(()))
            .expect_err("a refusal");
        assert!(refused.contains("2 | low = limit"), "{refused}");
        assert!(refused.starts_with("`limit` has no value in "), "{refused}");
        assert_eq!(session.get("cutoff").map(|v| v.text()), Some("10".into()));
        assert_eq!(session.log().entries().len(), 5);
        let refused = session.run_file(&place.file("claen.r8"), &mut out, &mut |_| Ok(()));
        let refused = path_text(refused.expect_err("a refusal"));
        assert!(
            refused.ends_with(&format!("write `:run {file}`")),
            "{refused}"
        );
        for wrong in ["", "a.r8 b.r8", "my script.r8"] {
            let refused = session
                .run_file(wrong, &mut out, &mut |_| Ok(()))
                .expect_err("a refusal");
            assert!(
                refused.starts_with("`:run` must be given one file"),
                "{refused}"
            );
        }
    }

    /// A file that a script reads and a statement of the prompt wrote needs that statement.
    #[test]
    fn a_script_reads_what_the_session_wrote() {
        let place = Directory::new("reads");
        let (labs, file) = (place.file("labs.csv"), place.file("a.r8"));
        std::fs::write(&labs, "id,crp\n1,2.5\n").expect("a file");
        let mut session = Session::new();
        let copy = place.file("copy.csv");
        run(
            &mut session,
            &format!("read_table(\"{labs}\") |> write_table(\"{copy}\")"),
        );
        std::fs::write(&file, format!("copy = read_table(\"{copy}\")\n")).expect("a file");
        let ran = session.run_file(&file, &mut Transcript::default(), &mut |_| Ok(()));
        assert!(ran.is_ok(), "{ran:?}");
        assert_eq!(session.log().needed_by("copy"), Some(vec![0, 1]));
    }

    #[test]
    fn a_command_completes_its_file_and_its_name() {
        let place = Directory::new("complete");
        for name in ["clean.r8", "my script.r8", "labs.csv"] {
            std::fs::write(place.file(name), "").expect("a file");
        }
        let mut session = Session::new();
        run(&mut session, "high = 1\nhits = 2");
        let after = |text: &str| -> Vec<String> {
            let found = session.completions(text, text.len());
            found.into_iter().map(|c| c.text).collect()
        };
        let (clean, script) = (place.file("clean.r8"), place.file("my script.r8"));
        let script = format!("\"{script}\"");
        assert_eq!(
            after(&format!(":run {}", place.file(""))),
            [clean.clone(), script.clone()]
        );
        assert_eq!(after(&format!(":run \"{}", place.file("my"))), [script]);
        assert!(after(&format!(":run {clean}")).is_empty());
        assert_eq!(after(&format!(":hash {}", place.file("cl"))), [clean]);
        assert_eq!(after(":save clean.r8 "), ["high", "hits"]);
        assert_eq!(after(":save \"my script.r8\" hig"), ["high"]);
        for text in [
            ":save ",
            ":save hi",
            ":save \"my hi",
            ":save clean.r8 high ",
        ] {
            assert!(after(text).is_empty(), "{text}");
        }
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
            ("/a/runs", "/a", "runs", "."),
        ] {
            assert_eq!(seen_from(Path::new(now), Path::new(from), path), seen);
        }
    }

    /// The code holds what the last statement needs, and draws the same from any directory.
    #[test]
    fn the_code_of_a_statement_runs_in_a_new_session_from_any_directory() {
        let directory = Directory::new("code");
        let from = place_of(&directory.0);
        std::fs::write(from.join("labs.csv"), "age,crp\n40,1.5\n52,2.5\n").expect("a file");
        let used = |text: &str, path: &str, is_written| {
            let start = text.find(path).expect("a path") as u32;
            let end = start + path.len() as u32;
            vec![FileUse {
                path: "labs.csv".into(),
                from: from.clone(),
                place: from.join("labs.csv"),
                at: SourceSpan { start, end },
                is_written,
                is_replaced: false,
            }]
        };
        let mut log = Log::default();
        let mut add = |text: &str, name, reads: &str, files| {
            log.add(text, "", name, false, &[reads.into()], files);
        };
        add("cutoff = 41", Some("cutoff"), "", vec![]);
        add("other = 1", Some("other"), "", vec![]);
        let write = "[1] |> write_table(\"labs.csv\")";
        add(write, None, "other", used(write, "\"labs.csv\"", true));
        let read = "labs = read_table(\"labs.csv\")";
        add(read, Some("labs"), "", used(read, "\"labs.csv\"", false));
        let draw = "labs |>\n  filter(age < @cutoff) |> draw_scatter(age, crp)";
        add(&format!("p = {draw}"), Some("p"), "labs", vec![]);
        add("p", None, "p", vec![]);
        let named = "of_name = read_table(path)";
        add(named, Some("of_name"), "", used(named, "path", false));

        let code = log.code_of(5);
        let place = below_home(&from.join("labs.csv"));
        let expected = "cutoff = 41\n# The next line reads a file that an earlier statement wrote. \
                        That statement is left out, since the file is there.\nlabs = \
                        read_table(\"labs.csv\")\np = ";
        let expected = format!("{expected}{draw}\np\n").replace("labs.csv", &place);
        assert_eq!(code.replace("\\\\", "\\"), expected);
        run(&mut Session::new(), &code);
        let of_name = log.code_of(6);
        let (_, of_name) = of_name.split_once('\n').expect("the comment on the write");
        let (comment, statement) = of_name.split_once('\n').expect("two lines");
        assert!(
            comment.starts_with("# The path in the next line starts at ")
                && comment.contains("code-"),
            "{comment}"
        );
        assert_eq!(statement, format!("{named}\n"));
    }

    #[test]
    fn a_path_in_the_home_directory_starts_with_a_tilde() {
        let home = std::env::home_dir().expect("a home");
        assert_eq!(below_home(&home.join("study/labs.csv")), "~/study/labs.csv");
        assert_eq!(below_home(&home), "~");
        let beside = home.with_extension("other");
        assert_eq!(below_home(&beside), beside.to_string_lossy());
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
