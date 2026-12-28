//! The hook through which a host ends a long walk of a value, such as on the
//! user's interrupt: the walks call [`tick`] per nested value and per block of
//! elements, and a hook that a host sets is called at a multiple of [`TICKS`]
//! ticks, at most once per [`HOOK_GAP`]. A hook ends the walk by unwinding. A
//! count of steps that take any time each, such as the calls of a typed
//! function, reports at the time-gated points of a [`Stride`], where the hook
//! is called too.
//!
//! The progress line of the open maps, which a host's console draws at those
//! points: [`line_text`] composes it from the stack of [`Level`]s, outermost
//! first, as one line of spans with roles that the host encodes with its
//! theme; [`redraw`] and [`clear`] give the text that writes it over the line
//! shown and that clears it, by a carriage return.

use std::cell::Cell;
use std::time::{Duration, Instant};

use crate::text::{Line, Role, Span, Text};

/// The ticks between two calls of the hook.
pub const TICKS: u32 = 1 << 14;

/// The least time between two calls of the hook, so that a host's check, such
/// as R's evaluation of `tryCatch()` in about 7 µs, takes under 0.1% of a walk
/// whose steps are short.
pub const HOOK_GAP: Duration = Duration::from_millis(10);

/// The time from the start of counted work, such as a map of a typed function,
/// before which a host shows nothing of it: neither a report nor a line.
pub const QUIET: Duration = Duration::from_millis(200);

thread_local! {
    static HOOK: Cell<Option<fn()>> = const { Cell::new(None) };
    static COUNT: Cell<u32> = const { Cell::new(0) };
    /// The time of the hook's last call on this thread.
    static CALLED: Cell<Option<Instant>> = const { Cell::new(None) };
}

/// Sets the hook of this thread, and returns the earlier one.
pub fn set_hook(hook: Option<fn()>) -> Option<fn()> {
    HOOK.replace(hook)
}

/// Counts one step of a walk.
#[inline]
pub fn tick() {
    let n = COUNT.get().wrapping_add(1);
    COUNT.set(n);
    if n.is_multiple_of(TICKS) {
        call();
    }
}

/// Counts a block of elements, which is as long as many steps.
#[inline]
pub fn tick_block() {
    let n = COUNT.get().wrapping_add(64);
    COUNT.set(n);
    if n % TICKS < 64 {
        call();
    }
}

/// Calls the hook, after a step that is as long as many, where [`HOOK_GAP`]
/// has passed since its last call.
#[cold]
pub fn call() {
    if let Some(f) = HOOK.get() {
        let now = Instant::now();
        if CALLED
            .get()
            .is_some_and(|t| now.duration_since(t) < HOOK_GAP)
        {
            return;
        }
        CALLED.set(Some(now));
        f();
    }
}

/// The report points of a count of steps, such as the calls of a typed
/// function in a map. The clock is read only where the count reaches the next
/// point, which a stride of steps sets: a point within 0.05 s of the last
/// report doubles the stride and reports nothing; a later one reports, and
/// halves the stride when it comes after 0.2 s. Reports thus come 0.05 to about
/// 0.2 s apart, and a count that ends within 0.05 s reports nothing. A host
/// that shows the count from its first report after [`QUIET`] shows nothing of
/// one that ends within 0.05 s of a report before it. At each
/// report the hook is called where [`HOOK_GAP`] has passed since its last
/// call, so that a host ends the work on the user's interrupt whatever a step
/// takes.
#[derive(Debug)]
pub struct Stride {
    next_at: u64,
    stride: u64,
    last: Instant,
}

impl Default for Stride {
    fn default() -> Self {
        Self::new()
    }
}

impl Stride {
    /// A count whose first point is its first step, timed from its creation.
    pub fn new() -> Stride {
        Stride::starting(Instant::now())
    }

    /// A count that starts at `now`.
    fn starting(now: Instant) -> Stride {
        Stride {
            next_at: 1,
            stride: 1,
            last: now,
        }
    }

    /// The steps from `done` to the next point, at least 1.
    #[inline]
    pub fn remaining(&self, done: u64) -> u64 {
        self.next_at.saturating_sub(done).max(1)
    }

    /// Whether `done` steps make a report: they reach the next point, at least
    /// 0.05 s after the last report. [`call()`] runs at a report.
    #[inline]
    pub fn advance_to(&mut self, done: u64) -> bool {
        if done < self.next_at {
            return false;
        }
        self.at_point(done, Instant::now())
    }

    /// Whether the point that `done` steps reach at `now` makes a report.
    #[cold]
    fn at_point(&mut self, done: u64, now: Instant) -> bool {
        let gap = now.duration_since(self.last).as_secs_f64();
        if gap < 0.05 {
            self.stride = self.stride.saturating_mul(2);
            self.next_at = done.saturating_add(self.stride);
            return false;
        }
        if gap > 0.2 {
            self.stride = (self.stride / 2).max(1);
        }
        self.next_at = done.saturating_add(self.stride);
        self.last = now;
        call();
        true
    }
}

/// An open map of the progress line: its label, the qualified name of the
/// function whose work it counts, such as `"R8::map"`, the steps done of
/// their total, and its start, in seconds on the host's clock. The line shows
/// the label and the steps, and leaves out the kind, which a host's own
/// display of the stack may show.
#[derive(Debug, Clone, PartialEq)]
pub struct Level {
    /// The label, the name of the typed function mapped.
    pub label: String,
    /// The qualified name of the function whose work the level counts.
    pub kind: String,
    /// The steps done.
    pub done: u64,
    /// The steps in all.
    pub total: u64,
    /// The start of the map, in seconds on the clock of `now` in
    /// [`line_text`].
    pub started: f64,
}

/// The frames of the spinner, one for each draw of the line: braille dots,
/// and a turning bar where the output is ASCII.
const SPINNER: [&str; 10] = [
    "\u{280B}", "\u{2819}", "\u{2839}", "\u{2838}", "\u{283C}", "\u{2834}", "\u{2826}", "\u{2827}",
    "\u{2807}", "\u{280F}",
];
const SPINNER_ASCII: [&str; 4] = ["|", "/", "-", "\\"];

/// The fraction of the work of the stack `levels` that is done: that of the
/// outermost level, in which each step in flight counts by the fraction done
/// of the level inside it, `(done + inner) / total`, and a level whose steps
/// are all done counts 1. A level of total 0 inside another counts 0; `None`
/// where the stack is empty or the outermost level's total is 0.
pub fn fraction_done(levels: &[Level]) -> Option<f64> {
    if levels.first()?.total == 0 {
        return None;
    }
    let mut f = 0.0;
    for l in levels.iter().rev() {
        f = if l.total == 0 {
            0.0
        } else if l.done >= l.total {
            1.0
        } else {
            (l.done as f64 + f) / l.total as f64
        };
    }
    Some(f)
}

/// The time left of the work of the stack `levels` at `now`, in seconds: the
/// elapsed time of the outermost level times `(1 - f) / f`, where `f` is the
/// fraction done ([`fraction_done`]), the estimate of steps of equal
/// duration. `None` before any step is done.
pub fn time_left(levels: &[Level], now: f64) -> Option<f64> {
    let f = fraction_done(levels)?;
    if f <= 0.0 {
        return None;
    }
    let elapsed = (now - levels[0].started).max(0.0);
    Some(elapsed * (1.0 - f) / f)
}

/// A duration in seconds as a clock shows it, rounded to the second: `0:41`,
/// `12:05`, `1:02:41`.
pub fn clock(seconds: f64) -> String {
    let s = if seconds.is_finite() {
        seconds.max(0.0).round() as u64
    } else {
        0
    };
    let (h, m, sec) = (s / 3600, (s % 3600) / 60, s % 60);
    if h > 0 {
        format!("{h}:{m:02}:{sec:02}")
    } else {
        format!("{m}:{sec:02}")
    }
}

/// `(path, read, size, seconds) -> line`: the line of a read of the contents of the file or
/// the directory `path`, of which `read` bytes are read after `seconds`:
///
/// ``Reading `s1.bam`: 1.20 GiB of 4.80 GiB (0:12 elapsed, 0:36 left)``
///
/// The time left assumes that the rest is read at the same rate. Without `size`, the number
/// of the bytes to read, the line states the elapsed time alone.
pub fn read_text(path: &str, read: u64, size: Option<u64>, seconds: f64) -> String {
    transfer_text("Reading", path, read, size, seconds)
}

/// [`read_text()`] of the copy of the contents of `path`:
///
/// ``Copying `s1.bam`: 1.20 GiB of 4.80 GiB (0:12 elapsed, 0:36 left)``
pub fn copy_text(path: &str, copied: u64, size: u64, seconds: f64) -> String {
    transfer_text("Copying", path, copied, Some(size), seconds)
}

fn transfer_text(does: &str, path: &str, read: u64, size: Option<u64>, seconds: f64) -> String {
    let path = crate::text::escape_controls(path);
    let (elapsed, done) = (clock(seconds), crate::text::format_size(read));
    match size.filter(|size| (1..=*size).contains(&read)) {
        Some(size) => {
            let left = clock(seconds * (size - read) as f64 / read as f64);
            let size = crate::text::format_size(size);
            format!("{does} `{path}`: {done} of {size} ({elapsed} elapsed, {left} left)")
        }
        None => format!("{does} `{path}`: {done} ({elapsed} elapsed)"),
    }
}

/// `(workflow, read, seconds) -> line`: the line of the read of the files that a run of
/// `workflow` needs, before it starts:
///
/// ``Reading the files of `sorted`: 1.20 GiB (0:12 elapsed)``
pub fn run_files_text(workflow: &str, read: u64, seconds: f64) -> String {
    let (elapsed, done) = (clock(seconds), crate::text::format_size(read));
    format!("Reading the files of `{workflow}`: {done} ({elapsed} elapsed)")
}

/// What a [`ReadLine`] tells of.
enum Read<'p> {
    /// A file or a directory, by its path, and its size where it is known.
    Path(&'p str, Option<u64>),
    /// The copy of a file or a directory, by its path and its size.
    Copy(&'p str, u64),
    /// The files that a run of this workflow needs.
    Run(&'p str),
}

/// The line of a read of the contents of a file, of a directory, or of the files of a run, or
/// of a copy,
/// which a host shows for a long read alone.
pub struct ReadLine<'p> {
    of: Read<'p>,
    read: u64,
    start: Instant,
    /// The time of the last line; `None` before the first.
    shown: Option<Instant>,
}

impl<'p> ReadLine<'p> {
    /// The time from the start of a read before which no line shows it.
    pub const QUIET: Duration = Duration::from_millis(500);

    /// The least time between two lines of a read.
    const GAP: Duration = Duration::from_millis(100);

    /// `(path, size, start) -> line`: the line of a read of `path` that begins at `start`, of
    /// `size` bytes where they are known before the read.
    pub fn new(path: &'p str, size: Option<u64>, start: Instant) -> ReadLine<'p> {
        ReadLine::of(Read::Path(path, size), start)
    }

    /// `(workflow, start) -> line`: the line of the read of the files that a run of `workflow`
    /// needs, which begins at `start`.
    pub fn of_run(workflow: &'p str, start: Instant) -> ReadLine<'p> {
        ReadLine::of(Read::Run(workflow), start)
    }

    /// `(path, size, start) -> line`: the line of the copy of `path`, of `size` bytes, which
    /// begins at `start`.
    pub fn of_copy(path: &'p str, size: u64, start: Instant) -> ReadLine<'p> {
        ReadLine::of(Read::Copy(path, size), start)
    }

    fn of(of: Read<'p>, start: Instant) -> ReadLine<'p> {
        ReadLine {
            of,
            read: 0,
            start,
            shown: None,
        }
    }

    /// `(bytes, now) -> text`: counts `bytes` more, read by the time `now`, and gives the
    /// text of the line ([`read_text()`], [`run_files_text()`]) where one is due.
    pub fn add(&mut self, bytes: u64, now: Instant) -> Option<String> {
        self.read += bytes;
        let time = now.duration_since(self.start);
        let is_due = match self.shown {
            None => time >= Self::QUIET,
            Some(last) => now.duration_since(last) >= Self::GAP,
        };
        is_due.then(|| {
            self.shown = Some(now);
            let seconds = time.as_secs_f64();
            match self.of {
                Read::Path(path, size) => read_text(path, self.read, size, seconds),
                Read::Copy(path, size) => copy_text(path, self.read, size, seconds),
                Read::Run(workflow) => run_files_text(workflow, self.read, seconds),
            }
        })
    }

    /// Whether the host has shown a line, which it takes away at the end of the read.
    pub fn is_shown(&self) -> bool {
        self.shown.is_some()
    }
}

/// A level as the line shows it: its label, or none where the line is
/// shortened, and its steps, `37/100`.
struct Shown<'a> {
    label: Option<&'a str>,
    steps: String,
}

/// The spans of a line: the spinner's glyph; `…` and a separator where outer
/// levels are left out; the levels shown, joined by separators; and the
/// tail of times.
fn spans_of(
    glyph: &str,
    cut: bool,
    shown: &[Shown<'_>],
    tail: Option<&str>,
    unicode: bool,
) -> Vec<Span> {
    let sep = if unicode { " \u{203A} " } else { " > " };
    let mut spans = vec![
        Span::new(glyph, Role::Highlight),
        Span::new(" ", Role::Plain),
    ];
    if cut {
        spans.push(Span::new(
            if unicode { "\u{2026}" } else { "..." },
            Role::Muted,
        ));
        spans.push(Span::new(sep, Role::Muted));
    }
    for (i, s) in shown.iter().enumerate() {
        if i > 0 {
            spans.push(Span::new(sep, Role::Muted));
        }
        if let Some(label) = s.label {
            spans.push(Span::new(label, Role::Plain));
            spans.push(Span::new(" ", Role::Plain));
        }
        spans.push(Span::new(s.steps.clone(), Role::Strong));
    }
    if let Some(t) = tail {
        spans.push(Span::new(" ", Role::Plain));
        spans.push(Span::new(t, Role::Muted));
    }
    spans
}

/// The display width of spans.
fn width_of(spans: &[Span]) -> usize {
    spans
        .iter()
        .map(|s| crate::layout::display_width(&s.text))
        .sum()
}

/// The progress line of the open maps `levels`, outermost first, at `now`,
/// in seconds on the clock of their starts, in at most `width` display
/// columns, in characters outside ASCII where `unicode` holds, with the
/// spinner at its frame `frame`, which the host advances at each draw:
///
/// `⠹ pkgr::cv_fold 2/5 › pkgr::fit 37/100 (0:12 elapsed, 0:41 left)`
///
/// Each level shows its label and its steps done of their total; the tail
/// shows the elapsed time of the outermost level and the time left of the
/// stack ([`time_left`]), or the elapsed time alone before a step is done.
/// Where the line is wider than `width`, it is shortened in this order until
/// it fits: the tail keeps the time left alone; the outer levels lose their
/// labels, outermost first; the outer levels are left out, outermost first,
/// behind `…`; the tail is left out; the deepest level's label is cut; and
/// last, the plain text is cut. The deepest level's steps stay to the last
/// step. The spinner has the role [`Role::Highlight`], each level's steps
/// [`Role::Strong`], and the separators and the tail [`Role::Muted`]. An
/// empty stack gives one empty line.
pub fn line_text(levels: &[Level], now: f64, width: usize, unicode: bool, frame: u64) -> Text {
    let one = |spans: Vec<Span>| Text {
        lines: vec![Line::new(0, spans)],
    };
    if levels.is_empty() {
        return one(Vec::new());
    }
    let glyph = if unicode {
        SPINNER[(frame % SPINNER.len() as u64) as usize]
    } else {
        SPINNER_ASCII[(frame % SPINNER_ASCII.len() as u64) as usize]
    };
    // A label in one line: each control character escaped, a line break as
    // `\n` (`crate::text::escape_controls()`).
    let labels: Vec<String> = levels
        .iter()
        .map(|l| crate::text::escape_controls(&l.label).into_owned())
        .collect();
    let steps: Vec<String> = levels
        .iter()
        .map(|l| {
            format!(
                "{}/{}",
                crate::message::group_digits(l.done.min(l.total)),
                crate::message::group_digits(l.total)
            )
        })
        .collect();
    let elapsed = clock(now - levels[0].started);
    let left = time_left(levels, now).map(clock);
    let full = match &left {
        Some(l) => format!("({elapsed} elapsed, {l} left)"),
        None => format!("({elapsed} elapsed)"),
    };
    let short = match &left {
        Some(l) => format!("({l} left)"),
        None => full.clone(),
    };
    let n = levels.len();
    // The levels from `from`, the first `bare` of all levels without labels.
    let shown = |from: usize, bare: usize| -> Vec<Shown<'_>> {
        (from..n)
            .map(|i| Shown {
                label: (i >= bare || i == n - 1).then_some(labels[i].as_str()),
                steps: steps[i].clone(),
            })
            .collect()
    };
    let mut tries: Vec<Vec<Span>> = vec![
        spans_of(glyph, false, &shown(0, 0), Some(&full), unicode),
        spans_of(glyph, false, &shown(0, 0), Some(&short), unicode),
    ];
    for bare in 1..n {
        tries.push(spans_of(
            glyph,
            false,
            &shown(0, bare),
            Some(&short),
            unicode,
        ));
    }
    for from in 1..n {
        tries.push(spans_of(
            glyph,
            true,
            &shown(from, n),
            Some(&short),
            unicode,
        ));
    }
    tries.push(spans_of(glyph, n > 1, &shown(n - 1, 0), None, unicode));
    for spans in tries {
        if width_of(&spans) <= width {
            return one(spans);
        }
    }
    // The deepest level's label, cut to the room the rest leaves.
    let rest = width_of(&spans_of(
        glyph,
        n > 1,
        &[Shown {
            label: Some(""),
            steps: steps[n - 1].clone(),
        }],
        None,
        unicode,
    ));
    let room = width.saturating_sub(rest);
    let min = if unicode { 2 } else { 4 };
    if room >= min {
        let label = crate::layout::cut(&labels[n - 1], room, unicode);
        let spans = spans_of(
            glyph,
            n > 1,
            &[Shown {
                label: Some(&label),
                steps: steps[n - 1].clone(),
            }],
            None,
            unicode,
        );
        if width_of(&spans) <= width {
            return one(spans);
        }
    }
    let plain = Line::new(0, spans_of(glyph, n > 1, &shown(n - 1, 0), None, unicode)).plain();
    let mut cut = crate::layout::cut(&plain, width, unicode);
    if crate::layout::display_width(&cut) > width {
        // A width narrower than the ellipsis: the first characters that fit.
        cut.clear();
        let mut used = 0;
        for g in unicode_segmentation::UnicodeSegmentation::graphemes(plain.as_str(), true) {
            used += crate::layout::display_width(g);
            if used > width {
                break;
            }
            cut.push_str(g);
        }
    }
    one(vec![Span::new(cut, Role::Plain)])
}

/// The display width of the plain text of the line `text`, which
/// [`redraw`] and [`clear`] take.
pub fn width(text: &Text) -> usize {
    text.lines
        .first()
        .map_or(0, |l| crate::layout::display_width(&l.plain()))
}

/// The text that writes the encoded line `line`, of display width `width`,
/// over the line shown, of width `shown`: a carriage return, the line, and
/// spaces over the rest of the line shown, so that a console that ignores
/// the sequence that erases to the end of a line shows no remnant.
pub fn redraw(line: &str, width: usize, shown: usize) -> String {
    format!("\r{line}{}", " ".repeat(shown.saturating_sub(width)))
}

/// The text that clears the line shown, of display width `shown`: a carriage
/// return, spaces over the line, and a carriage return, which leaves the
/// cursor at the start of the empty line.
pub fn clear(shown: usize) -> String {
    format!("\r{}\r", " ".repeat(shown))
}

#[cfg(test)]
mod tests {
    use super::{
        Level, clear, clock, fraction_done, line_text, read_text, redraw, time_left, width,
    };
    use super::{QUIET, Stride};
    use std::time::{Duration, Instant};

    #[test]
    fn a_line_of_a_read_states_its_size_and_its_times() {
        let mib = 1 << 20;
        assert_eq!(
            read_text("s1.bam", 25 * mib, Some(100 * mib), 12.0),
            "Reading `s1.bam`: 25.0 MiB of 100 MiB (0:12 elapsed, 0:36 left)"
        );
        assert!(
            super::copy_text("s1.bam", mib, mib, 1.0).starts_with("Copying `s1.bam`: 1.00 MiB of")
        );
        // Without a size, before the first byte, and in a file that grew after its size was read.
        for (read, size) in [(25, None), (0, Some(100)), (101, Some(100))] {
            let line = read_text("runs", read * mib, size.map(|s| s * mib), 12.0);
            assert!(line.ends_with("B (0:12 elapsed)"), "{line}");
        }
        assert!(
            read_text("a\u{1b}[2J", 1, None, 1.0)
                .chars()
                .all(|c| !c.is_control())
        );
    }

    #[test]
    fn the_hook_is_called_at_most_once_per_gap() {
        use super::{HOOK_GAP, TICKS, call, set_hook, tick};
        use std::cell::Cell;
        use std::time::Instant;
        thread_local! {
            static CALLS: Cell<u32> = const { Cell::new(0) };
        }
        fn count() {
            CALLS.set(CALLS.get() + 1);
        }
        let before = set_hook(Some(count));
        // Ticks of 8 calls of the hook, within one gap or over a few.
        let start = Instant::now();
        for _ in 0..8 * TICKS {
            tick();
        }
        let gaps = (start.elapsed().as_secs_f64() / HOOK_GAP.as_secs_f64()) as u32;
        let calls = CALLS.get();
        assert!(
            (1..=gaps + 1).contains(&calls),
            "{calls} calls in {gaps} gaps"
        );
        // After a gap, the next call calls the hook.
        std::thread::sleep(HOOK_GAP);
        call();
        assert_eq!(CALLS.get(), calls + 1);
        set_hook(before);
    }

    fn level(label: &str, done: u64, total: u64, started: f64) -> Level {
        Level {
            label: label.to_string(),
            kind: "R8::map".to_string(),
            done,
            total,
            started,
        }
    }

    fn plain(levels: &[Level], now: f64, width: usize, unicode: bool) -> String {
        crate::text::encode_plain(&line_text(levels, now, width, unicode, 0))
    }

    #[test]
    fn one_level_shows_its_steps_and_the_times() {
        let levels = [level("pkgr::fit", 25, 100, 0.0)];
        // A quarter done in 10 s: 30 s left.
        assert_eq!(time_left(&levels, 10.0), Some(30.0));
        assert_eq!(
            plain(&levels, 10.0, 80, true),
            "\u{280B} pkgr::fit 25/100 (0:10 elapsed, 0:30 left)"
        );
        let text = line_text(&levels, 10.0, 80, true, 0);
        let roles: Vec<_> = text.lines[0].spans.iter().map(|s| s.role).collect();
        use crate::text::Role::*;
        assert_eq!(
            roles,
            vec![Highlight, Plain, Plain, Plain, Strong, Plain, Muted]
        );
        // The spinner turns with the frame.
        let next = line_text(&levels, 10.0, 80, true, 1);
        assert_eq!(next.lines[0].spans[0].text, "\u{2819}");
        let digits = [level("f", 12_345, 1_000_000, 0.0)];
        assert!(plain(&digits, 1.0, 80, true).contains("12,345/1,000,000"));
    }

    #[test]
    fn nested_levels_form_a_breadcrumb_and_the_time_left_of_the_stack() {
        let levels = [
            level("pkgr::cv_fold", 2, 5, 0.0),
            level("pkgr::fit", 50, 100, 8.0),
        ];
        // 2.5 of 5 folds done in 10 s: 10 s left.
        assert_eq!(fraction_done(&levels), Some(0.5));
        assert_eq!(time_left(&levels, 10.0), Some(10.0));
        assert_eq!(
            plain(&levels, 10.0, 80, true),
            "\u{280B} pkgr::cv_fold 2/5 \u{203A} pkgr::fit 50/100 (0:10 elapsed, 0:10 left)"
        );
        // Three levels: the step in flight of each level counts by the level
        // inside it.
        let three = [
            level("a", 1, 2, 0.0),
            level("b", 1, 2, 1.0),
            level("c", 1, 2, 2.0),
        ];
        assert_eq!(fraction_done(&three), Some((1.0 + (1.0 + 0.5) / 2.0) / 2.0));
    }

    #[test]
    fn a_line_wider_than_the_width_shortens_the_outer_levels_first() {
        let levels = [
            level("pkgr::cross_validate", 2, 5, 0.0),
            level("pkgr::tune", 3, 10, 1.0),
            level("pkgr::fit", 50, 100, 2.0),
        ];
        let at = |w: usize| plain(&levels, 10.0, w, false);
        assert_eq!(
            at(89),
            "| pkgr::cross_validate 2/5 > pkgr::tune 3/10 > pkgr::fit 50/100 (0:10 elapsed, 0:11 left)"
        );
        // The tail keeps the time left alone.
        assert_eq!(
            at(88),
            "| pkgr::cross_validate 2/5 > pkgr::tune 3/10 > pkgr::fit 50/100 (0:11 left)"
        );
        // The outer levels lose their labels, outermost first.
        assert_eq!(
            at(74),
            "| 2/5 > pkgr::tune 3/10 > pkgr::fit 50/100 (0:11 left)"
        );
        assert_eq!(at(53), "| 2/5 > 3/10 > pkgr::fit 50/100 (0:11 left)");
        // Then they are left out, outermost first.
        assert_eq!(at(42), "| ... > pkgr::fit 50/100 (0:11 left)");
        assert_eq!(
            plain(&levels, 10.0, 42, true),
            "\u{280B} \u{2026} \u{203A} 3/10 \u{203A} pkgr::fit 50/100 (0:11 left)"
        );
        // Then the tail, and then the deepest level's label is cut.
        assert_eq!(at(35), "| ... > pkgr::fit 50/100");
        assert_eq!(at(20), "| ... > pk... 50/100");
        assert_eq!(at(10), "| ... >...");
        for w in 0..100 {
            let line = at(w);
            assert!(line.chars().count() <= w, "{w}: {line}");
            let line = plain(&levels, 10.0, w, true);
            assert!(crate::layout::display_width(&line) <= w, "{w}: {line}");
        }
        // Characters outside ASCII count by their display width.
        let wide = [level("\u{6A21}\u{578B}", 1, 2, 0.0)];
        let line = plain(&wide, 1.0, 12, true);
        assert_eq!(line, "\u{280B} \u{6A21}\u{578B} 1/2");
        assert_eq!(crate::layout::display_width(&line), 10);
    }

    #[test]
    fn an_ascii_line_writes_no_character_outside_ascii() {
        let levels = [level("outer", 1, 3, 0.0), level("inner", 4, 8, 0.5)];
        for frame in 0..8 {
            let line = crate::text::encode_plain(&line_text(&levels, 2.0, 80, false, frame));
            assert!(line.is_ascii(), "{line}");
        }
        assert_eq!(
            plain(&levels, 2.0, 80, false),
            "| outer 1/3 > inner 4/8 (0:02 elapsed, 0:02 left)"
        );
        let unicode = plain(&levels, 2.0, 80, true);
        assert!(unicode.contains(" \u{203A} "));
    }

    #[test]
    fn a_total_of_zero_and_a_level_done_give_their_times() {
        // A total of 0: no estimate, the elapsed time alone.
        let zero = [level("f", 0, 0, 0.0)];
        assert_eq!(fraction_done(&zero), None);
        assert_eq!(plain(&zero, 3.0, 80, false), "| f 0/0 (0:03 elapsed)");
        // Inside another level, a level of total 0 counts nothing.
        let inside = [level("outer", 1, 4, 0.0), level("f", 0, 0, 1.0)];
        assert_eq!(fraction_done(&inside), Some(0.25));
        // Before a step is done, the elapsed time alone.
        let fresh = [level("f", 0, 10, 0.0)];
        assert_eq!(time_left(&fresh, 1.0), None);
        assert_eq!(plain(&fresh, 1.0, 80, false), "| f 0/10 (0:01 elapsed)");
        // Every step done: no time left; more steps than the total show the
        // total.
        let done = [level("f", 10, 10, 0.0)];
        assert_eq!(time_left(&done, 4.0), Some(0.0));
        assert_eq!(
            plain(&done, 4.0, 80, false),
            "| f 10/10 (0:04 elapsed, 0:00 left)"
        );
        let over = [level("f", 12, 10, 0.0)];
        assert!(plain(&over, 4.0, 80, false).contains("f 10/10"));
        // An empty stack gives an empty line.
        assert_eq!(plain(&[], 1.0, 80, false), "");
    }

    #[test]
    fn clocks_and_the_text_that_redraws_and_clears() {
        assert_eq!(clock(0.4), "0:00");
        assert_eq!(clock(41.0), "0:41");
        assert_eq!(clock(725.0), "12:05");
        assert_eq!(clock(3761.0), "1:02:41");
        assert_eq!(clock(f64::NAN), "0:00");
        assert_eq!(clock(-3.0), "0:00");
        let one = [level("f", 1, 2, 0.0)];
        // `⠋ f 1/2 (0:01 elapsed, 0:01 left)`
        assert_eq!(width(&line_text(&one, 1.0, 80, true, 0)), 33);
        assert_eq!(redraw("abc", 3, 5), "\rabc  ");
        assert_eq!(redraw("abcdef", 6, 5), "\rabcdef");
        assert_eq!(clear(3), "\r   \r");
    }

    #[test]
    fn a_stride_doubles_while_points_come_quickly() {
        let mut s = Stride::new();
        let mut done = 0;
        let mut points = 0;
        for _ in 0..1_000 {
            done += 1;
            if done >= s.next_at {
                points += 1;
            }
            assert!(!s.advance_to(done), "a report within 0.05 s");
        }
        // Points 1, 2, 4, ... steps apart: about log2 of the steps.
        assert!(points <= 11, "{points}");
        assert!(s.remaining(done) >= 1);
    }

    /// The times in ms at which a count whose steps end at `ends`, in ms from
    /// its start, reports.
    fn reports(ends: impl IntoIterator<Item = u64>) -> Vec<u64> {
        let start = Instant::now();
        let mut s = Stride::starting(start);
        let mut at = Vec::new();
        for (i, ms) in ends.into_iter().enumerate() {
            let done = i as u64 + 1;
            if done >= s.next_at && s.at_point(done, start + Duration::from_millis(ms)) {
                at.push(ms);
            }
        }
        at
    }

    /// The reports at which a host shows the count.
    fn shown(ends: impl IntoIterator<Item = u64>) -> Vec<u64> {
        let quiet = QUIET.as_millis() as u64;
        reports(ends)
            .into_iter()
            .filter(|ms| *ms >= quiet)
            .collect()
    }

    #[test]
    fn two_reports_are_at_least_50_ms_apart() {
        for step in [1, 7, 20, 49, 50, 51, 120, 300] {
            let at = reports((1..=2_000 / step).map(|i| i * step));
            assert!(!at.is_empty(), "{step}");
            assert!(at[0] >= 50, "{step}: {at:?}");
            assert!(at.windows(2).all(|w| w[1] - w[0] >= 50), "{step}: {at:?}");
        }
        // The point at 49 ms doubles the stride, so the next one is the third
        // step's.
        assert_eq!(reports([49, 50, 99, 100]), [99]);
    }

    #[test]
    fn a_count_that_ends_soon_after_the_quiet_time_may_show_nothing() {
        // The step at 210 ms ends within 0.05 s of the report at 180 ms, which
        // the quiet time holds back.
        assert_eq!(reports([180, 210]), [180]);
        assert!(shown([180, 210]).is_empty());
        assert_eq!(shown([180, 230]), [230]);
        assert_eq!(shown([140, 200]), [200]);
        assert!(shown([199]).is_empty());
    }

    #[test]
    fn a_stride_halves_when_reports_come_slowly() {
        let mut s = Stride::new();
        s.stride = 8;
        s.next_at = 8;
        s.last = Instant::now() - Duration::from_millis(300);
        assert!(s.advance_to(8));
        assert_eq!(s.stride, 4);
        assert_eq!(s.remaining(8), 4);
    }
}
