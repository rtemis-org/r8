//! The lines that give each call of a step of a workflow a step of its own.

use rtemis_r8::diagnostic::Suggestion;
use rtemis_r8_lang::{Correction, corrected, format, parse, statements};
use rtemis_r8_run::tables::TABLE_FUNCTIONS;

use super::*;

/// The most characters of a line.
const WIDTH: usize = 80;

/// `(refusal, workflow, text, session) -> refusal`: `refusal` of a step of `w`, a statement of
/// `text`, with the edit that writes each call of the step as a step of its own, where the
/// workflow is then right, or refused for another step that such an edit corrects.
pub(super) fn with_steps(refusal: Refusal, w: &Workflow, text: &str, session: &Session) -> Refusal {
    let Refusal::Record { mut error, at } = refusal else {
        return refusal;
    };
    let correction = steps_of(w, text, at, session);
    if let Some(c) = &correction {
        let steps = [refuse::STEPS_IN_PLACE, "\n", &c.line].concat();
        error.suggestions = vec![Suggestion::words(steps)];
    }
    Refusal::Record { error, at }.corrected_by(correction)
}

/// The edit for the step that holds the place `at`. `None` for a step that begins no line, one
/// with a comment in it, which the edit would lose, and one that is refused after the edit too.
fn steps_of(w: &Workflow, text: &str, at: SourceSpan, session: &Session) -> Option<Correction> {
    let holds = |s: &&Statement| s.span().start <= at.start && at.end <= s.span().end;
    let step = w.steps().iter().find(holds)?;
    let place = step.span().start as usize..step.span().end as usize;
    let indent = &text[text[..place.start].rfind('\n')? + 1..place.start];
    // On one line, a comment takes the text after it.
    let joined = parse(&text[place.clone()].replace('\n', " ")).ok()?;
    if !indent.trim().is_empty() || !joined.statements().first()?.is_same(step) {
        return None;
    }
    let (name, value) = match step.kind() {
        StatementKind::Binding { name, value, .. } => (Some(name.name()), value),
        StatementKind::Value(value) => (None, value),
        _ => return None,
    };
    let names = w.steps().iter().filter_map(|s| match s.kind() {
        StatementKind::Binding { name, .. } => Some(name.name()),
        _ => None,
    });
    let taken: Vec<String> = (w.parameters().iter().map(|p| p.name().name()))
        .chain(names)
        .map(String::from)
        .collect();
    let n_taken = taken.len();
    let mut steps = Steps {
        text,
        of: name.unwrap_or("result"),
        taken,
        before: String::new(),
    };
    let last = steps.value(value);
    let added = steps.taken.len() - n_taken;
    if added == 0 {
        return None;
    }
    let bound = name.map_or(String::new(), |name| [name, " = "].concat());
    let new = laid_out(&[&*steps.before, &bound, &last].concat(), added + 1, indent)?;
    let mut correction = corrected(text, place.clone(), &new)?;
    // A message shows each line without the indentation of the step.
    let begins = ["\n", indent].concat();
    correction.line = correction.line.replace(&begins, "\n");

    let whole = [&text[..place.start], &new, &text[place.end..]].concat();
    let name = w.name().span().start;
    let mut found = statements(&whole).into_iter().map(|s| s.span());
    let own = found.find(|s| s.start <= name && name < s.end)?;
    let own = &whole[own.start as usize..own.end as usize];
    let script = parse(own).ok()?;
    let StatementKind::Workflow(w) = script.statements().first()?.kind() else {
        return None;
    };
    let is_right = matches!(
        declare(w, own, session),
        Ok(_) | Err(Refusal::Corrected { .. })
    );
    is_right.then_some(correction)
}

/// The `n` steps `steps` after `indent`, in their own text where each fits on a line, and
/// otherwise as the formatter lays them out.
fn laid_out(steps: &str, n: usize, indent: &str) -> Option<String> {
    let fits = |l: &str| indent.len() + l.chars().count() <= WIDTH;
    let is_short = steps.lines().count() == n && steps.lines().all(fits);
    let formatted;
    let lines: Vec<&str> = if is_short {
        steps.lines().collect()
    } else {
        // In a workflow, so that the lines have the width that they have there.
        let whole = ["workflow", " w() -> File {\n", steps, "\n}"].concat();
        formatted = format(&whole).ok()?;
        let lines = formatted.lines().skip(1).take_while(|l| *l != "}");
        lines.map(|l| l.strip_prefix("  ").unwrap_or(l)).collect()
    };
    let new: String = lines.iter().map(|l| ["\n", indent, l].concat()).collect();
    Some(new[1 + indent.len()..].to_string())
}

/// The steps that the calls of one step become.
struct Steps<'a> {
    text: &'a str,
    /// The name of the step.
    of: &'a str,
    /// The names that no new step can have.
    taken: Vec<String>,
    /// The steps before the last one, a line for each.
    before: String,
}

impl Steps<'_> {
    fn written(&self, at: SourceSpan) -> &str {
        &self.text[at.start as usize..at.end as usize]
    }

    /// The value `v` of a step as one call, whose other calls are steps before it.
    fn value(&mut self, v: &Value) -> String {
        match v.kind() {
            ValueKind::Call(c) => self.call(c, None),
            ValueKind::Pipeline { input, calls, .. } => self.pipeline(input, calls),
            _ => self.written(v.span()).to_string(),
        }
    }

    /// The last call of the pipeline of `calls` with the value before it as its first argument.
    /// Programs that `|>` joins are one step.
    fn pipeline(&mut self, input: &Value, calls: &[Call]) -> String {
        let Some((last, before)) = calls.split_last() else {
            return self.value(input);
        };
        let is_program = |c: &Call| c.name().name() == "program";
        if !is_program(last) {
            let first = self.piped(input, before);
            return self.call(last, Some(&first));
        }
        let is_joined = match (before.last(), input.kind()) {
            (Some(c), _) | (None, ValueKind::Call(c)) => is_program(c),
            _ => false,
        };
        let first = match is_joined {
            true => self.pipeline(input, before),
            false => self.piped(input, before),
        };
        [&first, " |> ", &self.call(last, None)].concat()
    }

    /// The value before a `|>`, a pipeline of `calls` or `input` alone, as an argument.
    fn piped(&mut self, input: &Value, calls: &[Call]) -> String {
        match calls.last() {
            Some(last) => {
                let value = self.pipeline(input, calls);
                self.step(last, &value)
            }
            None => self.argument(input),
        }
    }

    /// The argument `v`: the name of its own step for a call that a step makes, and otherwise
    /// its text.
    fn argument(&mut self, v: &Value) -> String {
        let last = match v.kind() {
            ValueKind::Call(c) => Some(c),
            ValueKind::Pipeline { calls, .. } => calls.last(),
            _ => None,
        };
        // `output_file()` and `File()` are values of the call that holds them.
        let is_step = |c: &&Call| {
            let name = c.name().name();
            name == "program" || name == "write_table" || TABLE_FUNCTIONS.contains(&name)
        };
        match last.filter(is_step) {
            Some(last) => {
                let value = self.value(v);
                self.step(last, &value)
            }
            None => self.written(v.span()).to_string(),
        }
    }

    /// The text of the call `c`, whose first argument is `first`, where one is given.
    fn call(&mut self, c: &Call, first: Option<&str>) -> String {
        let name = c.name().span().end as usize;
        let open = self.text[name..].find('(').map_or(name, |i| name + i + 1);
        let mut out = self.text[c.span().start as usize..open].to_string();
        out += first.unwrap_or_default();
        if first.is_some() && !c.arguments().is_empty() {
            out += ", ";
        }
        let mut from = open;
        for a in c.arguments() {
            let at = a.value().span();
            out += &self.text[from..at.start as usize];
            out += &self.argument(a.value());
            from = at.end as usize;
        }
        out + &self.text[from..c.span().end as usize]
    }

    /// Adds the step `value`, whose last call is `last`, and gives its name: that of the step
    /// and of the function, `high_filter`, with a number where it is taken.
    fn step(&mut self, last: &Call, value: &str) -> String {
        let base = [self.of, "_", last.name().name()].concat();
        let numbered = (2..).map(|n: u32| [&base, "_", &n.to_string()].concat());
        let mut names = std::iter::once(base.to_string()).chain(numbered);
        let is_free = |n: &String| !self.taken.contains(n);
        let name = names.find(is_free).expect("name");
        self.taken.push(name.clone());
        self.before += &[&name, " = ", value, "\n"].concat();
        name
    }
}
