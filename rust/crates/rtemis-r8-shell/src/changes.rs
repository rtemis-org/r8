//! What differs between two texts of one script: the statements, and the fields of the block
//! `metadata`. Comments, layout, and the marks of sections and cells are no difference. The
//! lines of `///` that differ are listed apart, since they change no value.

use rtemis_r8_lang::{
    Entry, Identifier, Rationale, Script, Statement, StatementKind, SyntaxError, ValueKind, parse,
};

/// A part of a script in one of its two texts.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Part {
    /// Its line in the file, from 1.
    pub line: usize,
    pub text: String,
}

/// A statement or a field that differs: in one text alone, of another text, or in another
/// place among the statements.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Change {
    /// The name that the statement binds, or that of the field.
    pub name: Option<String>,
    pub before: Option<Part>,
    pub now: Option<Part>,
    /// Whether the statement is the same in both texts and runs at another place.
    pub is_moved: bool,
}

/// What differs between two texts of a script.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct Changes {
    /// The statements in their order.
    pub statements: Vec<Change>,
    /// The fields of the block `metadata`, whose order makes no difference.
    pub metadata: Vec<Change>,
    /// The lines of `///` above the statements that both texts have, in the order of the new
    /// text. A line that differs alone changes no value.
    pub rationales: Vec<Change>,
}

impl Changes {
    /// Whether a run of the two texts gives the same.
    pub fn is_empty(&self) -> bool {
        self.statements.is_empty() && self.metadata.is_empty()
    }
}

/// `(before, now) -> changes`: what differs between two texts. The error is that of `now`,
/// or of `before` where `now` has none.
pub(crate) fn changes(before: &str, now: &str) -> Result<Changes, SyntaxError> {
    let new = parse(now)?;
    let old = parse(before)?;
    let (old_block, old) = split(&old);
    let (new_block, new) = split(&new);
    let blocks = [(before, old_block), (now, new_block)];
    let [a, b] = blocks.map(|(text, block)| Side(text, entries(block)));
    let (old, new) = (Side(before, old), Side(now, new));
    Ok(Changes {
        rationales: rationales(&old, &new),
        statements: statements(&old, &new),
        metadata: fields(&a, &b),
    })
}

/// A text and parts of it.
struct Side<'a, T>(&'a str, &'a [T]);

impl<T> Side<'_, T> {
    fn part(&self, start: u32, end: u32) -> Part {
        let (start, end) = (start as usize, end as usize);
        Part {
            line: 1 + self.0[..start].matches('\n').count(),
            text: self.0[start..end].to_string(),
        }
    }
}

/// The block `metadata` of a script, and the statements after it.
fn split(script: &Script) -> (Option<&Statement>, &[Statement]) {
    match script.statements() {
        [block, rest @ ..] if matches!(block.kind(), StatementKind::Metadata(_)) => {
            (Some(block), rest)
        }
        all => (None, all),
    }
}

fn entries(block: Option<&Statement>) -> &[Entry] {
    match block.map(Statement::kind) {
        Some(StatementKind::Metadata(record)) => match record.kind() {
            ValueKind::Record(entries) => entries,
            _ => &[],
        },
        _ => &[],
    }
}

/// The fields that differ, in the order of the new block, and then those that it lacks.
fn fields(old: &Side<Entry>, new: &Side<Entry>) -> Vec<Change> {
    let name = |e: &Entry| e.name().map_or("", |n| n.name()).to_string();
    let part = |of: &Side<Entry>, e: &Entry| {
        let at = e.value().span();
        of.part(at.start, at.end)
    };
    let of = |side: &Side<Entry>, wanted: &str| side.1.iter().position(|e| name(e) == wanted);
    let mut found = Vec::new();
    for e in new.1 {
        let before = of(old, &name(e)).map(|i| &old.1[i]);
        if before.is_none_or(|b| !b.value().is_same(e.value())) {
            found.push(Change {
                name: Some(name(e)),
                before: before.map(|b| part(old, b)),
                now: Some(part(new, e)),
                is_moved: false,
            });
        }
    }
    let gone = old.1.iter().filter(|e| of(new, &name(e)).is_none());
    found.extend(gone.map(|e| Change {
        name: Some(name(e)),
        before: Some(part(old, e)),
        now: None,
        is_moved: false,
    }));
    found
}

/// The lines of `///` that differ above two statements of one name, a line of one text alone
/// among them. Those of a name in one text alone come and go with its statement.
fn rationales(old: &Side<Statement>, new: &Side<Statement>) -> Vec<Change> {
    let pairs = paired(old.1, new.1).into_iter().zip(new.1);
    let differ = pairs.filter_map(|(i, now)| {
        let before = &old.1[i?];
        let [a, b] = [before, now].map(Statement::rationale);
        let text = |r: Option<&Rationale>| r.map(|r| r.text().to_string());
        let part = |of: &Side<Statement>, r: &Rationale| of.part(r.span().start, r.span().end);
        (text(a) != text(b)).then(|| Change {
            name: bound(now).map(|n| n.name().to_string()),
            before: a.map(|r| part(old, r)),
            now: b.map(|r| part(new, r)),
            is_moved: false,
        })
    });
    differ.collect()
}

/// The statements that differ, in the order of the new text, those of the old text alone
/// after the new ones of their place. The order of the statements matters to a run, so a statement that
/// moved is a change.
fn statements(old: &Side<Statement>, new: &Side<Statement>) -> Vec<Change> {
    let (a, b) = (old.1, new.1);
    let mut before = paired(a, b);
    let is_same = |j: usize, i: usize| a[i].is_same(&b[j]);
    let same = before.iter().enumerate();
    let same = same.filter_map(|(j, i)| i.filter(|&i| is_same(j, i)).map(|i| (j, i)));
    let kept = longest_rising(&same.collect::<Vec<_>>());

    // The statements without a name that are left between two kept ones are pairs in order.
    let place_a = |i: usize| kept.partition_point(|k| k.1 < i);
    let place_b = |j: usize| kept.partition_point(|k| k.0 < j);
    let mut left: Vec<usize> = (0..a.len())
        .filter(|i| !before.contains(&Some(*i)))
        .collect();
    for j in 0..b.len() {
        if before[j].is_none() && bound(&b[j]).is_none() {
            let pair = |&i: &usize| bound(&a[i]).is_none() && place_a(i) == place_b(j);
            before[j] = left.iter().position(pair).map(|n| left.remove(n));
        }
    }

    let part = |of: &Side<Statement>, s: &Statement| of.part(s.span().start, s.span().end);
    let changed = (0..b.len()).filter(|&j| kept.binary_search_by_key(&j, |k| k.0).is_err());
    let changed = changed.map(|j| {
        let change = Change {
            name: bound(&b[j]).map(|n| n.name().to_string()),
            before: before[j].map(|i| part(old, &a[i])),
            now: Some(part(new, &b[j])),
            is_moved: before[j].is_some_and(|i| is_same(j, i)),
        };
        (place_b(j), change)
    });
    let removed = left.iter().map(|&i| {
        let change = Change {
            name: bound(&a[i]).map(|n| n.name().to_string()),
            before: Some(part(old, &a[i])),
            now: None,
            is_moved: false,
        };
        (place_a(i), change)
    });
    let mut found: Vec<_> = changed.chain(removed).collect();
    found.sort_by_key(|(place, _)| *place);
    found.into_iter().map(|(_, change)| change).collect()
}

/// For each statement of `b`, that of `a`: for the k-th that binds a name, the k-th that
/// binds it there, and for one without a name the first equal one that is left.
fn paired(a: &[Statement], b: &[Statement]) -> Vec<Option<usize>> {
    let mut is_taken = vec![false; a.len()];
    let mut of = |s: &Statement| {
        let name = bound(s).map(|n| n.name());
        let is_its = |o: &Statement| match name {
            Some(_) => bound(o).map(|n| n.name()) == name,
            None => o.is_same(s),
        };
        let i = (0..a.len()).find(|&i| !is_taken[i] && is_its(&a[i]))?;
        is_taken[i] = true;
        Some(i)
    };
    b.iter().map(&mut of).collect()
}

/// The longest part of `pairs`, which rise in their first number, that rises in both.
fn longest_rising(pairs: &[(usize, usize)]) -> Vec<(usize, usize)> {
    // For each length, the pair with the least end, and for each pair the one before it.
    let mut ends: Vec<usize> = Vec::new();
    let mut earlier = Vec::with_capacity(pairs.len());
    for (n, pair) in pairs.iter().enumerate() {
        let at = ends.partition_point(|&e| pairs[e].1 < pair.1);
        earlier.push(at.checked_sub(1).map(|k| ends[k]));
        match ends.get_mut(at) {
            Some(end) => *end = n,
            None => ends.push(n),
        }
    }
    let last = ends.last().copied();
    let mut kept: Vec<_> = std::iter::successors(last, |&n| earlier[n])
        .map(|n| pairs[n])
        .collect();
    kept.reverse();
    kept
}

/// The name that a statement binds.
pub(crate) fn bound(s: &Statement) -> Option<&Identifier> {
    match s.kind() {
        StatementKind::Binding { name, .. } => Some(name),
        StatementKind::Workflow(w) => Some(w.name()),
        _ => None,
    }
}

/// The names that a statement binds: one, or those of the arguments of the block `args`.
pub(crate) fn all_bound(s: &Statement) -> Vec<&Identifier> {
    match s.kind() {
        StatementKind::Arguments(arguments) => {
            arguments.iter().map(|a| a.parameter().name()).collect()
        }
        _ => bound(s).into_iter().collect(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Each change in one line: `high 2: a > 1 -> 3: a > 2`.
    fn found(before: &str, now: &str) -> Vec<String> {
        let part = |p: &Option<Part>| match p {
            Some(p) => format!("{}: {}", p.line, p.text),
            None => "-".to_string(),
        };
        let found = changes(before, now).expect("two scripts");
        let of = |c: &Change| {
            let name = c.name.as_deref().unwrap_or("_");
            let arrow = if c.is_moved { "moved to" } else { "->" };
            format!("{name} {} {arrow} {}", part(&c.before), part(&c.now))
        };
        found
            .metadata
            .iter()
            .chain(&found.statements)
            .map(of)
            .collect()
    }

    #[test]
    fn layout_and_comments_are_no_change() {
        let before = "metadata {title: \"a\", goal: \"b\"}\n# %% one\nx = f(a, b = [1, 2])\n\
                      labs |> filter(crp > 1) |> sort(crp)\n";
        let now = "# why\n\"\"\"\nx = 2\n\"\"\"\nmetadata {\n  goal: \"b\", # c\n  title: \"a\",\n}\n\nx = f(\n  a,\n  \
                   b = [1, 2], # d\n)\n# Two ----\nlabs |>\n  filter((crp > 1)) |>\n  sort(crp)\n";
        let changed = changes(before, now).expect("two scripts");
        assert!(changed.is_empty(), "{changed:?}");
    }

    /// The lines of `///` that differ are apart from the statements, and change nothing alone.
    #[test]
    fn lines_of_slashes_differ_apart_from_the_statements() {
        let before = "/// one\na = 1\nb = 2\n/// three\nc = 3\n/// four\nd = 4";
        let now = "/// one\n/// more\na = 1\n\n/// two\nb = 2\nc = 3\n/// four\ne = 4\n";
        let changed = changes(before, now).expect("two scripts");
        let line = |p: &Option<Part>| p.as_ref().map(|p| (p.line, p.text.clone()));
        let found: Vec<_> = (changed.rationales.iter())
            .map(|c| {
                (
                    c.name.as_deref().expect("a name"),
                    line(&c.before),
                    line(&c.now),
                )
            })
            .collect();
        let at = |line, text: &str| Some((line, text.to_string()));
        let want = [
            ("a", at(1, "/// one"), at(1, "/// one\n/// more")),
            ("b", None, at(5, "/// two")),
            ("c", at(4, "/// three"), None),
        ];
        assert_eq!(found, want);
        assert_eq!(changed.statements.len(), 2);
        let alone = changes("/// a\nb = 1", "/// c\nb = 1").expect("two scripts");
        assert!(alone.is_empty() && alone.rationales.len() == 1);
    }

    #[test]
    fn a_change_states_both_texts_and_their_lines() {
        let before = "a = 1\nb = a + 1\nb\nc = 3\n";
        for (now, want) in [
            // The kind of a constant, and a statement without a name.
            (
                "a = 1.0\nb = a + 1\nb\nc = 3",
                &["a 1: a = 1 -> 1: a = 1.0"][..],
            ),
            ("a = 1\nb = a + 1\n\nb * 2\nc = 3", &["_ 3: b -> 4: b * 2"]),
            // New, removed, and in another order.
            ("a = 1\nz = 0\nb = a + 1\nb\nc = 3", &["z - -> 2: z = 0"]),
            ("a = 1\nb\nc = 3", &["b 2: b = a + 1 -> -"]),
            ("a = 1\nb\nb = a + 1\nc = 3", &["_ 3: b moved to 2: b"]),
            (
                "c = 3\na = 1\nb = a + 1\nb",
                &["c 4: c = 3 moved to 1: c = 3"],
            ),
            // Moved and changed.
            ("c = 4\na = 1\nb = a + 1\nb", &["c 4: c = 3 -> 1: c = 4"]),
            // Another name is a statement of the old text alone and one of the new.
            (
                "a = 1\nd = a + 1\nb\nc = 3",
                &["d - -> 2: d = a + 1", "b 2: b = a + 1 -> -"],
            ),
            (
                "",
                &[
                    "a 1: a = 1 -> -",
                    "b 2: b = a + 1 -> -",
                    "_ 3: b -> -",
                    "c 4: c = 3 -> -",
                ],
            ),
        ] {
            assert_eq!(found(before, now), want, "{now}");
        }
        assert!(changes("a = 1", "a = ").is_err() && changes("a = ", "a = 1").is_err());
    }

    /// The k-th binding of a name in one text is that of its k-th binding in the other.
    #[test]
    fn a_name_bound_twice_is_paired_in_order() {
        let before = "x = 1\nx\nx = 2\nx\ny = x\n";
        for (now, want) in [
            ("x = 1\nx\nx = 3\nx\ny = x", &["x 3: x = 2 -> 3: x = 3"][..]),
            (
                "x = 5\nx\nx = 6\nx\ny = x",
                &["x 1: x = 1 -> 1: x = 5", "x 3: x = 2 -> 3: x = 6"],
            ),
            (
                "x = 2\nx\nx = 1\nx\ny = x",
                &["x 1: x = 1 -> 1: x = 2", "x 3: x = 2 -> 3: x = 1"],
            ),
            (
                "x = 2\nx\ny = x",
                &["x 1: x = 1 -> 1: x = 2", "x 3: x = 2 -> -", "_ 4: x -> -"],
            ),
        ] {
            assert_eq!(found(before, now), want, "{now}");
        }
    }

    #[test]
    fn a_field_of_the_block_is_a_change_of_its_own() {
        let before = "metadata {title: \"a\", goal: \"b\"}\nx = 1";
        let now = "metadata {\n  goal: \"c\",\n  custom: {n: 1},\n}\nx = 1";
        let want = [
            "goal 1: \"b\" -> 2: \"c\"",
            "custom - -> 3: {n: 1}",
            "title 1: \"a\" -> -",
        ];
        assert_eq!(found(before, now), want);
        assert_eq!(
            found("x = 1", "metadata {title: \"a\"}\nx = 1"),
            ["title - -> 1: \"a\""]
        );
        assert!(found("x = 1", "metadata {}\nx = 1").is_empty());
    }
}
