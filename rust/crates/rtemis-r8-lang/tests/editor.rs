//! The statements, the sections, and the cells of texts that are still being
//! written.

use rtemis_r8_lang::{
    Rationale, RationalePlace as P, SectionKind, SourceSpan, Statement, StatementKind,
    SyntaxErrorKind as K, parse, passages, sections, statements,
};
use rtemis_r8_parser::ParseErrorKind;

fn at(text: &str, span: SourceSpan) -> &str {
    &text[span.start as usize..span.end as usize]
}

/// Each statement of `text`, with the part that its refusal marks.
fn read(text: &str) -> Vec<(&str, Option<&str>)> {
    let mut end = 0;
    let of = |s: &rtemis_r8_lang::StatementText| {
        assert!(
            end <= s.span().start && s.span().start < s.span().end,
            "{text:?}"
        );
        end = s.span().end;
        let own = at(text, s.span());
        (own, s.error().map(|e| at(own, e.span())))
    };
    statements(text).iter().map(of).collect()
}

#[test]
fn a_text_that_parses_has_the_statements_of_its_tree() {
    let text = "namespace trial\n# a comment\ncutoff = 10.0 # mg/L\nhigh = labs |>\n  \
                filter(crp > @cutoff) |>\n  sort(by = [\n    \"crp\",\n  ])\n\n-1 +\n  2\n";
    let text = &text.replace("-1", "1");
    let script = parse(text).expect("a script");
    let places: Vec<_> = script.statements().iter().map(|s| s.span()).collect();
    let found = statements(text);
    assert_eq!(found.iter().map(|s| s.span()).collect::<Vec<_>>(), places);
    assert!(places.len() == 4 && found.iter().all(|s| s.error().is_none()));
    for text in ["", "\n \n", "# a comment"] {
        assert!(statements(text).is_empty(), "{text:?}");
    }
}

#[test]
fn an_error_leaves_the_other_statements_whole() {
    let text = "a <- 1\nb = 2\nf(b, by = \"x\", b)\nd = $b\ne = 01 + 2\ng = 3";
    let want = [
        ("a <- 1", Some("<-")),
        ("b = 2", None),
        ("f(b, by = \"x\", b)", Some("b")),
        ("d = $b", Some("$")),
        ("e = 01 + 2", Some("01")),
        ("g = 3", None),
    ];
    assert_eq!(read(text), want);
    // Windows' end of a line.
    let lines = read(&text.replace('\n', "\r\n")).len();
    assert_eq!(lines, want.len());
}

/// Every text that a user has written up to a character, and every one that misses
/// a character, has places at whole characters, in order.
#[test]
fn a_text_that_is_cut_anywhere_is_read() {
    let text = "/// é \"#\n///\na = f(\"é\\u{e9}\", [1.5e-3, `日 b`]) |>\n  g({x: 1})\n# %% b\n\"\"\"\né (\n\"\"\"\nc = 01 // \"(\n|> h\n";
    for (i, c) in text.char_indices() {
        for part in [
            text[..i].to_string(),
            text[..i].to_string() + &text[i + c.len_utf8()..],
        ] {
            read(&part);
            parts(&part);
        }
    }
}

#[test]
fn a_statement_that_is_being_written_leaves_the_next_one() {
    let text = "high = labs |>\ncutoff = 10";
    assert_eq!(
        read(text),
        [("high = labs |>", Some("")), ("cutoff = 10", None)]
    );
    assert!(
        statements(text)[0]
            .error()
            .expect("an error")
            .is_incomplete()
    );
    assert_eq!(
        read("x =\n\ny = 1 +\n\nz"),
        [("x =", Some("")), ("y = 1 +", Some("")), ("z", None)]
    );
    // A refused statement goes on over its lines.
    let text = "labs |>\n  filter(crp >> 1) |>\n  sort(by = [\"crp\"])\nz";
    let (refused, z) = (&text[..text.len() - 2], "z");
    assert_eq!(read(text), [(refused, Some(">")), (z, None)]);
}

#[test]
fn a_bracket_that_nothing_closes_takes_the_lines_after_it() {
    let text = "a = 1\nb = [1,\n2\nc = 3\n";
    assert_eq!(
        read(text),
        [("a = 1", None), ("b = [1,\n2\nc = 3", Some("c"))]
    );
}

#[test]
fn a_line_that_begins_with_an_operator_belongs_to_the_statement_before() {
    let text = "labs\n  |> head()\n  |> count()\nz";
    let found = statements(text);
    assert_eq!(read(text)[0].0, "labs\n  |> head()\n  |> count()");
    let kind = found[0].error().expect("an error").kind();
    assert!(matches!(kind, K::OperatorAtStart { .. }), "{kind:?}");
    assert_eq!(read(text)[1], ("z", None));
    assert_eq!(read("|> head()\nz").len(), 2);
}

#[test]
fn a_namespace_after_a_statement_is_refused_at_its_word() {
    let text = "a = 1\nnamespace trial\nb = 2";
    let found = statements(text);
    let e = found[1].error().expect("an error");
    assert_eq!(
        (e.kind(), read(text)[1].1),
        (&K::NamespaceNotFirst, Some("namespace"))
    );
    assert_eq!(read(text)[2], ("b = 2", None));
}

#[test]
fn a_malformed_token_leaves_the_next_statement() {
    for (line, marked) in [
        ("x = \"abc", "\"abc"),
        ("x = f(\"abc)", "\"abc)"),
        ("x = f([\"é日)])", "\"é日)])"),
        ("x = `abc", "`abc"),
        ("x = \"a\\", "\"a\\"),
        ("x = \"\\x41\\y\"", "\\x"),
        ("x = \"\\u{zz}\"", "\\u"),
        ("x = 1 // don't (yet", "//"),
        ("é", "é"),
        ("x = 1é + 2$", "é"),
        ("x = 1_000", "1_"),
        ("x = .5 & y", "."),
        ("x = 0x10", "0x10"),
    ] {
        let text = format!("a = 1\n{line}\nz = \"q\"");
        let want = [("a = 1", None), (line, Some(marked)), ("z = \"q\"", None)];
        assert_eq!(read(&text), want, "{line}");
        assert_eq!(read(line), [(line, Some(marked))]);
    }
}

#[test]
fn a_refusal_is_worded_from_the_text_of_its_statement() {
    let text = "a = $1\nb = f(1, b == 2 & 3)\n";
    let found = &statements(text)[1];
    let own = at(text, found.span());
    let record = found
        .error()
        .expect("an error")
        .record(own, &rtemis_r8::problem::R8Syntax);
    let told = format!("{record:?}");
    assert!(told.contains("b = f(1, b == 2 && 3)"), "{told}");
}

/// Each section of `text`: its kind, its title, and its text.
fn parts(text: &str) -> Vec<(SectionKind, String, &str)> {
    let found = sections(text, &statements(text));
    let of = |s: &rtemis_r8_lang::Section| (s.kind(), s.title().to_string(), at(text, s.span()));
    found.iter().map(of).collect()
}

#[test]
fn marks_divide_a_text_into_sections_and_cells() {
    use SectionKind::{Cell, Heading};
    let text = "a = 1\n# Read the data ----\nb = 2 # %% none\n\n# %%\nc = f(\n# %% none\n1)\n\
                ## Fit -----\r\n# %% high, low\r\nd = 1";
    let title = String::from;
    assert_eq!(
        parts(text),
        [
            (Cell, title(""), "a = 1\n"),
            (
                Heading,
                title("Read the data"),
                "# Read the data ----\nb = 2 # %% none\n\n"
            ),
            (Cell, title(""), "# %%\nc = f(\n# %% none\n1)\n"),
            (Heading, title("Fit"), "## Fit -----\r\n"),
            (Cell, title("high, low"), "# %% high, low\r\nd = 1"),
        ]
    );
}

#[test]
fn a_text_without_marks_is_one_cell() {
    let text = "# A comment\na = 1\n# %%x\n# ----\n# --\nb = 2\n";
    assert_eq!(parts(text), [(SectionKind::Cell, String::new(), text)]);
    assert_eq!(parts("# A comment\n\n"), []);
    // A comment before the first mark is no cell.
    assert_eq!(parts("# A comment\n# %% one\n").len(), 1);
}

/// A passage of prose is in no statement and divides nothing, and one that is open to the end
/// of the text is refused alone.
#[test]
fn a_passage_of_prose_is_between_the_statements() {
    let text = "a = 1\n\"\"\"\n# %% none\nb = (\n\"\"\"\n# %% c\nd = 2\n\"\"\"\nlast\n\"\"\"";
    let found = statements(text);
    assert_eq!(read(text), [("a = 1", None), ("d = 2", None)]);
    let prose = passages(text, &found);
    let prose: Vec<_> = prose.into_iter().map(|p| at(text, p)).collect();
    assert_eq!(
        prose,
        ["\"\"\"\n# %% none\nb = (\n\"\"\"", "\"\"\"\nlast\n\"\"\""]
    );
    let titles: Vec<_> = parts(text).into_iter().map(|(_, title, _)| title).collect();
    assert_eq!(titles, ["", "c"]);

    let text = "a = 1\n\"\"\"\nb\n\"\"\"\nc = 3\n\"\"\"\nd = 4\n";
    let found = statements(text);
    let [("a = 1", None), ("c = 3", None), (open, Some(_))] = read(text)[..] else {
        panic!("{:?}", read(text));
    };
    assert_eq!(open.trim_end(), "\"\"\"\nd = 4");
    let e = found[2].error().expect("an error");
    assert!(e.is_incomplete());
    // The lines of the whole text, also where a statement is read alone.
    let lines = |e: &rtemis_r8_lang::SyntaxError| match e.kind() {
        K::Expression(e) => match e.kind() {
            ParseErrorKind::PassageOpen { lines, .. } => lines.clone(),
            kind => panic!("{kind:?}"),
        },
        kind => panic!("{kind:?}"),
    };
    assert_eq!(lines(e), [6]);
    let e = parse(text).expect_err("an open passage");
    assert!(e.is_incomplete());
    assert_eq!(lines(&e), [2, 4, 6]);
}

/// Lines of `///` stand beside the statement directly below them, in a tree and in a text that is
/// taken apart, and lines that belong to no name are refused alone.
#[test]
fn lines_of_slashes_belong_to_the_name_below_them() {
    let text = "/// Adults \"only\":\n///  children # follow\n///\n/// Section 4.\n# c\na = 1\n\
                b = a\n///\nc = 2\n/// Sorts.\nworkflow w(x: File) -> File {\n  /// The step.\n  y = f(x)\n  y\n}\n";
    let script = parse(text).expect("a script");
    let of = |s: &Statement| s.rationale().map(|r| r.text().to_string());
    let rationales: Vec<_> = script.statements().iter().map(of).collect();
    let first = "Adults \"only\":\n children # follow\n\nSection 4.";
    let want = [Some(first.to_string()), None, None, Some("Sorts.".into())];
    assert_eq!(rationales, want);
    assert_eq!(
        Rationale::paragraphs(first),
        ["Adults \"only\": children # follow", "Section 4."]
    );
    assert!(text.starts_with(&Rationale::written(first)));
    let StatementKind::Workflow(w) = script.statements()[3].kind() else {
        panic!("a workflow");
    };
    assert_eq!(
        w.steps()[0].rationale().expect("a rationale").text(),
        "The step."
    );

    let found = statements(text);
    let texts: Vec<_> = found
        .iter()
        .map(|s| s.rationale().map(|r| r.text().to_string()))
        .collect();
    assert_eq!(texts, want);
    assert_eq!(at(text, found[0].span()), "a = 1");
    assert!(at(text, found[0].whole_span()).starts_with("/// Adults"));
    assert_eq!(found[1].whole_span(), found[1].span());
    // The lines make no other statement of it.
    let bare = parse("a = 1").expect("a script");
    assert!(script.statements()[0].is_same(&bare.statements()[0]));

    for (text, place, refused) in [
        ("/// a\n\nb = 1", P::AboveEmptyLine, "/// a"),
        ("/// a\n# c\n\nb = 1", P::AboveEmptyLine, "/// a"),
        ("b = 1\n/// a\n/// c", P::AboveEnd, "/// a\n/// c"),
        (
            "/// a\nlabs |> f()\nb = 1",
            P::AboveUnnamed,
            "/// a\nlabs |> f()",
        ),
        (
            "/// a\nmetadata {}\nb = 1",
            P::AboveUnnamed,
            "/// a\nmetadata {}",
        ),
        ("b = 1 /// a\nc = 2", P::InStatement, "b = 1 /// a"),
        (
            "b = f(\n  /// a\n  c,\n)",
            P::InStatement,
            "b = f(\n  /// a\n  c,\n)",
        ),
        (
            "b = labs |>\n  /// a\n  f()",
            P::InStatement,
            "b = labs |>\n  /// a\n  f()",
        ),
        (
            "workflow w() -> File {\n  f()\n  /// a\n}",
            P::AboveClosingBrace,
            "workflow w() -> File {\n  f()\n  /// a\n}",
        ),
    ] {
        let e = parse(text).expect_err(text);
        assert_eq!(*e.kind(), K::RationaleMisplaced(place), "{text}");
        assert!(at(text, e.span()).starts_with("/// a"), "{text}");
        assert_eq!(e.is_incomplete(), place == P::AboveEnd, "{text}");
        let found = statements(text);
        let refusals: Vec<_> = found.iter().filter(|s| s.error().is_some()).collect();
        let [one] = refusals[..] else {
            panic!("{text}: {refusals:?}");
        };
        assert_eq!(at(text, one.span()), refused, "{text}");
        let e = one.error().expect("an error");
        assert_eq!(*e.kind(), K::RationaleMisplaced(place), "{text}");
        assert!(at(refused, e.span()).starts_with("/// a"), "{text}");
    }
    // Another mistake below the lines is its own.
    let found = statements("/// a\nb <- 1\nc = 2");
    assert!(found[0].rationale().is_some() && found[1].error().is_none());
    assert!(matches!(
        found[0].error().map(|e| e.kind()),
        Some(K::ArrowBinding { .. })
    ));
}
