//! The statement `workflow`: its tree, its places, and its refusals.

use rtemis_r8::problem::Neutral;
use rtemis_r8_lang::{SourceSpan, StatementKind, Workflow, parse, statements};

const CALL_VARIANTS: &str = r#"# The variants of one sample.
workflow call_variants(
  reads: File(format = "bam", secondary_files = [".bai"]),
  ref: File(format = "fasta"),
  quality: integer(min = 0) = 20,
) -> File(format = "vcf") {
  # Sorted by position.
  sorted = program("samtools", ["sort", "-o", "s.bam", reads],
    result = output_file("s.bam"))

  program("bcftools", ["mpileup", "-q", quality, "-f", ref, sorted]) |>
    program("bcftools", ["call", "-mv"], stdout = output_file("v.vcf"))
}
labs = 1
"#;

fn at(text: &str, span: SourceSpan) -> &str {
    &text[span.start as usize..span.end as usize]
}

/// The workflow that `text` declares first.
fn workflow(text: &str) -> Workflow {
    let script = parse(text).unwrap_or_else(|e| panic!("{text}: {e}"));
    match script.statements()[0].kind() {
        StatementKind::Workflow(w) => w.clone(),
        other => panic!("{other:?}"),
    }
}

/// The texts of the steps.
fn steps<'a>(text: &'a str, w: &Workflow) -> Vec<&'a str> {
    w.steps().iter().map(|s| at(text, s.span())).collect()
}

#[test]
fn a_workflow_holds_its_parameters_its_result_and_its_steps() {
    let text = CALL_VARIANTS;
    let w = workflow(text);
    assert_eq!(w.name().name(), "call_variants");
    let parameter = |p: &rtemis_r8_lang::Parameter| {
        let default = p.default().map(|v| at(text, v.span()));
        (p.name().name().to_string(), at(text, p.ty().span), default)
    };
    let found: Vec<_> = w.parameters().iter().map(parameter).collect();
    let bam = r#"File(format = "bam", secondary_files = [".bai"])"#;
    assert_eq!(
        found,
        [
            ("reads".into(), bam, None),
            ("ref".into(), r#"File(format = "fasta")"#, None),
            ("quality".into(), "integer(min = 0)", Some("20")),
        ]
    );
    assert_eq!(at(text, w.result().span), r#"File(format = "vcf")"#);
    let found = steps(text, &w);
    assert!(found[0].starts_with("sorted = program(") && found[0].ends_with("\"s.bam\"))"));
    assert!(found[1].starts_with("program(\"bcftools\", [\"mpileup\""));
    assert_eq!(found.len(), 2);
    let script = parse(text).expect("a script");
    let own = at(text, script.statements()[0].span());
    assert!(own.starts_with("workflow") && own.ends_with("}"), "{own}");
    assert_eq!(at(text, script.statements()[1].span()), "labs = 1");
}

#[test]
fn a_workflow_stands_on_one_line_or_on_several() {
    for text in [
        "workflow f(x: File) -> File { g(x) }",
        "workflow f(x: File,)\n  -> File\n{\n\n  g(x) # a\n\n}",
        "workflow f(x: File) -> File {\r\n  g(x)\r\n}\r\n",
    ] {
        assert_eq!(steps(text, &workflow(text)), ["g(x)"], "{text}");
    }
    let text = "workflow f() -> Array<double>{ a = g({n: 1})\n a }";
    assert_eq!(steps(text, &workflow(text)), ["a = g({n: 1})", "a"]);
    let text = "workflow f(x: Array<double>= [1.0]) -> double {\n  mean(x)\n}";
    let w = workflow(text);
    let default = w.parameters()[0].default().expect("a default");
    assert_eq!(at(text, default.span()), "[1.0]");
}

/// The word begins a declaration only before a name.
#[test]
fn workflow_before_no_name_is_a_name() {
    for text in ["a = workflow({n: 1,\n m: 2})", "workflow({n: 1,\n m: 2})"] {
        assert_eq!(parse(text).expect(text).statements().len(), 1, "{text}");
    }
}

#[test]
fn a_workflow_is_the_same_wherever_it_stands() {
    let one = |text: &str| parse(text).expect(text).statements()[0].clone();
    let a = "workflow f(x: Array<double(min = 0), 2>(dim = [_, 3]) = y) -> optional(a::B) { g(x) }";
    let b = "\n\nworkflow f(\n  x: Array<double(min=0),2>(dim=[_,3]) = y, # c\n)\n-> optional(a::B)\n{\n  g(x)\n}";
    assert!(one(a).is_same(&one(b)));
    for (from, to) in [
        ("f(", "h("),
        ("(x:", "(z:"),
        ("min = 0", "min = 1"),
        (", 2>", ", 3>"),
        ("_, 3", "_, 4"),
        (" = y", ""),
        ("a::B", "c::B"),
        ("optional(a::B)", "a::B"),
        ("g(x)", "g(y)"),
    ] {
        assert!(!one(a).is_same(&one(&a.replacen(from, to, 1))), "{from}");
    }
}

/// Each refusal: the text, its code, the part marked, and its first sentence.
#[test]
fn a_wrong_form_is_refused_at_its_place() {
    for (text, code, marked, sentence) in [
        (
            "workflow f -> File { g() }",
            "token_unexpected",
            "->",
            "The text must go on with the parameters in parentheses, such as `(reads: File)`, not `->`.",
        ),
        (
            "workflow f(x) -> File { g(x) }",
            "token_unexpected",
            ")",
            "The text must go on with `:` and the type of the parameter, such as `reads: File`, not `)`.",
        ),
        (
            "workflow f(\"s1.bam\") -> File { g() }",
            "token_unexpected",
            "\"s1.bam\"",
            "The text must go on with the name and the type of a parameter, such as `reads: File`, not a string.",
        ),
        (
            "workflow f(x: File) { g(x) }",
            "token_unexpected",
            "{",
            "The text must go on with `->` and the type of the result, such as `-> File`, not `{`.",
        ),
        (
            "workflow f(x: File) -> File = g(x)",
            "token_unexpected",
            "=",
            "The text must go on with `{` and the steps of the workflow, not `=`.",
        ),
        (
            "workflow f(x: File) -> File {\n}",
            "token_unexpected",
            "}",
            "The text must go on with a step, such as `sorted = sort(labs, crp)`, not `}`.",
        ),
        (
            "workflow f(x: File, x: File) -> File { g(x) }",
            "parameter_repeated",
            "x",
            "The parameter `x` must be declared once.",
        ),
        (
            "workflow f(x: File) -> File {\n  workflow h() -> File { g() }\n}",
            "workflow_nested",
            "workflow",
            "`workflow` must stand outside the braces of another workflow.",
        ),
        (
            "workflow f(if: File) -> File { g(x) }",
            "name_not_identifier",
            "if",
            "The name `if` must be another word, since r8 reserves this one.",
        ),
        (
            "workflow f(x: File) -> File {\n  a = g(x)\n  |> h()\n}",
            "operator_at_start",
            "|>",
            "An operator that continues a line must stand at the end of that line, not at the start of the next.",
        ),
    ] {
        let e = parse(text).expect_err(text);
        let record = e.record(text, &Neutral);
        assert_eq!(
            (&*record.code, at(text, e.span())),
            (code, marked),
            "{text}"
        );
        assert!(!e.is_incomplete(), "{text}");
        let print = record.render(&Neutral);
        let first = [sentence, " [", code, "]"].concat();
        assert_eq!(print.lines().next(), Some(&*first), "{text}");
    }
}

/// A prompt reads another line until the last brace.
#[test]
fn an_open_workflow_is_incomplete() {
    let text = "workflow f(\n  x: Array<double>,\n) -> File\n{\n  a = g(x)\n  a\n}";
    parse(text).expect("a workflow");
    for (i, _) in text.match_indices(['\n', ' ']).skip(1) {
        let e = parse(&text[..i]).expect_err("an open text");
        assert!(e.is_incomplete(), "{:?}: {e}", &text[..i]);
    }
}

/// An editor's text: a refused step leaves the statements after the workflow.
#[test]
fn a_refused_workflow_is_one_statement() {
    let text = "workflow f(x: File)\n  -> File\n{\n  a = g(x))\n  b = \n  b\n}\nz = 1";
    let refused = "workflow f(x: File) -> File {\n  a = g(,)\n  b = h(a)\n\n  b\n}\nz = 1";
    let nested = "workflow f(x: File) -> File {\n  a = 1 2\n  g({n: 1})\n}\n\nz = 1";
    for text in [refused, nested] {
        let found = statements(text);
        let parts: Vec<_> = found.iter().map(|s| at(text, s.span())).collect();
        let whole = text.strip_suffix("z = 1").expect("the last line").trim();
        assert_eq!(parts, [whole, "z = 1"]);
        assert!(found[0].error().is_some() && found[1].error().is_none());
    }
    // A text cut or without one character is read without a panic.
    for source in [text, CALL_VARIANTS] {
        for (i, c) in source.char_indices() {
            statements(&source[..i]);
            statements(&[&source[..i], &source[i + c.len_utf8()..]].concat());
        }
    }
}
