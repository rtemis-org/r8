//! The block `args`, the arguments that a run of a script takes.

use rtemis_r8::problem::Neutral;
use rtemis_r8_lang::{ScriptArgument, SourceSpan, StatementKind, format, parse, statements};

const BLOCK: &str = "metadata {\n  title: \"Labs\",\n}\n\nargs {\n  \
    /// Whose table the script reads.\n  \
    #[description(\"The table of the laboratory.\")]\n  \
    file: string,\n\n  \
    #[unit(\"years\")]\n  \
    #[description(\"The least age.\")]\n  \
    min_age: integer(min = 0) = 18,\n  \
    sites: Array<string> = [\"a\", \"b\"],\n}\n\nnamespace trial\n\nlabs = read_table(file)\n";

fn at(text: &str, span: SourceSpan) -> &str {
    &text[span.start as usize..span.end as usize]
}

fn arguments(text: &str) -> Vec<ScriptArgument> {
    let script = parse(text).unwrap_or_else(|e| panic!("{text}: {e}"));
    let blocks = script.statements().iter().filter_map(|s| match s.kind() {
        StatementKind::Arguments(arguments) => Some(arguments.to_vec()),
        _ => None,
    });
    blocks.flatten().collect()
}

#[test]
fn a_block_holds_each_argument_with_its_attributes() {
    let read = arguments(BLOCK);
    let [file, min_age, sites] = &read[..] else {
        panic!("{read:?}")
    };
    assert_eq!(file.parameter().name().name(), "file");
    assert_eq!(at(BLOCK, file.parameter().ty().span), "string");
    assert!(file.parameter().default().is_none());
    assert_eq!(file.description(), Some("The table of the laboratory."));
    assert_eq!(file.unit(), None);
    let rationale = file.rationale().map(|r| r.text());
    assert_eq!(rationale, Some("Whose table the script reads."));
    let default = min_age.parameter().default().expect("a default");
    assert_eq!(at(BLOCK, default.span()), "18");
    assert_eq!(min_age.unit(), Some("years"));
    assert_eq!(min_age.description(), Some("The least age."));
    let spans = min_age.attributes().iter().map(|a| at(BLOCK, a.span()));
    let written = ["#[unit(\"years\")]", "#[description(\"The least age.\")]"];
    assert_eq!(spans.collect::<Vec<_>>(), written);
    assert_eq!(min_age.attributes()[0].word().name(), "unit");
    assert!(sites.attributes().is_empty() && sites.rationale().is_none());
    assert!(arguments("args {}").is_empty());
    // Before anything but `=` and a brace, the word is a name.
    assert_eq!(arguments("args = 1\nargs + 1"), []);
}

#[test]
fn a_block_has_one_layout() {
    assert_eq!(format(BLOCK).as_deref(), Ok(BLOCK));
    let typed = "args{ # a\n#[unit( \"mg\" ) ] #[description(\"b\")]\n# c\nx:Array<double(min=0.0)>=[1.0,2.0],\n\n\n/// d\ny:string # e\n}\nb=1";
    assert_eq!(
        format(typed).as_deref(),
        Ok(
            "args {  # a\n  #[unit(\"mg\")]\n  #[description(\"b\")]\n  # c\n  \
             x: Array<double(min = 0.0)> = [1.0, 2.0],\n\n  /// d\n  y: string,  # e\n}\nb = 1\n"
        )
    );
    assert_eq!(format("args { }").as_deref(), Ok("args {}\n"));
}

/// The refusal of each text: its code and the part that it marks.
#[test]
fn a_wrong_block_is_refused_at_its_place() {
    for (text, code, place) in [
        ("a = 1\nargs {}", "args_not_first", "args"),
        ("args {}\nargs {}", "args_not_first", "args"),
        ("namespace a\nargs {}", "args_not_first", "args"),
        ("args {}\nmetadata {}", "metadata_not_first", "metadata"),
        (
            "workflow w(x: File) -> File { args {} }",
            "args_not_first",
            "args",
        ),
        (
            "args { a: string, a: File }",
            "script_argument_repeated",
            "a",
        ),
        ("args { help: string }", "script_argument_reserved", "help"),
        ("args { a: string }\na = 1", "constant_repeated", "a"),
        ("args { a: string }\nconst a = 1", "constant_repeated", "a"),
        ("args { a }", "token_unexpected", "}"),
        ("args { \"a\": string }", "token_unexpected", "\"a\""),
        ("args { true: string }", "name_not_identifier", "true"),
        ("args { a: string b: string }", "token_unexpected", "b"),
        (
            "args { #[unt(\"mg\")] a: double }",
            "attribute_unknown",
            "unt",
        ),
        ("args { #[key] a: double }", "attribute_unknown", "key"),
        (
            "args { #[unit(\"mg\")] #[unit(\"mg\")] a: double }",
            "attribute_repeated",
            "unit",
        ),
        ("args { #[unit] a: double }", "attribute_value", "unit"),
        ("args { #[unit(1)] a: double }", "attribute_value", "unit"),
        (
            "args { #[unit(\" \")] a: double }",
            "attribute_value",
            "unit",
        ),
        (
            "args { #[unit(\"a\\nb\")] a: double }",
            "attribute_value",
            "unit",
        ),
        (
            "args { #[unit(\"a\", 1)] a: double }",
            "attribute_value",
            "unit",
        ),
        ("args { #[unit(\"a\") a: double }", "token_unexpected", "a"),
        (
            "args { #[\"unit\"] a: double }",
            "token_unexpected",
            "\"unit\"",
        ),
        ("args { #[unit(\"mg\")] }", "token_unexpected", "}"),
        ("#[unit(\"mg\")]\na = 1", "rule_syntax", "#["),
        ("/// a\nargs {}", "triple_slash_misplaced", "/// a"),
        ("args {\n/// a\n}", "triple_slash_misplaced", "/// a"),
        (
            "args {\n/// a\n\nb: string }",
            "triple_slash_misplaced",
            "/// a",
        ),
        (
            "args { /// a\nb: string }",
            "triple_slash_misplaced",
            "/// a",
        ),
        (
            "args {\n  a: string, /// a\n  b: string\n}",
            "triple_slash_misplaced",
            "/// a",
        ),
        (
            "args {\n#[unit(\"mg\")]\n/// a\nb: double }",
            "triple_slash_misplaced",
            "/// a",
        ),
        (
            "args {\nb: double /// a\n}",
            "triple_slash_misplaced",
            "/// a",
        ),
    ] {
        let e = parse(text).expect_err(text);
        let record = e.record(text, &Neutral);
        assert_eq!(record.code, code, "{text}\n{}", record.render(&Neutral));
        assert_eq!(at(text, e.span()), place, "{text}");
        // An editor refuses the same part and leaves the statements around it.
        let read = statements(text);
        let refused = read.iter().filter(|s| s.error().is_some()).count();
        assert_eq!(refused, 1, "{text}: {read:?}");
    }
}

#[test]
fn a_refusal_states_what_to_write() {
    let message = |text: &str| {
        parse(text)
            .expect_err(text)
            .record(text, &Neutral)
            .render(&Neutral)
    };
    for (text, stated) in [
        (
            "a = 1\nargs {}",
            "The block `args` must stand once, at the top of the text, or directly below the \
             block `metadata` where the text has one. [args_not_first]",
        ),
        (
            "args { a }",
            "An argument must state its type. [token_unexpected]",
        ),
        ("args { a }", "Suggestion: write `min_age: integer`"),
        (
            "args { optional by: string }",
            "The argument `by` must have a default in place of the word `optional`. \
             [script_argument_optional]",
        ),
        (
            "args { #[unt(\"mg\")] a: double }",
            "The attribute `unt` must be `description` or `unit`. [attribute_unknown]",
        ),
        (
            "args { #[unt(\"mg\")] a: double }",
            "Suggestion: args { #[unit(\"mg\")] a: double }",
        ),
        (
            "args { #[unit] a: double }",
            "The attribute `unit` must have one string of one line in parentheses after it. \
             [attribute_value]",
        ),
        (
            "args { #[unit] a: double }",
            "Suggestion: write `#[unit(\"mg/L\")]`",
        ),
        (
            "args { help: string }",
            "The argument `help` must have another name, since `r8 study.r8 --help` prints the help \
             of the script. [script_argument_reserved]",
        ),
        (
            "args {\n  a: string, /// a\n}",
            "`///` must stand on a line of its own, above the name of an argument and its \
             attributes. [triple_slash_misplaced]",
        ),
    ] {
        let message = message(text);
        assert!(message.contains(stated), "{message}");
    }
}

#[test]
fn an_open_block_is_incomplete() {
    for text in [
        "args {",
        "args {\n  a: string,",
        "args {\n  /// a",
        "args {\n  #[unit(\"mg\")]",
    ] {
        assert!(parse(text).expect_err(text).is_incomplete(), "{text}");
    }
}

/// The lines of `///` make no difference between two blocks, and each other part does.
#[test]
fn a_block_is_the_same_wherever_it_stands() {
    let is_same = |a: &str, b: &str| {
        let [a, b] = [a, b].map(|t| parse(t).expect(t).statements()[0].clone());
        a.is_same(&b)
    };
    let block = "args { #[unit(\"mg\")] a: double = 1.0 }";
    assert!(is_same(
        block,
        "args {\n  /// b\n  #[unit(\"mg\")]\n  a: double = 1.0, # c\n}"
    ));
    for other in [
        "args { a: double = 1.0 }",
        "args { #[unit(\"g\")] a: double = 1.0 }",
        "args { #[unit(\"mg\")] a: double = 2.0 }",
        "args { #[unit(\"mg\")] a: double }",
        "args { #[unit(\"mg\")] a: integer = 1.0 }",
        "args { #[unit(\"mg\")] b: double = 1.0 }",
        "args {}",
        "metadata {}",
    ] {
        assert!(!is_same(block, other), "{other}");
    }
}
