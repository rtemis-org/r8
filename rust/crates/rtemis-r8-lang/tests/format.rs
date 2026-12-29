//! The layout of statements in r8's one style.

use std::path::Path;

use rtemis_r8_lang::{format, indentation, parse};

/// Texts as typed, each with its layout.
const LAID_OUT: &[(&str, &str)] = &[
    ("any(x,|v|v>1)", "any(x, |v| v > 1)\n"),
    ("map(x, | v | -v)", "map(x, |v| -v)\n"),
    ("", ""),
    ("\n \n", ""),
    ("# only  ", "# only\n"),
    ("a=1\n\n\n\nb  =  -a", "a = 1\n\nb = -a\n"),
    ("-1+2\n!a", "-1 + 2\n!a\n"),
    ("a - -1", "a - -1\n"),
    ("(a+b)*2^-c", "(a + b) * 2 ^ -c\n"),
    ("`a b` . c + .x + @y.z", "`a b`.c + .x + @y.z\n"),
    ("namespace   trial", "namespace trial\n"),
    (
        "f ( {a : 1 , `b c`:[1,2 ,]} , )",
        "f(\n  {\n    a: 1,\n    `b c`: [1, 2],\n  },\n)\n",
    ),
    (
        "rule(!is_missing(crp)&&crp>-1.0)",
        "rule(!is_missing(crp) && crp > -1.0)\n",
    ),
    (
        "x=if a in[1,2]{\"b\"}else if(c){-1}else{2}",
        "x = if a in [1, 2] { \"b\" } else if (c) { -1 } else { 2 }\n",
    ),
    // A comma here decides whether the call is an expression.
    ("stats::scaled(x=crp,)", "stats::scaled(x = crp,)\n"),
    ("f([ ],{ })\r\n# é\r\nb", "f([], {})\r\n# é\r\nb\r\n"),
    ("labs|>head(5)", "labs |>\n  head(5)\n"),
    ("labs|>f()|>g()", "labs |>\n  f() |>\n  g()\n"),
    // A pipeline within brackets or a calculation stays on its line.
    ("mean(x|>map(.x+1))", "mean(x |> map(.x + 1))\n"),
    ("y=x|>mean()+1", "y = x |> mean() + 1\n"),
    // The brackets of an element follow its value.
    (
        "mean(labs [ @name ])-w[ i+1 ]*w[1][2]",
        "mean(labs[@name]) - w[i + 1] * w[1][2]\n",
    ),
    ("(x+1)|>abs()", "(x + 1) |>\n  abs()\n"),
    ("(labs|>head(5))", "(labs |> head(5))\n"),
    ("[x|>mean(),1]", "[x |> mean(), 1]\n"),
    (
        "labs|>filter(crp|>log()>1)",
        "labs |>\n  filter(crp |> log() > 1)\n",
    ),
    (
        "if x|>mean()>1{x|>sum()}else{2}",
        "if x |> mean() > 1 { x |> sum() } else { 2 }\n",
    ),
    ("map(x,|v|v|>abs())", "map(x, |v| v |> abs())\n"),
    // The braces of a workflow hold a line for each step.
    (
        "workflow f(x:Array<double(min=-1),2>(dim=[_,3])=y,)->optional ( a::B ){g(x)}",
        "workflow f(x: Array<double(min = -1), 2>(dim = [_, 3]) = y) -> optional(a::B) {\n  g(x)\n}\n",
    ),
    (
        "workflow f ( x:BTreeMap<string,Array<double>>=y )\n->File\n{ # a\n\n# b\n a=g(x)|>h()\n\n\n a # c\n\n# d\n} # e\nb=1",
        "workflow f(x: BTreeMap<string, Array<double>> = y) -> File {  # a\n  # b\n  a = g(x) |>\n    h()\n\n  a  # c\n\n  # d\n}  # e\nb = 1\n",
    ),
    (
        "workflow f()->File{g()}",
        "workflow f() -> File {\n  g()\n}\n",
    ),
    // An empty line keeps the parts in a bracket apart, but for the first.
    ("f(\n\n  a, # b\n\n  c\n\n)", "f(\n  a,  # b\n\n  c,\n)\n"),
    (
        "f(a # b\n , # c\n d # e\n # g\n)",
        "f(\n  a,  # b\n  # c\n  d,  # e\n  # g\n)\n",
    ),
    (
        "a = 1 + # b\n  # c\n 2 # d\n# e",
        "a = 1 +  # b\n  # c\n  2  # d\n# e\n",
    ),
    ("f( # a\n)", "f(  # a\n)\n"),
    // Lines of `///` stand as comments do, on the lines above their statement.
    (
        "a=1\n///  Two \"b\" # c  \n///\n # d\n///e\nb=2 # f\n\n\n/// g\nworkflow f()->File{\n/// h\nx=g()\nx}",
        "a = 1\n///  Two \"b\" # c\n///\n# d\n///e\nb = 2  # f\n\n/// g\nworkflow f() -> File {\n  /// h\n  x = g()\n  x\n}\n",
    ),
    ("/// a\r\nb=1", "/// a\r\nb = 1\r\n"),
    // A passage of prose has its lines as written.
    (
        "a=1\n\n\n\"\"\"\n* The  b's:\n\n\n  a=1 # x  \n\"\"\"\nb=2 # c\n\"\"\"\"\n\"\"\"\n\"\"\"\"",
        "a = 1\n\n\"\"\"\n* The  b's:\n\n\n  a=1 # x  \n\"\"\"\nb = 2  # c\n\"\"\"\"\n\"\"\"\n\"\"\"\"\n",
    ),
    (
        "\"\"\"\r\na  \r\n\"\"\"\r\n\r\nb=1",
        "\"\"\"\r\na  \r\n\"\"\"\r\n\r\nb = 1\r\n",
    ),
    (
        "\"\"\"\na\r\n\"\"\"\nb=1",
        "\"\"\"\r\na\r\n\"\"\"\r\nb = 1\r\n",
    ),
    (
        "workflow f()->File{\n\"\"\"\n a\n\"\"\"\ng()}",
        "workflow f() -> File {\n  \"\"\"\n a\n\"\"\"\n  g()\n}\n",
    ),
];

#[test]
fn a_text_takes_the_one_layout() {
    for (text, expected) in LAID_OUT {
        let new = format(text).unwrap_or_else(|e| panic!("{text:?}: {e}"));
        assert_eq!(&new, expected, "{text:?}");
        is_indented_as_written(&new);
    }
}

/// What does not fit takes a line for each part, and an expression no last comma.
#[test]
fn a_long_statement_takes_a_line_for_each_part() {
    let laid_out = "\
labs = read_table(
  \"labs.csv\",
  missing_strings = [\"\", \"NA\", \"unknown\", \"not measured\"],
  keep_text_in = \"crp\",
)
high = labs |>
  filter(
    is_missing(crp) ||
      crp > @cutoff && age >= 18 && is_fasting ||
      site in [\"Oslo\", \"Riga\"],
  ) |>
  set(
    {
      log_crp: log(crp),
      group: if age >= 65 {
        \"older\"
      } else if age >= 40 {
        \"middle\"
      } else {
        \"younger\"
      },
      share: count_of_the_first_visit /
        (count_of_the_first_visit + count_of_the_second_visit),
      middle: mean(
        crp_at_the_first_visit_of_the_patient,
        crp_at_the_second_visit_of_the_patient
      ),
    },
    unit = {
      crp: \"mg/L\",
    },
  ) |>  # one row a visit
  # the city of each site
  join(read_table(\"sites.csv\"), by = \"site\")
labs |>
  filter(
    site in [
      \"the first of the hospitals\",
      \"the second of the hospitals\",
      \"the third\"
    ],
  )
";
    assert_eq!(format(laid_out).as_deref(), Ok(laid_out));
    is_indented_as_written(laid_out);
    // Each statement on one line, but for the comments.
    let mut typed = String::new();
    for line in laid_out.lines() {
        let is_new = line.starts_with(char::is_alphabetic);
        typed += if is_new { "\n" } else { " " };
        typed += line.trim_start();
        typed += if line.contains('#') { "\n" } else { "" };
    }
    assert_eq!(format(&typed).as_deref(), Ok(laid_out), "{typed}");
}

/// A pipe ends its line and an entry of braces has its own, also where the statement
/// fits on one line. A call, a list, and braces around one value stay on theirs.
#[test]
fn pipes_and_entries_take_their_own_lines() {
    let laid_out = "\
adults = labs |>
  filter(age >= 18)
dat |>
  summarize(
    {
      N: n(),
      mean(each(base_type = \"double\"), skip_missing = true),
    },
    by = \"species\",
  )
labs = read_table(\"labs.csv\", missing_strings = [\"\", \"NA\"], header = true)
set(
  labs,
  {
    group: if age >= 65 { \"older\" } else { \"younger\" },
  },
  unit = {
    crp: \"mg/L\",
  },
)
join(labs |> filter(rule(crp > 10)), sites)
set(labs, {})
";
    let on_one_line = "\
adults=labs|>filter(age>=18)
dat|>summarize({N:n(),mean(each(base_type=\"double\"),skip_missing=true)},by=\"species\")
labs=read_table(\"labs.csv\",missing_strings=[\"\",\"NA\"],header=true)
set(labs,{group:if age>=65{\"older\"}else{\"younger\"}},unit={crp:\"mg/L\"})
join(labs|>filter(rule(crp>10)),sites)
set(labs,{})
";
    for text in [laid_out, on_one_line] {
        assert_eq!(format(text).as_deref(), Ok(laid_out));
    }
    is_indented_as_written(laid_out);
}

/// The width counts characters, and leaves a comment out.
#[test]
fn the_parameters_of_a_long_workflow_take_a_line_each() {
    let typed = "workflow call_variants(reads: File(format = \"bam\", secondary_files = [\".bai\"]), \
                 ref: File(format = \"fasta\")) -> File(format = \"vcf\") { program(\"bcftools\", \
                 [\"mpileup\", \"-f\", ref, reads]) |> program(\"bcftools\", [\"call\", \"-mv\"], \
                 stdout = output_file(\"variants.vcf\")) }";
    let laid_out = r#"workflow call_variants(
  reads: File(format = "bam", secondary_files = [".bai"]),
  ref: File(format = "fasta"),
) -> File(format = "vcf") {
  program("bcftools", ["mpileup", "-f", ref, reads]) |>
    program("bcftools", ["call", "-mv"], stdout = output_file("variants.vcf"))
}
"#;
    assert_eq!(format(typed).as_deref(), Ok(laid_out));
    is_indented_as_written(laid_out);
    // A type takes several lines within parentheses alone: `->` stands outside them.
    let long = "IndexMap<string, File(format = \"bam\", secondary_files = [\".bai\", \".csi\", \".md5\"])>";
    let typed = format!("workflow f(x: {long}) -> {long} {{ g(x) }}");
    let laid_out = r#"workflow f(
  x: IndexMap<
    string,
    File(format = "bam", secondary_files = [".bai", ".csi", ".md5"])
  >,
) -> IndexMap<string, File(
  format = "bam",
  secondary_files = [".bai", ".csi", ".md5"]
)> {
  g(x)
}
"#;
    assert_eq!(format(&typed).as_deref(), Ok(laid_out));
    is_indented_as_written(laid_out);
}

#[test]
fn a_line_holds_80_characters() {
    let of = |n: usize| format!("f(\"{}\", b)", "é".repeat(n - 8));
    let lines = |text: &str| rtemis_r8_lang::format(text).expect(text).lines().count();
    assert_eq!([lines(&of(80)), lines(&of(81))], [1, 4]);
    assert_eq!(lines(&(of(80) + " # a comment")), 1);
}

#[test]
fn a_text_with_an_error_has_no_layout() {
    assert_eq!(
        format("a = 1\nb = = 2"),
        Err(parse("a = 1\nb = = 2").unwrap_err())
    );
}

/// Each line of `text` that is not empty and in no passage has its own indentation, whether an
/// editor writes it after the lines before it or among all.
fn is_indented_as_written(text: &str) -> usize {
    let (mut start, mut count) = (0, 0);
    for line in text.split_inclusive('\n') {
        let spaces = line.len() - line.trim_start_matches(' ').len();
        if !line.trim().is_empty()
            && let Some(given) = indentation(text, start)
        {
            assert_eq!(given, spaces, "{line:?} in {text}");
            // An editor asks before the line has a text, but for a closing bracket.
            if !line.trim_start().starts_with([')', ']', '}', '>']) {
                assert_eq!(
                    indentation(&text[..start], start),
                    Some(spaces),
                    "{line:?} in {text}"
                );
            }
            count += 1;
        }
        start += line.len();
    }
    count
}

/// The formatter itself checks that a text keeps its tokens and comments, and that its
/// layout is stable. Here every statement of the sessions of the shell, as typed and
/// with a comment after each token, passes that check.
#[test]
fn the_statements_of_the_sessions_keep_their_content() {
    let sessions = Path::new(env!("CARGO_MANIFEST_DIR")).join("../rtemis-r8-shell/tests/sessions");
    let mut texts: Vec<String> = LAID_OUT.iter().map(|(text, _)| text.to_string()).collect();
    for entry in std::fs::read_dir(sessions).expect("the sessions") {
        let Ok(text) = std::fs::read_to_string(entry.expect("an entry").path()) else {
            continue;
        };
        for line in text.lines() {
            if let Some(typed) = line.strip_prefix("r8> ") {
                texts.push(typed.to_string());
            } else if let Some(more) = line.strip_prefix("  > ") {
                let typed = texts.last_mut().expect("a statement");
                *typed += "\n";
                *typed += more;
            }
        }
    }
    let (mut plain, mut commented) = (0, 0);
    let mut lines = 0;
    for text in &texts {
        if let Ok(new) = format(text) {
            plain += 1;
            lines += is_indented_as_written(&new);
        }
        for comment in [" # c\n", "\n# c\n", "\n\n  # c\n\n # d\n"] {
            for (i, _) in text.char_indices() {
                let new = [&text[..i], comment, &text[i..]].concat();
                // An open text of any form has an answer.
                indentation(&new, i + comment.len());
                commented += usize::from(format(&new).is_ok());
            }
        }
    }
    assert!(plain > 300 && commented > 5000, "{plain} and {commented}");
    assert!(lines > 1000, "{lines}");
}

/// The place of the next line in a text that is still being written, which `|` marks.
#[test]
fn a_line_that_is_written_has_its_place() {
    for (text, spaces) in [
        ("", 0),
        ("a = 1\n", 0),
        ("a =\n", 2),
        ("labs |>\n", 2),
        ("labs |>  # a pipe\n", 2),
        ("labs |>\n  filter(\n", 4),
        ("labs |>\n  filter(age >= 18 &&\n", 4),
        ("labs |>\n  filter(age >= 18)\n", 0),
        ("labs |>\n  filter(age >= 18) |>\n", 2),
        // An empty line ends a pipeline, and none within brackets.
        ("labs |>\n\n", 0),
        ("f(\n\n", 2),
        ("f(a,\n", 2),
        ("f(\n  a\n", 2),
        ("f(\n  a, b,\n", 2),
        ("map(x, |v|\n", 2),
        ("workflow f() -> File {\n", 2),
        ("workflow f() -> File {\n  a = g()\n", 2),
        ("workflow f() -> File {\n  a = g() |>\n", 4),
        ("workflow f() -> File {\n  g()\n}\n", 0),
        ("struct Patient {\n  /// Why.\n", 2),
        ("struct Patient {\n  #[unit(\"kg\")]\n", 2),
        ("struct Patient {\n  weight: double,\n", 2),
        // The steps count from the lines as they stand.
        ("f(\n    a,\n", 4),
        ("  labs |>\n", 4),
        // A mistake before the line changes nothing.
        ("a = = 1\nlabs |>\n", 2),
        ("a = read(\"labs.csv\nlabs |>\n", 2),
        ("a = 1 // two\nlabs |>\n", 2),
        (")\nlabs |>\n", 2),
        ("f(é, 😀,\n", 2),
    ] {
        assert_eq!(indentation(text, text.len()), Some(spaces), "{text:?}");
    }
    let closing = "f(\n  g(\n    a\n    )";
    assert_eq!(indentation(closing, 14), Some(2));
    let prose = "\"\"\"\n- a\n";
    assert_eq!(indentation(prose, prose.len()), None);
    let after = "\"\"\"\n- a\n\"\"\"\nlabs |>\n";
    assert_eq!(indentation(after, after.len()), Some(2));
}
