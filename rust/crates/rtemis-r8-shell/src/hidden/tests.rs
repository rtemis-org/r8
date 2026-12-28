use super::*;

/// The script `text` with its values hidden, and the values.
fn hidden(text: &str) -> (HiddenScript, Vec<String>) {
    let mut values = Vec::new();
    let script = Session::following().hide(text, &mut values);
    assert_eq!(
        restore(&script.text, &values).as_deref(),
        Ok(text),
        "{}",
        script.text
    );
    (script, values)
}

/// Each fault as its line and its first line of words.
fn faults(text: &str) -> Vec<String> {
    let of = |f: HiddenFault| match f.told {
        Some(t) => t.error.headline,
        None => format!("withheld {}", f.code),
    };
    hidden(text).0.faults.into_iter().map(of).collect()
}

#[test]
fn the_values_of_a_script_become_marks() {
    let text = "labs = read_table(\"mrn-4417/labs.csv\")\n\
                one = labs |> filter(patient == \"MRN-004417\")\n\
                hiv = labs |> filter(diagnosis == \"HIV\" && age > 60) # as Dr. Ada asked\n\
                two = labs |> filter(patient == \"MRN-004417\")";
    let (script, values) = hidden(text);
    assert_eq!(
        script.text,
        "labs = read_table(\"<hidden 1>\")\n\
         one = labs |> filter(patient == \"<hidden 2>\")\n\
         hiv = labs |> filter(diagnosis == \"<hidden 3>\" && age > 60) # <hidden 4>\n\
         two = labs |> filter(patient == \"<hidden 2>\")"
    );
    assert_eq!(
        values,
        [
            "\"mrn-4417/labs.csv\"",
            "\"MRN-004417\"",
            "\"HIV\"",
            "# as Dr. Ada asked"
        ]
    );
    // The marks keep their numbers in a later text.
    let mut later = values.clone();
    let next = Session::following().hide("x = \"B\"\ny = \"HIV\"", &mut later);
    assert_eq!(next.text, "x = \"<hidden 5>\"\ny = \"<hidden 3>\"");
    assert_eq!(later[..4], values);
}

#[test]
fn a_number_is_hidden_where_it_is_compared_for_equality() {
    for (text, expected) in [
        (
            "t |> filter(id == 4417 && age > 60)",
            "t |> filter(id == \"<hidden 1>\" && age > 60)",
        ),
        (
            "t |> filter(4417 != id)",
            "t |> filter(\"<hidden 1>\" != id)",
        ),
        (
            "t |> filter(id in [1, 23])",
            "t |> filter(id in [\"<hidden 1>\", \"<hidden 2>\"])",
        ),
        (
            "t |> filter(id % 2 == 0)",
            "t |> filter(id % 2 == \"<hidden 1>\")",
        ),
        (
            "rule { any(id, .x == -7) }",
            "rule { any(id, .x == -\"<hidden 1>\") }",
        ),
        // Through names, also in several steps.
        (
            "k = 4417\nm = k + 1\nn = 5\nt |> filter(id == @m)",
            "k = \"<hidden 1>\"\nm = k + \"<hidden 2>\"\nn = 5\nt |> filter(id == @m)",
        ),
        (
            "t |> set({bmi: weight / 2.5 ^ 2})",
            "t |> set({bmi: weight / 2.5 ^ 2})",
        ),
        // A statement that does not parse, beside one that does.
        (
            "t |> filter(age > 4417\n",
            "t |> filter(age > \"<hidden 1>\"\n",
        ),
        ("x = 004417\ny = 5", "x = \"<hidden 1>\"\ny = 5"),
        ("x = 4417L", "x = \"<hidden 1>\""),
    ] {
        assert_eq!(hidden(text).0.text, expected, "{text}");
    }
}

/// Texts in quotes that r8 refuses, and comments of other languages, are hidden too.
#[test]
fn a_malformed_text_is_hidden() {
    for (text, expected) in [
        ("x = 'Ada L'", "x = '<hidden 1>'"),
        ("x = “Ada L”", "x = “<hidden 1>”"),
        ("x = \"Ada L\ny = 1", "x = \"<hidden 1>\ny = 1"),
        ("x = \"Ada \\q L\"", "x = \"<hidden 1>\""),
        ("x = `Ada L", "x = `<hidden 1>"),
        ("x = 1 // Ada L", "x = \"<hidden 1>\" // <hidden 2>"),
        ("# Ada L\n\n#Ada L", "# <hidden 1>\n\n# <hidden 2>"),
        ("t |> filter(`Ada L` > 1)", "t |> filter(`Ada L` > 1)"),
    ] {
        assert_eq!(hidden(text).0.text, expected, "{text}");
    }
}

/// The files of a text, each with the columns `id`, `site`, and `crp`.
#[derive(Debug)]
struct Labs(PathBuf);

impl KnownFiles for Labs {
    fn folder(&self) -> &Path {
        Path::new("")
    }

    fn columns(&self, _: &FileRead) -> Option<FileColumns> {
        let options = rtemis_r8_io::ReadTableOptions::default();
        let start = rtemis_r8_io::read_table_start(&self.0, &options, 1 << 16);
        Some(FileColumns {
            table: start.ok()?.table,
            is_guessed: false,
        })
    }

    fn beside(&self, _: &str, _: &str) -> Vec<String> {
        vec!["mrn.csv".to_string()]
    }
}

/// A session that knows the columns of every file.
fn knowing() -> Session {
    let file = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files/labs.csv");
    Session::following().with_files(Arc::new(Labs(file.into())))
}

#[test]
fn a_word_of_r8_and_a_known_column_stay() {
    let read = "labs = read_table(\"mrn.csv\")\n";
    let after = |line: &str| {
        let script = knowing().hide(&[read, line].concat(), &mut Vec::new());
        script.text.lines().last().map(str::to_string)
    };
    for line in [
        "labs |> summarize({n: n()}, by = [\"site\"])",
        "labs |> join(labs, by = \"id\", how = \"left\")",
        "labs |> select([\"crp\"])",
    ] {
        assert_eq!(after(line).as_deref(), Some(line));
    }
    for (line, expected) in [
        (
            "labs |> select([\"Ada\"])",
            "labs |> select([\"<hidden 2>\"])",
        ),
        // The name of a column where a value stands.
        (
            "labs |> filter(site == \"crp\")",
            "labs |> filter(site == \"<hidden 2>\")",
        ),
        (
            "other |> select([\"crp\"])",
            "other |> select([\"<hidden 2>\"])",
        ),
    ] {
        assert_eq!(after(line).as_deref(), Some(expected));
    }
}

#[test]
fn a_fault_is_worded_from_the_marks() {
    for (text, expected) in [
        ("a = 1\nlabs = read(\"x\")\nlabs |> filter(id == @b)", "@b"),
        (
            "read(\"x\") |> filter(site in [\"Ada\", \"Ada\"])",
            "\"<hidden 2>\"",
        ),
        (
            "read(\"x\") |> filter(site == \"Ada\" && site == \"Eve\")",
            "\"<hidden 3>\"",
        ),
        ("x = \"Ada", "must end with the mark"),
    ] {
        let told = faults(text);
        assert!(
            told.len() == 1 && told[0].contains(expected),
            "{text}: {told:?}"
        );
        assert!(!told[0].contains("Ada"), "{told:?}");
    }
    // Another fault stands there once the number is a mark.
    let fault = &hidden("x = 004417").0.faults[0];
    assert!(fault.told.is_none() && fault.withheld().contains("`rule_syntax`"));
    assert!(!fault.withheld().contains("4417"));
    let read = "read_table(\"mrn.csv\") |> filter(crpp > 1 && site == \"Ada\")";
    let script = knowing().hide(read, &mut Vec::new());
    let told = script.faults[0].told.as_ref().expect("the columns");
    assert!(told.error.headline.contains("crpp"), "{told:?}");
}

#[test]
fn marks_that_the_user_wrote_are_values() {
    let (script, values) = hidden("x = \"<hidden 2>\"\ny = \"A\" # <hidden 1>");
    assert_eq!(
        script.text,
        "x = \"<hidden 1>\"\ny = \"<hidden 2>\" # <hidden 3>"
    );
    assert_eq!(values, ["\"<hidden 2>\"", "\"A\"", "# <hidden 1>"]);
}

#[test]
fn a_change_with_marks_has_the_values() {
    let values = ["\"A\"", "4417", "# why", "'O\"K'", "\"open"].map(String::from);
    for (text, expected) in [
        (
            "x == \"<hidden 1>\" && y == \"<hidden 2>\"",
            "x == \"A\" && y == 4417",
        ),
        ("y == <hidden 2>", "y == 4417"),
        ("x # <hidden 3>", "x # why"),
        (
            "x = \"<hidden 4>\"\ny = '<hidden 4>'",
            "x = \"O\\\"K\"\ny = 'O\"K'",
        ),
        ("x = \"<hidden 5>\"", "x = \"open\""),
    ] {
        assert_eq!(restore(text, &values).as_deref(), Ok(expected), "{text}");
    }
    for (text, expected) in [
        (
            "x == \"<hidden 6>\"",
            "`<hidden 6>` must be a mark of the script, not a new one.",
        ),
        (
            "x == <hidden 0>",
            "`<hidden 0>` must be a mark of the script",
        ),
        ("x == \"a <hidden 1>\"", "must be the whole text"),
        ("x # as <hidden 3> says", "must be the whole text"),
        (
            "x == \"<hidden 3>\"",
            "must be written as a comment, `# <hidden 3>`",
        ),
        (
            "x # <hidden 1>",
            "must be written as a value, `\"<hidden 1>\"`",
        ),
    ] {
        let refused = restore(text, &values).expect_err(text);
        assert!(refused.contains(expected), "{text}: {refused}");
    }
}

/// The statements of each session under `tests/sessions/`, as one script.
fn corpus() -> Vec<String> {
    let folder = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions");
    let files = std::fs::read_dir(folder).expect("the sessions");
    let paths = files.map(|f| f.expect("a file").path());
    let mut found = Vec::new();
    for path in paths.filter(|p| p.extension().is_some_and(|e| e == "session")) {
        let text = std::fs::read_to_string(path).expect("a session");
        let mut lines = text.lines().peekable();
        let mut statement = String::new();
        while let Some(line) = lines.next() {
            if let Some(first) = line.strip_prefix("r8> ") {
                statement += first;
                while let Some(more) = lines.next_if(|l| l.starts_with("  > ")) {
                    statement += "\n";
                    statement += &more[4..];
                }
                statement += "\n";
            }
        }
        found.push(statement);
    }
    found
}

/// Every text of the sessions comes back as it was, no text in quotes that the marks hide
/// stands in a fault, and nine faults of ten keep their messages.
#[test]
fn the_faults_of_the_sessions_hold_no_hidden_value() {
    let (mut told, mut withheld) = (0, Vec::new());
    for text in corpus() {
        // Each value takes a text that no message of r8 holds.
        let mut n = 0;
        let marked: Vec<Change> = literals(&text)
            .into_iter()
            .filter(|l| l.kind != Kind::Number && l.is_closed)
            .filter(|l| !knowing().takes_word(&text, l.at.clone()))
            .map(|l| {
                n += 1;
                let source = &text[l.at.clone()];
                let new = l.marked(source, n).replace(&mark(n), &format!("zq{n}zq"));
                Change { at: l.at, new }
            })
            .collect();
        for text in [&changed(&text, &marked), &text] {
            let mut values = Vec::new();
            let script = knowing().hide(text, &mut values);
            assert_eq!(restore(&script.text, &values).as_ref(), Ok(text));
            assert!(!script.text.contains("zq"), "{}", script.text);
            for f in script.faults {
                match &f.told {
                    Some(t) => {
                        assert!(!format!("{t:?}").contains("zq"), "{text}: {t:?}");
                        told += 1;
                    }
                    None => withheld.push(format!("{}: {}", f.code, part(text, f.at))),
                }
            }
        }
    }
    assert!(
        withheld.len() * 9 <= told,
        "{told} told, {} withheld",
        withheld.len()
    );
}
