use std::fs;

use rtemis_r8::consent::ChangedProgram;

use super::*;
use crate::{Output, Transcript, Value as Held};

/// A host that answers a question with `answer`, and keeps the questions and the messages.
#[derive(Default)]
struct Asked {
    answer: Option<bool>,
    questions: Vec<String>,
    told: Transcript,
    on_change: Option<ChangeAnswer>,
}

impl Sink for Asked {
    fn value(&mut self, value: &Held, at: SourceSpan) {
        self.told.value(value, at);
    }
    fn binding(&mut self, line: &Diagnostic, at: SourceSpan) {
        self.told.binding(line, at);
    }
    fn message(&mut self, message: &Diagnostic, at: SourceSpan) {
        self.told.message(message, at);
    }
    fn ask(&mut self, text: &str) -> Option<bool> {
        self.questions.push(text.into());
        self.answer
    }
    fn ask_change(&mut self, text: &str) -> ChangeAnswer {
        self.questions.push(text.into());
        self.on_change.unwrap_or(ChangeAnswer::NoTerminal)
    }
}

fn workflow(name: &str, program: &str, flag: &str) -> String {
    let step = format!(r#"program("{program}", ["{flag}", reads], stdout = output_file("s.txt"))"#);
    format!("workflow {name}(reads: File) -> File {{ {step} }}\n")
}

fn sink(answer: Option<bool>) -> Asked {
    Asked {
        answer,
        ..Asked::default()
    }
}

/// A folder of one test with a script, removed at its end.
struct Folder(PathBuf);

impl Folder {
    fn new(name: &str) -> Folder {
        let own = format!("r8-programs-{name}-{}", std::process::id());
        let path = std::env::temp_dir().join(own);
        let _ = fs::remove_dir_all(&path);
        fs::create_dir_all(&path).expect("a folder");
        let folder = Folder(fs::canonicalize(path).expect("a path"));
        fs::write(folder.0.join("reads.r8"), "").expect("a script");
        folder
    }

    /// The declaration of `name`, whose step starts `sort` with `flag`.
    fn workflow(&self, name: &str, flag: &str) -> String {
        workflow(name, "sort", flag)
    }

    /// A session of the script, whose answers stand in `store` of the folder.
    fn session(&self) -> Session {
        let mut session = Session::of_file();
        session.set_script(&self.0.join("reads.r8"));
        let options = ProgramOptions {
            store: Some(ConsentStore::new(self.0.join("store"))),
            caller: ProgramCaller::Script("reads.r8".into()),
            ..ProgramOptions::default()
        };
        session.set_program_options(options);
        session
    }
}

impl Drop for Folder {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn names(session: &Session, text: &str) -> Vec<String> {
    let found = session.called_workflows(text);
    let name = |w: &DeclaredWorkflow| w.held.name().name.to_string();
    found.iter().map(name).collect()
}

#[test]
fn each_workflow_that_a_statement_calls_is_found_once() {
    let folder = Folder::new("calls");
    let both = folder.workflow("one", "-a") + &folder.workflow("two", "-b");
    let session = folder.session();
    for (calls, found) in [
        ("", &[][..]),
        ("one(File(\"a.fq\"))", &["one"]),
        (
            "x = File(\"a.fq\") |> two()\none(x)\ntwo(x)",
            &["two", "one"],
        ),
        ("[two(File(\"a.fq\"))]", &["two"]),
        ("write(one(File(\"a.fq\")), \"b.txt\")", &["one"]),
        ("one", &[]),
        ("sort(x, by = one(x))", &["one"]),
        ("write({a: two(x)}, \"b.txt\")", &["two"]),
        ("again = one\nagain(x)", &["one"]),
        ("one = two\none(x)", &["two"]),
        ("one = 3\none(x)", &[]),
        ("other::one(x)", &[]),
    ] {
        assert_eq!(names(&session, &[&both, calls].concat()), found, "{calls}");
    }
    // A call takes the declaration before it.
    let again = [&both, "one(x)\n", &folder.workflow("one", "-c"), "one(x)\n"].concat();
    assert_eq!(names(&session, &again), ["one", "one"]);
    let before = ["one(x)\n", &both].concat();
    assert_eq!(names(&session, &before), [] as [&str; 0]);
    // Every other value that holds a call of a workflow is an error of syntax.
    for value in [
        "1 + one(x)",
        "[1] |> map(|v| one(v))",
        "rule { one(x) }",
        "if true { one(x) } else { two(x) }",
    ] {
        let text = [&both, value].concat();
        assert!(parse(&text).is_err(), "{value}");
        assert_eq!(names(&session, &text), [] as [&str; 0]);
    }
    // A text that does not read runs no statement.
    assert_eq!(names(&session, &[&both, "one(x"].concat()), [] as [&str; 0]);
}

#[test]
fn a_script_asks_once_and_keeps_a_yes() {
    let folder = Folder::new("asks");
    let text = folder.workflow("sorted", "-a") + "sorted(File(\"a.fq\"))\n";
    for answer in [Some(false), None] {
        let mut host = sink(answer);
        let ended = folder.session().ask_before(&text, &mut host);
        let ended = ended.expect_err("no consent").text(Some("reads.r8"));
        match answer {
            Some(_) => assert_eq!(ended, "r8 ran no statement of reads.r8."),
            None => assert!(
                ended.starts_with(
                    "`sorted` starts 1 program that you have not allowed. [programs_not_allowed]\n"
                ) && ended.ends_with(
                    "run this code once in a terminal, where r8 asks whether it may start them; or allow them for this run alone with `r8 --allow-programs reads.r8`"
                ),
                "{ended}"
            ),
        }
        assert_eq!(host.questions.len(), 1);
    }
    let mut host = sink(Some(true));
    let session = folder.session();
    session.ask_before(&text, &mut host).expect("a consent");
    session.ask_before(&text, &mut host).expect("a consent");
    let later = folder.session();
    later.ask_before(&text, &mut host).expect("a kept consent");
    assert_eq!((host.questions.len(), host.told.text()), (1, String::new()));

    let changed = text.replace("-a", "-b");
    let mut host = sink(Some(false));
    let ended = later.ask_before(&changed, &mut host);
    assert!(matches!(ended, Err(NotStarted::Declined)));
    assert!(
        host.questions[0].contains("before: "),
        "{:?}",
        host.questions
    );
    // A `no` changes no answer before it.
    later.ask_before(&text, &mut host).expect("a kept consent");
    assert_eq!(host.questions.len(), 1);
}

#[test]
fn the_consent_of_a_run_states_what_gave_it() {
    let folder = Folder::new("source");
    let text = folder.workflow("sorted", "-a") + "sorted(File(\"a.fq\"))\n";
    let by = |session: &Session, host: &mut Asked| {
        let mut request = ConsentRequest::default();
        let w = session.called_workflows(&text).remove(0);
        let call = WorkflowCall {
            name: w.held.name().clone(),
            def: w.held.def(),
            arguments: Vec::new(),
            script: None,
            runs: &folder.0,
            directory: &folder.0,
            environment: std::env::vars_os().collect(),
            docs: session.declarations.clone(),
            rerun_all: false,
            build: None,
            hash_tables: false,
            zone: None,
        };
        let mut hashes = rtemis_r8_io::SessionHashes::default();
        let asked = requested(&call, &mut hashes, &mut |_| {});
        request.workflows.push(asked.expect("the programs"));
        let at = SourceSpan { start: 0, end: 0 };
        let consent = session.consent(&request, at, host).expect("a consent");
        consent.expect("a program").by
    };
    // An option keeps no answer.
    let mut allows = folder.session();
    allows.programs.options.allows_all = true;
    let host = &mut sink(None);
    assert_eq!(by(&allows, host), ConsentSource::CallOption);
    let host = &mut sink(Some(true));
    let first = folder.session();
    assert_eq!(by(&first, host), ConsentSource::Answer);
    assert_eq!(by(&first, host), ConsentSource::Answer);
    assert_eq!(by(&folder.session(), host), ConsentSource::KeptAnswer);
    assert_eq!(host.questions.len(), 1);
    let none = ConsentRequest::default();
    let at = SourceSpan { start: 0, end: 0 };
    assert_eq!(first.consent(&none, at, host).expect("no question"), None);
}

#[test]
fn an_answer_that_no_file_keeps_holds_for_the_session() {
    let folder = Folder::new("unkept");
    let text = folder.workflow("sorted", "-a") + "sorted(File(\"a.fq\"))\n";
    fs::write(folder.0.join("store"), "a file in the place of the folder").expect("a file");
    let session = folder.session();
    let host = &mut sink(Some(true));
    session.ask_before(&text, host).expect("a consent");
    session.ask_before(&text, host).expect("a consent");
    assert_eq!(host.questions.len(), 1);
    let told = host.told.text();
    assert!(
        told.starts_with("The programs start, but r8 could not keep your answer, so it asks again at the next run.\n"),
        "{told}"
    );
    assert!(matches!(host.told.outputs[..], [(Output::Message(_), _)]));
    // A `no` to another workflow, and a run that cannot ask, keep the answer before them.
    let other = folder.workflow("reversed", "-r") + "reversed(File(\"a.fq\"))\n";
    for answer in [Some(false), None] {
        let host = &mut sink(answer);
        assert!(session.ask_before(&other, host).is_err());
        session.ask_before(&text, host).expect("a consent");
        assert_eq!(host.questions.len(), 1);
    }
    folder.session().ask_before(&text, host).expect("a consent");
    assert_eq!(host.questions.len(), 2);
}

#[test]
fn a_missing_program_stops_a_script_where_its_step_always_runs() {
    let folder = Folder::new("missing");
    let always = workflow("sorted", "r8-absent", "-a") + "sorted(File(\"a.fq\"))\n";
    let host = &mut sink(Some(true));
    let ended = folder.session().ask_before(&always, host);
    let Err(NotStarted::Refused(error)) = ended else {
        panic!("{ended:?}");
    };
    assert_eq!((&*error.code, host.questions.len()), ("program_missing", 0));
}

#[test]
fn the_place_is_the_script_or_the_folder_of_the_session() {
    let folder = Folder::new("place");
    let script = folder.0.join("reads.r8");
    assert_eq!(folder.session().place(), script);
    assert_eq!(folder.session().runs_folder(), folder.0.join("r8_runs"));
    let here = fs::canonicalize(".").expect("a folder");
    let mut prompt = Session::new();
    assert_eq!(prompt.place(), here);
    prompt.set_script(Path::new("/dev/null"));
    assert_eq!(prompt.place(), here, "no regular file");
    let options = ProgramOptions {
        runs: Some(folder.0.join("runs")),
        ..ProgramOptions::default()
    };
    prompt.set_program_options(options);
    assert_eq!(prompt.runs_folder(), folder.0.join("runs"));

    let text = folder.workflow("sorted", "-a") + "sorted(File(\"a.fq\"))\n";
    let ended = Session::new().ask_before(&text, &mut sink(None));
    let told = ended.expect_err("no consent").text(None);
    let hint = format!(
        "Suggestion: run it once at the prompt of r8 in {}, where r8 asks whether it may start them",
        here.display()
    );
    assert!(told.ends_with(&hint), "{told}");
}

/// A changed program is asked about once for the run, unless an option answers.
#[test]
fn a_changed_program_needs_an_answer() {
    let name = |text| rtemis_r8::name::Name::new(text).expect("a name");
    let of = QualifiedName {
        namespace: name("session"),
        name: name("align"),
    };
    let digest = |text: &str| rtemis_r8::identity::Digest::of(text.as_bytes());
    let mut request = ConsentRequest::default();
    let mut session = Session::new();
    let ask = |session: &Session, request: &ConsentRequest, on_change| {
        let mut sink = Asked {
            on_change,
            ..Asked::default()
        };
        let answer = session.on_code_change(request, &of, &mut sink);
        let answer = answer.map_err(|e| message_text(&e));
        (answer, sink.questions.len())
    };
    assert_eq!(ask(&session, &request, None), (Ok(None), 0));
    request.changed = vec![ChangedProgram {
        workflow: of.clone(),
        step: name("sorted"),
        program: "samtools".into(),
        path: "/opt/samtools".into(),
        before: digest("a").to_string(),
        now: digest("b").to_string(),
        run: "r-1".into(),
        elapsed: Some(720.0),
    }];
    let keep = Some(OnCodeChange::Keep);
    let given = keep.map(ChangeAnswer::Given);
    assert_eq!(ask(&session, &request, given), (Ok(keep), 1));
    let (ended, _) = ask(&session, &request, Some(ChangeAnswer::Ended));
    assert_eq!(
        ended.expect_err("no answer"),
        "You chose neither `rerun` nor `keep`, so r8 did not start `align`. [programs_changed]\n  \
         Suggestion: to run `align`, call it again, and answer `rerun` or `keep` when r8 asks"
    );
    let (refused, _) = ask(&session, &request, None);
    let refused = refused.expect_err("no terminal");
    assert!(refused.contains("write `:rerun-all` before"), "{refused}");
    session.programs.options.on_code_change = keep;
    assert_eq!(ask(&session, &request, None), (Ok(keep), 0));
}
