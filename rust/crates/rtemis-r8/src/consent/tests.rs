use super::*;
use crate::diagnostic::Diagnostic;
use crate::ir::{FieldPath, ProgramArgument};
use crate::problem::{Neutral, PythonSyntax, R8Syntax, RSyntax};
use crate::record::{decode_consent, encode_consent};

fn name(s: &str) -> Name {
    Name::new(s).unwrap()
}

fn text(s: &str) -> ProgramArgument {
    ProgramArgument::Text(s.into())
}

/// The parameter or the step `s`.
fn source(s: &str) -> ProgramArgument {
    ProgramArgument::Source(FieldPath::new(&[s]).unwrap())
}

fn command(program: &str, args: Vec<ProgramArgument>) -> Command {
    Command {
        program: program.into(),
        args,
        env: Vec::new(),
        pass_env: Vec::new(),
    }
}

fn sort() -> Command {
    command("samtools", vec![text("sort"), source("reads")])
}

/// A workflow of the namespace `study`, each step with its programs in `/usr/bin`.
fn workflow(workflow: &str, steps: Vec<(&str, Vec<Command>)>) -> RequestedWorkflow {
    let programs = |commands: Vec<Command>| {
        let of = |command: Command| RequestedProgram {
            file: Some(RequestedFile {
                path: format!("/usr/bin/{}", command.program),
                hash: Digest::of(command.program.as_bytes()),
            }),
            command,
        };
        commands.into_iter().map(of).collect()
    };
    RequestedWorkflow {
        name: QualifiedName::new(name("study"), name(workflow)),
        steps: steps
            .into_iter()
            .map(|(step, commands)| RequestedStep {
                step: name(step),
                programs: programs(commands),
            })
            .collect(),
    }
}

fn request(workflows: Vec<RequestedWorkflow>) -> ConsentRequest {
    ConsentRequest {
        workflows,
        changed: Vec::new(),
    }
}

/// The file of the first program of `asked`.
fn first_file(asked: &mut ConsentRequest) -> &mut Option<RequestedFile> {
    &mut asked.workflows[0].steps[0].programs[0].file
}

/// A request of `align`, whose step `sorted` starts `commands`.
fn align(commands: Vec<Command>) -> ConsentRequest {
    request(vec![workflow("align", vec![("sorted", commands)])])
}

fn allowed(asked: &ConsentRequest) -> ConsentRecord {
    let mut record = ConsentRecord {
        place: "/data/study/align.r8".into(),
        ..ConsentRecord::default()
    };
    record.allow(asked, 1_798_000_000_000_000);
    record
}

/// The calls that `record` does not allow, each as whether it replaces one.
fn asks(asked: &ConsentRequest, record: &ConsentRecord) -> Vec<bool> {
    let calls = asked.difference(record);
    assert_eq!(calls.is_empty(), asked.is_allowed(record));
    calls.iter().map(|c| c.before.is_some()).collect()
}

#[test]
fn an_equal_request_asks_nothing() {
    let asked = align(vec![sort()]);
    assert_eq!(asks(&asked, &ConsentRecord::default()), [false]);
    assert_eq!(asks(&asked, &allowed(&asked)), [] as [bool; 0]);
    assert_eq!(asked.text(&allowed(&asked), &Neutral), "");
}

#[test]
fn each_member_of_a_call_and_its_path_ask_again() {
    let record = allowed(&align(vec![sort()]));
    let mut changed = vec![sort(); 4];
    changed[0].args[0] = text("view");
    changed[1].args[1] = source("other");
    changed[2].env = vec![("OMP_NUM_THREADS".into(), text("4"))];
    changed[3].pass_env = vec!["HF_TOKEN".into()];
    for command in changed {
        assert_eq!(asks(&align(vec![command]), &record), [true]);
    }
    let mut moved = align(vec![sort()]);
    first_file(&mut moved).as_mut().unwrap().path = "/data/study/samtools".into();
    assert_eq!(asks(&moved, &record), [true]);
    // The text `reads` is another argument than the parameter `reads`.
    let quoted = command("samtools", vec![text("sort"), text("reads")]);
    assert_eq!(asks(&align(vec![quoted]), &record), [true]);
}

#[test]
fn an_updated_program_a_removed_call_and_a_renamed_step_ask_nothing() {
    let index = command("samtools", vec![text("index")]);
    let record = allowed(&align(vec![sort(), index]));
    let mut updated = align(vec![sort()]);
    first_file(&mut updated).as_mut().unwrap().hash = Digest::of(b"another build");
    assert!(updated.is_allowed(&record));
    let renamed = request(vec![workflow("map", vec![("ordered", vec![sort()])])]);
    assert!(renamed.is_allowed(&record));
}

#[test]
fn a_new_call_beside_a_kept_one_replaces_none() {
    let record = allowed(&align(vec![sort()]));
    let index = command("samtools", vec![text("index")]);
    assert_eq!(asks(&align(vec![index.clone(), sort()]), &record), [false]);
    // One earlier call is replaced once.
    let view = command("samtools", vec![text("view")]);
    assert_eq!(asks(&align(vec![index, view]), &record), [true, false]);
    // Another program is a new call.
    assert_eq!(
        asks(&align(vec![command("sambamba", Vec::new())]), &record),
        [false]
    );
}

#[test]
fn an_answer_replaces_the_calls_of_its_workflows_alone() {
    let count = request(vec![workflow(
        "count",
        vec![("counts", vec![command("salmon", Vec::new())])],
    )]);
    let mut record = allowed(&align(vec![sort()]));
    record.allow(&count, 2);
    assert!(align(vec![sort()]).is_allowed(&record) && count.is_allowed(&record));
    let index = align(vec![command("samtools", vec![text("index")])]);
    record.allow(&index, 3);
    assert!(!align(vec![sort()]).is_allowed(&record));
    assert!(count.is_allowed(&record));
    assert_eq!(record.programs.len(), 2);
    assert_eq!(
        (count.allowed_at(&record), index.allowed_at(&record)),
        (Some(2), Some(3))
    );
}

#[test]
fn a_call_keeps_the_time_of_the_answer_that_allowed_it() {
    let one = align(vec![sort()]);
    let mut record = ConsentRecord::default();
    record.allow(&one, 1);
    let two = align(vec![sort(), command("salmon", Vec::new())]);
    assert_eq!(two.allowed_at(&record), None);
    record.allow(&two, 2);
    assert_eq!(
        (one.allowed_at(&record), two.allowed_at(&record)),
        (Some(1), Some(2))
    );
    assert_eq!(align(Vec::new()).allowed_at(&record), None);
}

#[test]
fn the_first_question_lists_every_call_with_its_path() {
    let mut bwa = command("bwa", vec![text("mem"), source("genome")]);
    bwa.env = vec![("OMP_NUM_THREADS".into(), text("4"))];
    bwa.pass_env = vec!["HF_TOKEN".into()];
    let asked = request(vec![
        workflow("align", vec![("sorted", vec![bwa, sort()])]),
        workflow(
            "count",
            vec![("counts", vec![command("salmon", Vec::new())])],
        ),
    ]);
    assert_eq!(
        asked.text(&ConsentRecord::default(), &Neutral),
        r#"r8 is about to start 3 programs on this computer:

`align`
  `sorted`
    program("bwa", ["mem", genome], env = {OMP_NUM_THREADS: "4"}, pass_env = ["HF_TOKEN"])
      /usr/bin/bwa
    program("samtools", ["sort", reads])
      /usr/bin/samtools
`count`
  `counts`
    program("salmon")
      /usr/bin/salmon

If you allow this, r8 starts these programs now, and in later runs without asking again. r8 does not check what a program does."#
    );
}

#[test]
fn a_later_question_lists_the_differences_alone() {
    let record = allowed(&align(vec![sort()]));
    let view = command("samtools", vec![text("view"), source("reads")]);
    let salmon = command("salmon", Vec::new());
    let asked = request(vec![workflow(
        "align",
        vec![("sorted", vec![view]), ("counts", vec![salmon])],
    )]);
    let shown = asked.text(&record, &Neutral);
    let (calls, _) = shown.split_once("\n\nIf you").unwrap();
    assert_eq!(
        calls,
        r#"2 of 2 programs are new, or changed since you allowed the programs here:

`align`
  `sorted`
    before: program("samtools", ["sort", reads])
              /usr/bin/samtools
    now:    program("samtools", ["view", reads])
              /usr/bin/samtools
  `counts`
    program("salmon")
      /usr/bin/salmon"#
    );
}

#[test]
fn the_question_shows_every_argument_of_a_call() {
    let words = [
        "sort",
        "-@",
        "4",
        "-m",
        "2G",
        "-o",
        "sorted.bam",
        "reads.bam",
    ];
    let asked = align(vec![command("samtools", words.map(text).to_vec())]);
    let shown = asked.text(&ConsentRecord::default(), &Neutral);
    assert!(
        words.iter().all(|w| shown.contains(&format!("\"{w}\""))),
        "{shown}"
    );
}

#[test]
fn a_program_that_the_computer_lacks_stands_in_a_question_and_asks_none() {
    let salmon = command("salmon", Vec::new());
    let mut asked = align(vec![salmon.clone(), sort()]);
    *first_file(&mut asked) = None;
    let none = ConsentRecord::default();
    let shown = asked.text(&none, &Neutral);
    assert!(
        shown.starts_with("r8 is about to start 1 program on this computer:\n"),
        "{shown}"
    );
    assert!(
        shown.contains("    program(\"salmon\")\n      not found on this computer\n"),
        "{shown}"
    );
    let refused = ProgramsNotAllowed {
        request: &asked,
        record: &none,
    };
    let refused = Diagnostic::condition(&refused, &Neutral);
    assert_eq!(
        refused.headline,
        "`align` starts 1 program that you have not allowed."
    );
    // The answer to the question is none about the program, which asks once it is there.
    let record = allowed(&asked);
    assert_eq!(record.programs.len(), 1);
    assert_eq!(asks(&asked, &record), [] as [bool; 0]);
    assert_eq!(asked.allowed_at(&record), record.programs[0].at.into());
    assert_eq!(asks(&align(vec![salmon, sort()]), &record), [false]);
    // A program that has gone replaces no call.
    let mut gone = align(vec![sort()]);
    *first_file(&mut gone) = None;
    assert!(!gone.has_programs() && gone.is_allowed(&none) && asked.has_programs());
    assert_eq!(gone.text(&record, &Neutral), "");
}

#[test]
fn an_answer_that_is_not_kept_is_told() {
    let told = answer_not_kept("No space left on device").render(&Neutral);
    assert_eq!(
        told,
        "The programs start, but r8 could not keep your answer, so it asks again at the next run. [answer_not_kept]\n  No space left on device"
    );
}

#[test]
fn control_characters_of_a_path_are_escaped() {
    let mut asked = align(vec![sort()]);
    first_file(&mut asked).as_mut().unwrap().path = "/data/\u{1b}[2Jsamtools".into();
    let shown = asked.text(&ConsentRecord::default(), &Neutral);
    assert!(shown.contains(r"/data/\u{1b}[2Jsamtools"), "{shown}");
}

fn changed() -> ChangedProgram {
    ChangedProgram {
        workflow: QualifiedName::new(name("study"), name("align")),
        step: name("sorted"),
        program: "samtools".into(),
        path: "/usr/bin/samtools".into(),
        before: Digest::of(b"before").to_string(),
        now: Digest::of(b"now").to_string(),
        run: "20261227-142233-align-7f3a".into(),
        elapsed: Some(7_500.0),
    }
}

#[test]
fn a_changed_program_is_listed_with_its_kept_result() {
    let mut asked = align(vec![sort()]);
    assert_eq!(asked.changed_text(&Neutral), "");
    asked.changed = vec![changed()];
    let shown = asked.changed_text(&Neutral);
    assert_eq!(
        shown,
        format!(
            r#"A program has changed since an earlier run, whose result r8 can use again:

  "samtools" (/usr/bin/samtools)
    `sorted` of `align`, run 20261227-142233-align-7f3a, which took 2 h 5 min

{}"#,
            reuse_text(&Neutral)
        )
    );
    assert!(asked.is_allowed(&allowed(&asked)));
}

#[test]
fn a_time_is_stated_by_its_largest_units() {
    let times = [4.25, 59.0, 90.0, 3_600.0, 3_630.0, 3_600_000.0].map(time_taken);
    assert_eq!(
        times,
        ["4.2 s", "59 s", "2 min", "1 h", "1 h 1 min", "1,000 h"]
    );
}

#[test]
fn a_run_without_a_terminal_is_refused_in_the_words_of_each_host() {
    let asked = align(vec![sort()]);
    let record = ConsentRecord::default();
    let refused = ProgramsNotAllowed {
        request: &asked,
        record: &record,
    };
    let d = Diagnostic::condition(&refused, &Neutral);
    assert_eq!(d.code, "programs_not_allowed");
    assert_eq!(
        d.headline,
        "`align` starts 1 program that you have not allowed."
    );
    let detail = |s: &dyn Syntax| Diagnostic::condition(&refused, s).detail.unwrap();
    assert!(detail(&Neutral).contains(r#"program("samtools", ["sort", reads])"#));
    assert!(detail(&RSyntax).contains(r#"program("samtools", list("sort", reads))"#));
    assert!(detail(&PythonSyntax).contains(r#"program("samtools", ["sort", reads])"#));
}

#[test]
fn a_record_reads_back_whole_or_not_at_all() {
    let mut full = sort();
    full.env = vec![("OMP_NUM_THREADS".into(), text("4"))];
    full.pass_env = vec!["HF_TOKEN".into()];
    let record = allowed(&align(vec![full, sort()]));
    let bytes = encode_consent(&record);
    assert_eq!(decode_consent(&bytes), Some(record));
    let empty = ConsentRecord::default();
    assert_eq!(decode_consent(&encode_consent(&empty)), Some(empty));

    for end in 0..bytes.len() {
        assert_eq!(decode_consent(&bytes[..end]), None, "{end}");
    }
    for at in 0..bytes.len() {
        let mut damaged = bytes.clone();
        damaged[at] ^= 0x80;
        assert_eq!(decode_consent(&damaged), None, "{at}");
    }
    let longer = [&bytes[..], &[0]].concat();
    assert_eq!(decode_consent(&longer), None);
}

#[test]
fn a_changed_program_without_a_terminal_is_an_error_that_lists_it() {
    let mut asked = align(vec![sort()]);
    asked.changed = vec![changed()];
    let d = Diagnostic::condition(&ProgramsChanged { request: &asked }, &R8Syntax);
    assert_eq!(d.code, "programs_changed");
    let shown = d.render(&R8Syntax);
    assert!(
        shown.contains(
            r#"The program "samtools" has changed since it gave the kept result of `sorted`."#
        ) && shown.contains("run 20261227-142233-align-7f3a, which took 2 h 5 min"),
        "{shown}"
    );
    asked.changed.push(changed());
    let d = Diagnostic::condition(&ProgramsChanged { request: &asked }, &R8Syntax);
    assert!(
        d.headline.starts_with("2 programs have changed"),
        "{}",
        d.headline
    );
}

#[test]
fn an_answer_to_a_change_is_one_of_the_words_of_the_question() {
    for answer in OnCodeChange::ALL {
        assert_eq!(OnCodeChange::of(answer.name()), Some(answer));
        assert!(OnCodeChange::QUESTION.contains(&format!("`{}`", answer.name())));
    }
    assert_eq!(OnCodeChange::of("yes"), None);
}
