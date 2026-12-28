//! What a run's record holds of the programs, the process, and the machine.
#![cfg(unix)]

use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::time::Duration;

use rtemis_r8::identity::Digest;
use rtemis_r8::value::workflow_run::{
    ByName, Moment, Names, ProgramExit, RecordedValue, RunProcess,
};
use rtemis_r8_run::{
    Called, Ended, Exit, Outcome, ProcessState, Program, process_state, this_machine, this_process,
};

fn program(name: &str, arguments: &[&str], errors: &str) -> Program {
    Program {
        path: PathBuf::from("/opt/bin").join(name),
        name: name.into(),
        arguments: arguments.iter().map(Into::into).collect(),
        environment: Vec::new(),
        errors: PathBuf::from("/runs/r/01-sorted").join(errors),
    }
}

fn ended(exit: Exit) -> Ended {
    Ended {
        exit,
        cpu_time: Duration::from_millis(1500),
        peak_memory: 8_000_000_000,
        waited: Duration::from_millis(250),
        left_processes: false,
    }
}

#[test]
fn the_records_of_programs_hold_their_ends_and_no_sensitive_argument() {
    let (cat, head) = (
        program("cat", &["--key", "s3cret", "a.fq"], "errors-1.txt"),
        program("head", &[], "errors-2.txt"),
    );
    let digest = Digest::of(b"cat");
    let threads = RecordedValue::of_variable("4", false);
    let env = ByName(vec![("OMP_NUM_THREADS".into(), threads)]);
    let passed = Names(vec!["LICENSE".into()]);
    let called = [
        Called {
            program: &cat,
            digest,
            sensitive: &[1],
            env: &env,
            pass_env: &Names::default(),
        },
        Called {
            program: &head,
            digest,
            sensitive: &[],
            env: &ByName::default(),
            pass_env: &passed,
        },
    ];
    let outcome = Outcome {
        // The signal of a broken pipe.
        programs: vec![ended(Exit::Signal(13)), ended(Exit::Code(0))],
        elapsed: Duration::from_secs(2),
    };
    let records = outcome.records(&called);
    let first = &records[0];
    assert_eq!((&*first.name, &*first.path), ("cat", "/opt/bin/cat"));
    assert_eq!(first.hash, digest.to_string());
    let arguments = [Some("--key".into()), None, Some("a.fq".into())];
    assert_eq!(first.arguments.0, arguments);
    assert_eq!(first.exit, ProgramExit::Signal { signal: 13 });
    assert_eq!((first.cpu_time, first.waited), (1.5, 0.25));
    assert_eq!(first.peak_memory, 8e9);
    assert_eq!(first.errors, "errors-1.txt");
    // Each program states what it got.
    assert_eq!((&first.env, &first.pass_env), (&env, &Names::default()));
    assert_eq!(
        (&records[1].env, &records[1].pass_env),
        (&ByName::default(), &passed)
    );
    assert_eq!([first.cut_short, records[1].cut_short], [true, false]);
    assert_eq!(records[1].exit, ProgramExit::Code { code: 0 });
    assert_eq!(ProgramExit::from(Exit::Stopped), ProgramExit::Stopped);
}

#[test]
fn the_machine_has_its_names_and_its_memory() {
    let x = this_machine().unwrap();
    assert!(
        [&x.host, &x.system, &x.processor]
            .iter()
            .all(|n| !n.is_empty())
    );
    assert!(x.memory > 1e8, "{}", x.memory);
}

#[test]
fn a_process_runs_until_it_has_ended_and_its_id_alone_does_not_name_it() {
    let this = this_process().unwrap();
    assert_eq!(process_state(&this).unwrap(), ProcessState::Running);
    let earlier = RunProcess {
        started: Moment(this.started.0 - 60_000_000),
        ..this.clone()
    };
    assert_eq!(process_state(&earlier).unwrap(), ProcessState::Gone);
    let elsewhere = RunProcess {
        host: format!("not-{}", this.host),
        ..this.clone()
    };
    assert_eq!(process_state(&elsewhere).unwrap(), ProcessState::Elsewhere);

    // A process that has ended and was waited for.
    let mut child = Command::new("/bin/cat")
        .stdin(Stdio::null())
        .spawn()
        .unwrap();
    let id = child.id() as i32;
    child.wait().unwrap();
    let ended = RunProcess { id, ..this };
    assert_eq!(process_state(&ended).unwrap(), ProcessState::Gone);
}
