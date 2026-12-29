//! Programs of the system as steps: what they get, what they print, and how they end.
#![cfg(unix)]

use std::cell::RefCell;
use std::ffi::{OsStr, OsString};
use std::fs;
use std::os::unix::fs::PermissionsExt;
use std::os::unix::process::ExitStatusExt;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

use rtemis_r8::progress::set_hook;
use rtemis_r8_run::{
    Exit, NotFound, Outcome, Pipeline, Program, SignalHold, StartError, Stop, find, run,
};

/// A folder of one test, removed at its end.
struct Folder(PathBuf);

impl Folder {
    fn new(name: &str) -> Folder {
        let own = format!("r8-run-{name}-{}", std::process::id());
        let path = std::env::temp_dir().join(own);
        let _ = fs::remove_dir_all(&path);
        fs::create_dir_all(&path).expect("a folder");
        Folder(path.canonicalize().expect("its path"))
    }

    fn at(&self, name: &str) -> PathBuf {
        self.0.join(name)
    }

    fn text(&self, name: &str) -> String {
        fs::read_to_string(self.at(name)).unwrap_or_else(|e| panic!("{name}: {e}"))
    }

    /// Writes an executable script of `sh`.
    fn script(&self, name: &str, body: &str) -> PathBuf {
        let path = self.at(name);
        fs::create_dir_all(path.parent().expect("a folder")).expect("a folder");
        fs::write(&path, format!("#!/bin/sh\n{body}\n")).expect("a script");
        fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).expect("its mode");
        path
    }

    /// The pipeline of the scripts `bodies` for `sh -c`, each with the arguments.
    fn pipeline(&self, bodies: &[(&str, &[&str])]) -> Pipeline {
        let program = |(i, (body, arguments)): (usize, &(&str, &[&str]))| {
            let mut all: Vec<OsString> = vec!["-c".into(), body.into(), "sh".into()];
            all.extend(arguments.iter().map(OsString::from));
            Program {
                path: "/bin/sh".into(),
                name: "sh".into(),
                arguments: all,
                environment: vec![("PATH".into(), "/usr/bin:/bin".into())],
                errors: self.at(&format!("errors.{i}")),
            }
        };
        Pipeline {
            programs: bodies.iter().enumerate().map(program).collect(),
            directory: self.0.clone(),
            input: None,
            output: self.at("output"),
        }
    }

    fn run(&self, bodies: &[(&str, &[&str])]) -> Outcome {
        run(&self.pipeline(bodies), &Stop::default()).expect("the programs start")
    }
}

fn exits(o: &Outcome) -> Vec<Exit> {
    o.programs.iter().map(|p| p.exit).collect()
}

/// Whether the process with the number that `text` holds has gone, within 5 s.
fn has_gone(text: &str) -> bool {
    let id = text.trim();
    assert!(!id.is_empty(), "a number");
    let runs = || {
        let mut check = std::process::Command::new("/bin/ps");
        let state = check.args(["-o", "stat=", "-p", id]).output();
        let state = state.expect("a list of processes").stdout;
        !state.is_empty() && !state.starts_with(b"Z")
    };
    let start = Instant::now();
    while runs() {
        if start.elapsed() > Duration::from_secs(5) {
            return false;
        }
        std::thread::sleep(Duration::from_millis(20));
    }
    true
}

impl Drop for Folder {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[test]
fn an_argument_reaches_its_program_as_written() {
    let f = Folder::new("arguments");
    let arguments = ["a b", "$HOME", "*", "'\"", "-x", "", "é\n;ls"];
    let o = f.run(&[("printf '<%s>' \"$@\"; pwd >&2", &arguments)]);
    assert_eq!(o.failed(), None);
    assert_eq!(f.text("output"), "<a b><$HOME><*><'\"><-x><><é\n;ls>");
    assert_eq!(Path::new(f.text("errors.0").trim_end()), f.0);
}

#[test]
fn a_program_gets_its_variables_and_its_name_alone() {
    let f = Folder::new("variables");
    let mut p = f.pipeline(&[("", &[])]);
    p.programs[0].path = "/usr/bin/env".into();
    p.programs[0].name = "env".into();
    p.programs[0].arguments.clear();
    p.programs[0].environment = vec![("A".into(), "1".into()), ("B".into(), "x y".into())];
    assert_eq!(run(&p, &Stop::default()).expect("a start").failed(), None);
    assert_eq!(f.text("output"), "A=1\nB=x y\n");
    let f = Folder::new("name");
    let mut p = f.pipeline(&[("echo $0", &[])]);
    p.programs[0].name = "aligner".into();
    p.programs[0].arguments.truncate(2);
    run(&p, &Stop::default()).expect("a start");
    assert_eq!(f.text("output"), "aligner\n");
}

#[test]
fn a_pipe_joins_programs_and_the_first_reads_the_input() {
    let f = Folder::new("pipe");
    fs::write(f.at("in"), "b\na\nc\n").expect("an input");
    let mut p = f.pipeline(&[
        ("cat; echo one >&2", &[]),
        ("sort", &[]),
        ("head -n 2", &[]),
    ]);
    p.input = Some(f.at("in"));
    let o = run(&p, &Stop::default()).expect("a start");
    assert_eq!(exits(&o), [Exit::Code(0); 3]);
    assert_eq!(f.text("output"), "a\nb\n");
    assert_eq!(f.text("errors.0"), "one\n");
    // Without an input, a program reads an end at once.
    let f = Folder::new("no-input");
    f.run(&[("cat; echo end", &[])]);
    assert_eq!(f.text("output"), "end\n");
}

/// Each program prints more than a pipe holds, as its output and its errors.
#[test]
fn long_outputs_block_no_program() {
    let f = Folder::new("long");
    let long =
        "i=0; while [ $i -lt 40000 ]; do echo 0123456789; echo 0123456789 >&2; i=$((i+1)); done";
    let both = format!("cat; {long}");
    let o = f.run(&[(long, &[]), (&both, &[])]);
    assert_eq!(o.failed(), None);
    assert_eq!(f.text("output").len(), 2 * 40_000 * 11);
    assert_eq!(f.text("errors.1").len(), 40_000 * 11);
}

#[test]
fn a_program_that_its_reader_cuts_short_fails_no_step() {
    let f = Folder::new("cut");
    let o = f.run(&[("exec yes", &[]), ("exec cat", &[]), ("head -n 1", &[])]);
    assert_eq!(
        exits(&o),
        [Exit::Signal(13), Exit::Signal(13), Exit::Code(0)]
    );
    assert_eq!((o.failed(), o.is_cut_short(0)), (None, true));
    assert_eq!(f.text("output"), "y\n");
    // A program that makes a code of the broken pipe fails.
    let f = Folder::new("own-code");
    let o = f.run(&[("yes; exit 3", &[]), ("head -n 1", &[])]);
    assert_eq!((o.failed(), o.is_cut_short(0)), (Some(0), false));
}

#[test]
fn every_exit_code_counts() {
    for (name, body, exit) in [
        ("code", "exit 4", Exit::Code(4)),
        ("killed", "kill -9 $$", Exit::Signal(9)),
    ] {
        // The programs beside it end by themselves or are stopped, whichever comes first.
        let f = Folder::new(name);
        let o = f.run(&[("cat", &[]), (body, &[]), ("cat", &[])]);
        assert_eq!((o.programs[1].exit, o.failed()), (exit, Some(1)));
    }
}

/// A program that does not start ends those before it.
#[test]
fn a_start_that_fails_leaves_no_program() {
    let f = Folder::new("start");
    let mut p = f.pipeline(&[("echo $$ >&2; exec sleep 600", &[]), ("cat", &[])]);
    p.programs[1].path = f.at("absent");
    let e = run(&p, &Stop::default()).expect_err("no program");
    assert!(matches!(e, StartError::Program { index: 1, .. }), "{e:?}");
    // The program is ended before or after it wrote its number.
    let id = f.text("errors.0");
    assert!(id.is_empty() || has_gone(&id));
    p.programs.clear();
    assert!(matches!(run(&p, &Stop::default()), Err(StartError::Empty)));
}

#[test]
fn a_file_that_exists_is_not_overwritten() {
    let f = Folder::new("exists");
    fs::write(f.at("output"), "kept").expect("a file");
    let p = f.pipeline(&[("touch started", &[])]);
    let e = run(&p, &Stop::default()).expect_err("a file that exists");
    assert!(matches!(&e, StartError::File { path, .. } if *path == p.output));
    assert_eq!(f.text("output"), "kept");
    assert!(!f.at("started").exists());
    let mut p = f.pipeline(&[("cat", &[])]);
    (p.output, p.input) = (f.at("new"), Some(f.at("absent")));
    assert!(
        matches!(run(&p, &Stop::default()), Err(StartError::File { path, .. }) if path == f.at("absent"))
    );
}

#[test]
fn a_program_is_the_first_of_its_name() {
    let f = Folder::new("find");
    let first = f.script("one/samtools", "");
    f.script("two/samtools", "");
    let bwa = f.script("two/bwa", "");
    fs::create_dir_all(f.at("one/bwa")).expect("a folder of the name");
    fs::write(f.at("one/minimap2"), "").expect("no program");
    let folders = std::env::join_paths([f.at("absent"), f.at("one"), "two".into()]).expect("PATH");
    let found = |name: &str| find(name, &folders, &f.0);
    assert_eq!(found("samtools"), Ok(first));
    assert_eq!(found("bwa"), Ok(bwa.clone()));
    assert_eq!(found("two/bwa"), Ok(bwa));
    let path = f.at("one/minimap2");
    assert_eq!(found("minimap2"), Err(NotFound::NotExecutable(path)));
    for (name, near) in [
        ("samtool", Some("samtools")),
        // A file that is no program is no suggestion.
        ("minimap", None),
        ("bcftools", None),
        ("two/bw", None),
        ("", None),
    ] {
        let nearest = near.map(String::from);
        assert_eq!(found(name), Err(NotFound::Absent { nearest }), "{name}");
    }
    assert!(find("sh", OsStr::new("/usr/bin:/bin"), &f.0).is_ok());
}

/// A program that fails ends the others, and what they started.
#[test]
fn a_failure_ends_the_programs_that_run() {
    let f = Folder::new("failure");
    let body = "sleep 600 & echo $! > child; echo ready; wait";
    let start = Instant::now();
    let o = f.run(&[
        (body, &[]),
        ("read x; exit 7", &[]),
        ("exec sleep 600", &[]),
    ]);
    assert_eq!(exits(&o), [Exit::Stopped, Exit::Code(7), Exit::Stopped]);
    assert_eq!(o.failed(), Some(1));
    assert!(start.elapsed() < Duration::from_secs(8));
    assert!(has_gone(&f.text("child")));
}

/// The hook of the host ends the programs, and its unwinding goes on.
#[test]
fn an_interrupt_ends_the_programs() {
    struct Interrupt;
    let f = Folder::new("interrupt");
    let body = "sleep 600 & echo $! > child.part; mv child.part child; wait";
    let p = f.pipeline(&[(body, &[]), ("cat", &[])]);
    thread_local! {
        static CHILD: RefCell<Option<PathBuf>> = const { RefCell::new(None) };
    }
    CHILD.set(Some(f.at("child")));
    set_hook(Some(|| {
        if CHILD.with_borrow(|c| c.as_ref().is_some_and(|c| c.exists())) {
            resume_unwind(Box::new(Interrupt));
        }
    }));
    let ended = catch_unwind(AssertUnwindSafe(|| run(&p, &Stop::default()).map(|_| ())));
    set_hook(None);
    let e = ended.expect_err("an interrupt");
    assert!(e.is::<Interrupt>());
    assert!(has_gone(&f.text("child")));
}

/// A program has no terminal, so none waits for a password.
#[test]
fn a_program_has_no_terminal() {
    let f = Folder::new("terminal");
    let o = f.run(&[("(: < /dev/tty) && echo a terminal", &[])]);
    assert_ne!(o.failed(), None);
    assert_eq!(f.text("output"), "");
}

/// What a program used is its own, and not that of the process that starts it.
#[test]
fn a_program_states_its_time_and_its_memory() {
    let held = vec![1_u8; 400 << 20];
    let f = Folder::new("resources");
    let busy = "i=0; while [ $i -lt 200000 ]; do i=$((i+1)); done";
    let o = f.run(&[(busy, &[]), ("sleep 0.2", &[])]);
    std::hint::black_box(&held);
    let (busy, idle) = (o.programs[0], o.programs[1]);
    assert!(busy.cpu_time > idle.cpu_time, "{o:?}");
    assert!(o.elapsed >= Duration::from_millis(200));
    for p in [busy, idle] {
        assert!((100 << 10..100 << 20).contains(&p.peak_memory), "{o:?}");
    }
}

/// A process that still writes after its program ended gives its whole output.
#[test]
fn a_step_waits_for_what_a_program_left() {
    let f = Folder::new("left");
    let body = "(sleep 0.2; echo two; echo whole > late) & echo one";
    let o = f.run(&[(body, &[]), ("cat", &[])]);
    assert_eq!(exits(&o), [Exit::Code(0); 2]);
    assert_eq!(o.failed(), None);
    assert!(o.programs.iter().all(|p| !p.left_processes));
    assert!(o.programs[0].waited > Duration::from_millis(100), "{o:?}");
    assert_eq!(o.programs[1].waited, Duration::ZERO);
    assert_eq!(f.text("output"), "one\ntwo\n");
    assert_eq!(f.text("late"), "whole\n");
}

/// A signal that asks R8 to end ends the programs first, and then R8. A signal that R8
/// ignores, as under `nohup`, its programs ignore as well. The test runs itself as the
/// process that gets the signal, which first sets the action of SIGHUP.
#[test]
fn a_signal_to_r8_ends_the_programs() {
    const RUNS: &str = "R8_RUN_TEST_SIGNAL";
    if let Some(name) = std::env::var_os(RUNS) {
        let action = match name == "ignored" {
            true => libc::SIG_IGN,
            false => libc::SIG_DFL,
        };
        // SAFETY: `signal` takes numbers alone, and the action is one of the system's own.
        unsafe { libc::signal(libc::SIGHUP, action) };
        let f = Folder::new(name.to_str().expect("a name"));
        let body = "sleep 600 & echo $! > child.part; mv child.part ../$1; wait";
        let child = format!("{}.child", name.display());
        let hold = (name == "hold").then(SignalHold::new);
        let ended = run(&f.pipeline(&[(body, &[&child])]), &Stop::default());
        if let Some(hold) = hold {
            // The step has ended, and this process goes on to its record until the hold ends.
            assert_eq!(exits(&ended.expect("a start")), [Exit::Stopped]);
            assert!(hold.has_arrived());
            fs::write(f.at("../hold.record"), "").expect("a record");
            drop(hold);
            fs::write(f.at("../hold.after"), "").expect("no record");
        }
        return;
    }
    let send = |signal: &str, to: &str| {
        let mut kill = std::process::Command::new("/bin/kill");
        let sent = kill.args([signal, to]).status();
        assert!(sent.expect("a signal").success(), "{signal}");
    };
    for (case, signal, number) in [
        ("TERM", "-TERM", 15),
        ("HUP", "-HUP", 1),
        ("ignored", "-TERM", 15),
        ("hold", "-TERM", 15),
    ] {
        let f = Folder::new(&format!("signal-{case}"));
        let own = std::env::current_exe().expect("this program");
        let mut r8 = std::process::Command::new(own)
            .args(["--exact", "a_signal_to_r8_ends_the_programs"])
            .env(RUNS, case)
            .env("TMPDIR", &f.0)
            .stdout(std::process::Stdio::null())
            .spawn()
            .expect("a start");
        let child = f.at(&format!("{case}.child"));
        let start = Instant::now();
        while !child.exists() && start.elapsed() < Duration::from_secs(20) {
            std::thread::sleep(Duration::from_millis(10));
        }
        let child = f.text(&format!("{case}.child"));
        let r8_id = r8.id().to_string();
        if case == "ignored" {
            send("-HUP", &r8_id);
            send("-HUP", child.trim());
            std::thread::sleep(Duration::from_millis(200));
            assert_eq!(r8.try_wait().expect("a state"), None);
            send("-0", child.trim());
        }
        send(signal, &r8_id);
        assert_eq!(r8.wait().expect("an end").signal(), Some(number));
        assert!(has_gone(&child));
        assert_eq!(f.at("hold.record").exists(), case == "hold");
        assert!(!f.at("hold.after").exists());
    }
}

/// Another thread stops the programs: by asking, which one that ignores SIGTERM outlasts, and
/// by ending them.
#[test]
fn a_stop_ends_the_programs() {
    let ready = "echo $$ > id.part; mv id.part id";
    let sleeps = format!("{ready}; exec sleep 600");
    // The program ignores the signal before it says that it runs.
    let ignores = format!("trap '' TERM; {ready}; while :; do sleep 0.1; done");
    for (name, body, is_kill) in [("ask", sleeps, false), ("kill", ignores, true)] {
        let f = Folder::new(&format!("stop-{name}"));
        let (p, stop) = (f.pipeline(&[(&body, &[]), ("cat", &[])]), Stop::default());
        let o = std::thread::scope(|s| {
            let ran = s.spawn(|| run(&p, &stop));
            while !f.at("id").exists() {
                std::thread::sleep(Duration::from_millis(5));
            }
            stop.ask();
            if is_kill {
                std::thread::sleep(Duration::from_millis(200));
                assert!(!ran.is_finished());
                stop.kill();
            }
            ran.join().expect("a run").expect("a start")
        });
        assert_eq!(o.programs[0].exit, Exit::Stopped, "{name}");
        assert_eq!(o.failed(), Some(0), "{name}");
        assert!(o.elapsed < Duration::from_secs(8), "{name}");
        assert!(has_gone(&f.text("id")), "{name}");
    }
}

/// A thread that blocks a signal starts programs that take it.
#[test]
fn a_program_blocks_no_signal() {
    let f = Folder::new("mask");
    let o = std::thread::scope(|s| {
        let blocking = || {
            let mut set = std::mem::MaybeUninit::<libc::sigset_t>::zeroed();
            // SAFETY: the set begins as zeros, and both calls write or read it alone. The
            // thread ends with the test.
            unsafe {
                libc::sigemptyset(set.as_mut_ptr());
                libc::sigaddset(set.as_mut_ptr(), libc::SIGTERM);
                libc::pthread_sigmask(libc::SIG_BLOCK, set.as_ptr(), std::ptr::null_mut());
            }
            f.run(&[("kill -TERM $$; echo it goes on", &[])])
        };
        s.spawn(blocking).join().expect("a run")
    });
    assert_eq!(exits(&o), [Exit::Signal(libc::SIGTERM)]);
    assert_eq!(f.text("output"), "");
}
