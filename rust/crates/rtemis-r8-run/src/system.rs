//! The programs of a step as processes of macOS and Linux.
//!
//! Each program leads a session, and so a group of processes, by whose number a signal
//! reaches what it started. The system frees the number once the program has been waited
//! for, and another program can then take it. So a program that has ended stays unwaited
//! until all of them have ended.

use std::fs::File;
use std::io;
use std::mem::MaybeUninit;
use std::os::unix::process::{CommandExt, ExitStatusExt};
use std::path::Path;
use std::process::{Child, Command, ExitStatus, Stdio};
use std::time::{Duration, Instant};

use rtemis_r8::progress;
use rtemis_r8::value::workflow_run::Moment;

use crate::run::{Ended, Exit, Outcome, Pipeline, SIGPIPE, StartError, Stop};
use crate::signals::SignalHold;

/// The longest time between two looks at the programs.
const LOOK: Duration = Duration::from_millis(20);

/// A program that has started.
struct Running {
    child: Child,
    state: State,
    /// The most memory that a look has found.
    seen: u64,
    /// When the program was seen to have ended, while processes of its group still run.
    waits: Option<Instant>,
    waited: Duration,
    left_processes: bool,
}

#[derive(Clone, Copy, PartialEq)]
enum State {
    Runs,
    /// It has ended by itself, with a failure or without one.
    Ended {
        is_failure: bool,
    },
    /// It ran when R8 stopped the programs.
    Stopped,
}

/// The programs of a step, which end with this value.
struct Programs<'a> {
    programs: Vec<Running>,
    /// What the caller asks.
    stop: &'a Stop,
    grace: Duration,
}

impl Drop for Programs<'_> {
    /// Ends the programs where the run does not go on: a start failed, or the hook of the
    /// host unwinds.
    fn drop(&mut self) {
        if !self.programs.is_empty() {
            self.stop();
            for p in &mut self.programs {
                let _ = p.child.wait();
            }
        }
    }
}

pub(crate) fn run(
    pipeline: &Pipeline,
    stop: &Stop,
    wait_limit: Duration,
    grace: Duration,
) -> Result<Outcome, StartError> {
    // The memory that a process inherits at its start counts as its own on Linux.
    let own_peak = peak_of_this_process();
    // Dropped after the programs, which have ended when the signal takes its effect.
    let signals = SignalHold::new();
    let started = Instant::now();
    let mut running = start(pipeline, stop, grace)?;
    loop {
        let look = Instant::now();
        if !running.look() {
            break;
        }
        // A look can read every process of the machine, so it takes a tenth of the time.
        let cost = look.elapsed() * 10;
        let is_asked = stop.is_asked() || signals.has_arrived();
        if running.has_failed() || running.has_left(wait_limit) || is_asked {
            running.stop();
            break;
        }
        progress::call();
        // A short program is not waited for much longer than it runs.
        let pause = (started.elapsed() / 10).clamp(Duration::from_micros(500), LOOK);
        std::thread::sleep(pause.max(cost.min(Duration::from_secs(1))));
    }
    let elapsed = started.elapsed();
    let programs = std::mem::take(&mut running.programs);
    let ended = programs.into_iter().enumerate().map(|(index, p)| {
        let (status, usage) = wait(&p.child).map_err(|error| StartError::Wait { index, error })?;
        let exit = match (p.state, status.code(), status.signal()) {
            (State::Stopped, ..) => Exit::Stopped,
            (_, Some(code), _) => Exit::Code(code),
            (_, None, signal) => Exit::Signal(signal.unwrap_or_default()),
        };
        Ok(Ended {
            exit,
            cpu_time: duration(usage.ru_utime) + duration(usage.ru_stime),
            peak_memory: match peak(&usage) {
                inherited if inherited <= own_peak => p.seen,
                peak => peak,
            },
            waited: p.waited,
            left_processes: p.left_processes,
        })
    });
    // Every program is waited for, also after one whose end is not known.
    let ended: Vec<Result<Ended, StartError>> = ended.collect();
    let programs = ended.into_iter().collect::<Result<_, _>>()?;
    Ok(Outcome { programs, elapsed })
}

fn start<'a>(
    pipeline: &Pipeline,
    stop: &'a Stop,
    grace: Duration,
) -> Result<Programs<'a>, StartError> {
    let new = |path: &Path| opened(path, File::create_new(path));
    let mut input = match &pipeline.input {
        Some(path) => Stdio::from(opened(path, File::open(path))?),
        None => Stdio::null(),
    };
    let mut output = Some(new(&pipeline.output)?);
    let errors = pipeline.programs.iter().map(|p| new(&p.errors));
    let errors = errors.collect::<Result<Vec<_>, _>>()?;
    let mut started = Programs {
        programs: Vec::new(),
        stop,
        grace,
    };
    let last = pipeline.programs.len() - 1;
    for (index, (program, errors)) in pipeline.programs.iter().zip(errors).enumerate() {
        let mut command = Command::new(&program.path);
        command
            .arg0(&program.name)
            .args(&program.arguments)
            .env_clear()
            .envs(program.environment.iter().map(|(n, v)| (n, v)))
            .current_dir(&pipeline.directory)
            .stdin(std::mem::replace(&mut input, Stdio::null()))
            .stderr(errors)
            .stdout(match output.take_if(|_| index == last) {
                Some(file) => Stdio::from(file),
                None => Stdio::piped(),
            });
        // A program inherits the signals that the thread which starts it blocks, and one that
        // blocks SIGTERM could not be asked to end. Signals that this process ignores stay
        // ignored, but for SIGPIPE, which `Command` gives its usual effect.
        //
        // SAFETY: the closure runs in the new process before the program, where it may call
        // functions that are safe in a signal's handler alone, as these three are.
        unsafe {
            command.pre_exec(|| {
                let mut none = MaybeUninit::<libc::sigset_t>::zeroed();
                libc::sigemptyset(none.as_mut_ptr());
                let set = libc::sigprocmask(libc::SIG_SETMASK, none.as_ptr(), std::ptr::null_mut());
                match set != 0 || libc::setsid() == -1 {
                    true => Err(io::Error::last_os_error()),
                    false => Ok(()),
                }
            });
        }
        let spawned = command.spawn();
        // The command holds this process's half of the pipe before it, which must close for
        // the program before to learn that its reader has ended.
        drop(command);
        let mut child = spawned.map_err(|error| StartError::Program { index, error })?;
        if let Some(pipe) = child.stdout.take() {
            input = pipe.into();
        }
        started.programs.push(Running {
            child,
            state: State::Runs,
            seen: 0,
            waits: None,
            waited: Duration::ZERO,
            left_processes: false,
        });
    }
    Ok(started)
}

fn opened(path: &Path, file: io::Result<File>) -> Result<File, StartError> {
    file.map_err(|error| StartError::File {
        path: path.to_path_buf(),
        error,
    })
}

impl Programs<'_> {
    /// Notes which programs have ended, and gives whether a process still runs.
    fn look(&mut self) -> bool {
        let mut runs = false;
        for p in &mut self.programs {
            let was_running = p.state == State::Runs;
            if was_running {
                match has_failed(&p.child) {
                    Some(is_failure) => p.state = State::Ended { is_failure },
                    None => {
                        p.seen = p.seen.max(peak_of(&p.child));
                        runs = true;
                        continue;
                    }
                }
            }
            // A group in which nothing runs stays so.
            if was_running || p.waits.is_some() {
                let still = has_processes(id(&p.child));
                if still && p.waits.is_none() {
                    p.waits = Some(Instant::now());
                }
                p.waited = p.waits.map_or(Duration::ZERO, |since| since.elapsed());
                if !still {
                    p.waits = None;
                }
                runs |= still;
            }
        }
        runs
    }

    /// Notes which programs left a process that has run for `limit` after them, and gives
    /// whether one did.
    fn has_left(&mut self, limit: Duration) -> bool {
        for p in &mut self.programs {
            p.left_processes = p.waits.is_some() && p.waited >= limit;
        }
        self.programs.iter().any(|p| p.left_processes)
    }

    fn has_failed(&self) -> bool {
        let failed = State::Ended { is_failure: true };
        self.programs.iter().any(|p| p.state == failed)
    }

    /// Asks every program that runs to end, with what the programs started, and ends after
    /// the grace those that still run.
    fn stop(&mut self) {
        self.look();
        let runs: Vec<usize> = (0..self.programs.len())
            .filter(|i| {
                let p = &self.programs[*i];
                match p.state {
                    // What the program left is stopped before its time, so its result can
                    // be incomplete.
                    State::Ended { is_failure } => {
                        !is_failure && p.waits.is_some() && !p.left_processes
                    }
                    _ => true,
                }
            })
            .collect();
        for p in &self.programs {
            signal(&p.child, libc::SIGTERM);
        }
        let asked = Instant::now();
        while self.look() && asked.elapsed() < self.grace && !self.stop.is_killed() {
            std::thread::sleep(LOOK);
        }
        for p in &self.programs {
            signal(&p.child, libc::SIGKILL);
        }
        for i in runs {
            self.programs[i].state = State::Stopped;
            self.programs[i].waited = Duration::ZERO;
        }
    }
}

/// Sends `signal` to the group of `child`.
fn signal(child: &Child, signal: libc::c_int) {
    // SAFETY: `kill` takes numbers alone. The program is not waited for yet, so the number
    // is that of its own group.
    unsafe { libc::kill(-id(child), signal) };
}

/// Whether a process runs in `group`, whose leader has ended and is not waited for.
#[cfg(not(target_os = "linux"))]
fn has_processes(group: libc::pid_t) -> bool {
    // SAFETY: `kill` takes numbers alone, and the signal 0 is sent to no process. The system
    // counts no process that has ended.
    unsafe { libc::kill(-group, 0) == 0 }
}

/// Whether a process runs in `group`, whose leader has ended and is not waited for. `kill`
/// counts that leader on Linux, so `/proc` states the processes.
#[cfg(target_os = "linux")]
fn has_processes(group: libc::pid_t) -> bool {
    let Ok(processes) = std::fs::read_dir("/proc") else {
        return false;
    };
    processes.flatten().any(|p| {
        let name = p.file_name();
        if !name.as_encoded_bytes()[0].is_ascii_digit() {
            return false;
        }
        // `<number> (<name>) <state> <parent> <group> ...`, where the name can hold any byte.
        let stat = std::fs::read(p.path().join("stat")).unwrap_or_default();
        let Some(end) = stat.iter().rposition(|b| *b == b')') else {
            return false;
        };
        let rest = String::from_utf8_lossy(&stat[end + 1..]);
        let mut fields = rest.split_whitespace();
        let state = fields.next();
        let own = fields.nth(1).and_then(|g| g.parse().ok());
        own == Some(group) && !matches!(state, Some("Z" | "X"))
    })
}

/// The number of a program's process, of its session, and of its group.
fn id(child: &Child) -> libc::pid_t {
    child.id() as libc::pid_t
}

/// `None` where `child` still runs, and whether it failed where it has ended. It stays to be
/// waited for.
fn has_failed(child: &Child) -> Option<bool> {
    let mut info = MaybeUninit::<libc::siginfo_t>::zeroed();
    let options = libc::WEXITED | libc::WNOHANG | libc::WNOWAIT;
    // SAFETY: `waitid` writes one `siginfo_t` into `info`, which begins as zeros, a value of
    // the type. The process is a child of this one.
    let info = unsafe {
        if libc::waitid(libc::P_PID, child.id(), info.as_mut_ptr(), options) != 0 {
            // An interrupted call is made again at the next look.
            return None;
        }
        info.assume_init()
    };
    // SAFETY: the fields are those of the end of a child, and zeros where none has ended.
    let (process, status) = unsafe { (info.si_pid(), info.si_status()) };
    (process != 0).then_some(match info.si_code {
        libc::CLD_EXITED => status != 0,
        // A broken pipe alone is no failure: what reads the pipe decides.
        _ => status != SIGPIPE,
    })
}

/// Waits for `child`, and gives how it ended and what it used.
fn wait(child: &Child) -> io::Result<(ExitStatus, libc::rusage)> {
    let mut status = 0;
    let mut usage = MaybeUninit::<libc::rusage>::zeroed();
    loop {
        // SAFETY: `wait4` writes one status and one `rusage`, which begins as zeros, a value
        // of the type.
        let ended = unsafe { libc::wait4(id(child), &mut status, 0, usage.as_mut_ptr()) };
        if ended == id(child) {
            // SAFETY: as above.
            return Ok((ExitStatus::from_raw(status), unsafe { usage.assume_init() }));
        }
        let error = io::Error::last_os_error();
        if error.kind() != io::ErrorKind::Interrupted {
            return Err(error);
        }
    }
}

fn duration(t: libc::timeval) -> Duration {
    Duration::new(t.tv_sec as u64, t.tv_usec as u32 * 1000)
}

/// The most memory of a process, in bytes: the system states bytes on macOS and kibibytes on
/// Linux.
fn peak(usage: &libc::rusage) -> u64 {
    let scale = if cfg!(target_os = "macos") { 1 } else { 1024 };
    usage.ru_maxrss as u64 * scale
}

/// The most memory that this process has held, where a process that it starts counts that as
/// its own; 0 elsewhere.
fn peak_of_this_process() -> u64 {
    if !cfg!(target_os = "linux") {
        return 0;
    }
    let mut usage = MaybeUninit::<libc::rusage>::zeroed();
    // SAFETY: `getrusage` writes one `rusage`, which begins as zeros, a value of the type.
    let usage = unsafe {
        libc::getrusage(libc::RUSAGE_SELF, usage.as_mut_ptr());
        usage.assume_init()
    };
    peak(&usage)
}

/// The most memory that the process of `child` has held since its program began, by
/// `/proc`; 0 where there is none, as on macOS.
fn peak_of(child: &Child) -> u64 {
    if !cfg!(target_os = "linux") {
        return 0;
    }
    let status = std::fs::read_to_string(format!("/proc/{}/status", child.id()));
    let line = |s: &String| {
        let line = s.lines().find_map(|l| l.strip_prefix("VmHWM:"))?;
        line.split_whitespace().next()?.parse::<u64>().ok()
    };
    status.ok().as_ref().and_then(line).unwrap_or(0) * 1024
}

/// `() -> [host, system, release, processor]`: the names that the system has.
pub(crate) fn names() -> io::Result<[String; 4]> {
    let mut x = MaybeUninit::<libc::utsname>::zeroed();
    // SAFETY: `uname` writes one `utsname`, which begins as zeros, a value of the type.
    let x = unsafe {
        if libc::uname(x.as_mut_ptr()) != 0 {
            return Err(io::Error::last_os_error());
        }
        x.assume_init()
    };
    let text = |field: &[libc::c_char]| {
        let bytes: Vec<u8> = field.iter().map(|c| *c as u8).collect();
        let end = bytes.iter().position(|b| *b == 0).unwrap_or(bytes.len());
        String::from_utf8_lossy(&bytes[..end]).into_owned()
    };
    Ok([&x.nodename[..], &x.sysname, &x.release, &x.machine].map(text))
}

/// The memory of the machine, in bytes.
pub(crate) fn memory() -> io::Result<u64> {
    let size = |name| {
        // SAFETY: `sysconf` takes a number alone.
        let size = unsafe { libc::sysconf(name) };
        u64::try_from(size).map_err(|_| io::Error::last_os_error())
    };
    Ok(size(libc::_SC_PHYS_PAGES)? * size(libc::_SC_PAGESIZE)?)
}

/// The microseconds by which two looks at the start of one process can differ. Linux counts
/// the start from that of the machine, whose instant it corrects as the clock is set.
pub(crate) const START_TOLERANCE: i64 = if cfg!(target_os = "macos") {
    0
} else {
    2_000_000
};

/// `process ID -> start`: when the process started; `None` where no process has the ID.
#[cfg(target_os = "macos")]
pub(crate) fn start_of(id: i32) -> io::Result<Option<Moment>> {
    let mut info = MaybeUninit::<libc::proc_bsdinfo>::zeroed();
    let size = size_of::<libc::proc_bsdinfo>() as libc::c_int;
    // SAFETY: `proc_pidinfo` writes at most `size` bytes, those of one `proc_bsdinfo`.
    let written = unsafe {
        libc::proc_pidinfo(
            id,
            libc::PROC_PIDTBSDINFO,
            0,
            info.as_mut_ptr().cast(),
            size,
        )
    };
    if written != size {
        let error = io::Error::last_os_error();
        return match error.raw_os_error() {
            Some(libc::ESRCH) => Ok(None),
            _ => Err(error),
        };
    }
    // SAFETY: the call has written all of it.
    let info = unsafe { info.assume_init() };
    let micros = info.pbi_start_tvsec * 1_000_000 + info.pbi_start_tvusec;
    Ok(Some(Moment(micros as i64)))
}

/// `process ID -> start`: when the process started; `None` where no process has the ID.
#[cfg(target_os = "linux")]
pub(crate) fn start_of(id: i32) -> io::Result<Option<Moment>> {
    let stat = match std::fs::read(format!("/proc/{id}/stat")) {
        Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(None),
        stat => stat?,
    };
    // The name of the process, in parentheses, can hold any byte. The start is the 20th field
    // after it, in ticks since the start of the machine.
    let end = stat.iter().rposition(|b| *b == b')').unwrap_or(0);
    let rest = String::from_utf8_lossy(&stat[end..]).into_owned();
    let ticks = rest
        .split_whitespace()
        .nth(20)
        .and_then(|t| t.parse::<i64>().ok());
    let machine = std::fs::read_to_string("/proc/stat")?;
    let machine = machine.lines().find_map(|l| l.strip_prefix("btime "));
    let machine = machine.and_then(|t| t.trim().parse::<i64>().ok());
    // SAFETY: `sysconf` takes a number alone.
    let per_second = unsafe { libc::sysconf(libc::_SC_CLK_TCK) };
    match (ticks, machine) {
        (Some(ticks), Some(machine)) if per_second > 0 => {
            let since = ticks * 1_000_000 / per_second;
            Ok(Some(Moment(machine * 1_000_000 + since)))
        }
        _ => Err(io::ErrorKind::InvalidData.into()),
    }
}

/// `process ID -> start`: another system does not state it.
#[cfg(not(any(target_os = "macos", target_os = "linux")))]
pub(crate) fn start_of(_: i32) -> io::Result<Option<Moment>> {
    Err(io::ErrorKind::Unsupported.into())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::run::Program;

    /// A program that ignores the first signal is ended after the grace.
    #[test]
    fn a_program_that_goes_on_is_ended() {
        let folder = std::env::temp_dir().join(format!("r8-run-grace-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&folder);
        std::fs::create_dir_all(&folder).expect("a folder");
        let program = |body: &str, errors: &str| Program {
            path: "/bin/sh".into(),
            name: "sh".into(),
            arguments: ["-c", body].iter().map(Into::into).collect(),
            environment: vec![("PATH".into(), "/usr/bin:/bin".into())],
            errors: folder.join(errors),
        };
        // The second fails once the first ignores the signal.
        let ignores = "trap '' TERM; echo ready; while :; do sleep 0.05; done";
        let pipeline = Pipeline {
            programs: vec![program(ignores, "a"), program("read x; exit 2", "b")],
            directory: folder.clone(),
            input: None,
            output: folder.join("output"),
        };
        let grace = Duration::from_millis(300);
        let o = run(&pipeline, &Stop::default(), grace, grace).expect("a start");
        assert_eq!(o.programs[0].exit, Exit::Stopped);
        assert_eq!(o.failed(), Some(1));
        assert!(o.elapsed >= grace && o.elapsed < Duration::from_secs(10));
        // So is what a program left, which holds the pipe open until then, and the step fails.
        let leaves = "(trap '' TERM; echo ready; while :; do sleep 0.05; done) &";
        let pipeline = Pipeline {
            programs: vec![program(leaves, "c"), program("cat", "d")],
            output: folder.join("left"),
            ..pipeline
        };
        let o = run(&pipeline, &Stop::default(), grace, grace).expect("a start");
        assert_eq!((o.programs[0].exit, o.failed()), (Exit::Code(0), Some(0)));
        assert!(o.programs[0].waited >= grace);
        let left: Vec<bool> = o.programs.iter().map(|p| p.left_processes).collect();
        assert_eq!(left, [true, false]);
        assert!(o.elapsed < Duration::from_secs(10));
        std::fs::remove_dir_all(&folder).expect("the folder");
    }
}
