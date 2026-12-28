//! The start of the programs of one step, and how each ended.

use std::ffi::OsString;
use std::io;
use std::path::PathBuf;
use std::sync::atomic::{AtomicU8, Ordering};
use std::time::Duration;

/// The programs of one step, joined by pipes: each reads what the one before prints.
#[derive(Debug, Clone)]
pub struct Pipeline {
    /// The programs, at least one, in the order of the pipe.
    pub programs: Vec<Program>,
    /// The folder in which the programs run.
    pub directory: PathBuf,
    /// The file that the first program reads as its standard input; an empty input where
    /// there is none.
    pub input: Option<PathBuf>,
    /// The new file that takes what the last program prints.
    pub output: PathBuf,
}

/// One program and what it gets.
#[derive(Debug, Clone)]
pub struct Program {
    /// The program's file, as [`crate::find()`] gives it.
    pub path: PathBuf,
    /// The name by which the call names the program. The program reads it as its own name,
    /// and some write it into their results.
    pub name: OsString,
    /// The arguments.
    pub arguments: Vec<OsString>,
    /// The variables of its environment. It gets no other.
    pub environment: Vec<(OsString, OsString)>,
    /// The new file that takes what it prints as its errors.
    pub errors: PathBuf,
}

/// Why the programs of a step did not run. Those that had started are ended.
#[derive(Debug)]
#[non_exhaustive]
pub enum StartError {
    /// A pipeline without a program.
    Empty,
    /// The system is one on which R8 starts no program.
    SystemUnsupported,
    /// A file that is read or written by the step does not open.
    File {
        /// The file.
        path: PathBuf,
        /// The error of the system.
        error: io::Error,
    },
    /// A program does not start.
    Program {
        /// The program's place in the pipeline, from 0.
        index: usize,
        /// The error of the system.
        error: io::Error,
    },
    /// The system does not state how a program ended.
    Wait {
        /// The program's place in the pipeline, from 0.
        index: usize,
        /// The error of the system.
        error: io::Error,
    },
}

/// A request to stop the programs of a step, which another thread makes while [`run()`] waits
/// for them.
#[derive(Debug, Default)]
pub struct Stop(AtomicU8);

impl Stop {
    const ASKED: u8 = 1;
    const KILLED: u8 = 2;

    /// Asks the programs to end: each has [`GRACE`] to do so, and is then ended.
    pub fn ask(&self) {
        self.0.fetch_max(Stop::ASKED, Ordering::Relaxed);
    }

    /// Ends the programs at once, also those that were asked before.
    pub fn kill(&self) {
        self.0.fetch_max(Stop::KILLED, Ordering::Relaxed);
    }

    /// Whether the programs are to end.
    pub fn is_asked(&self) -> bool {
        self.0.load(Ordering::Relaxed) >= Stop::ASKED
    }

    /// Whether they are to end without a grace.
    pub(crate) fn is_killed(&self) -> bool {
        self.0.load(Ordering::Relaxed) == Stop::KILLED
    }
}

/// How a program ended.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Exit {
    /// By itself, with this code.
    Code(i32),
    /// By this signal.
    Signal(i32),
    /// By R8, after another program of the step had failed, the caller had asked by [`Stop`],
    /// or a signal had asked R8 to end.
    Stopped,
}

/// How a program ended, and what it used, with the processes that it started and waited
/// for. A result does not depend on what a program used, so no hash reads it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Ended {
    /// The end.
    pub exit: Exit,
    /// The CPU time, in user mode and in the kernel.
    pub cpu_time: Duration,
    /// The most memory that one of its processes held, in bytes.
    pub peak_memory: u64,
    /// How long the processes that the program had started ran on after its end, zero where
    /// none did.
    pub waited: Duration,
    /// Whether one of them still ran after [`WAIT`], so that R8 stopped it. What it was
    /// writing can be incomplete, so the step fails.
    pub left_processes: bool,
}

/// The time that the processes a program left in its group have to end by themselves.
pub const WAIT: Duration = Duration::from_secs(30);

/// The time that a program has between the signal that asks it to end, SIGTERM, and the
/// one that ends it, SIGKILL.
pub const GRACE: Duration = Duration::from_secs(10);

/// The signal that ends a program that writes into a pipe that nothing reads, the same
/// number on macOS and Linux.
pub(crate) const SIGPIPE: i32 = 13;

/// How the programs of a step ended.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Outcome {
    /// The end of each program, in the order of the pipe.
    pub programs: Vec<Ended>,
    /// The time from the start of the first program to the end of the last process.
    pub elapsed: Duration,
}

impl Outcome {
    /// Whether the program `index` was cut short without a failure: the signal of a broken
    /// pipe ended it, since the next program had read enough, and that one succeeded or
    /// was cut short itself.
    ///
    /// A program that turns the broken pipe into an exit code of its own is not cut short,
    /// since its code can state any failure.
    pub fn is_cut_short(&self, index: usize) -> bool {
        self.programs[index].exit == Exit::Signal(SIGPIPE)
            && !self.programs[index].left_processes
            && index + 1 < self.programs.len()
            && self.is_ok(index + 1)
    }

    fn is_ok(&self, index: usize) -> bool {
        let p = &self.programs[index];
        p.exit == Exit::Code(0) && !p.left_processes || self.is_cut_short(index)
    }

    /// The program that made the step fail; `None` where the step succeeded.
    ///
    /// Of several, it is the first that ended by itself: a program that ends early breaks
    /// the pipe of those before it and leaves those after it an incomplete input, and R8
    /// stops the others.
    pub fn failed(&self) -> Option<usize> {
        let failed = || (0..self.programs.len()).filter(|i| !self.is_ok(*i));
        let is_cause = |i: &usize| {
            let exit = self.programs[*i].exit;
            exit != Exit::Signal(SIGPIPE) && exit != Exit::Stopped
        };
        failed().find(is_cause).or_else(|| failed().next())
    }
}

/// `pipeline -> outcome`: starts the programs of `pipeline`, and waits until all of them
/// have ended.
///
/// The system joins the output of a program to the input of the next one, so that a pipe
/// takes no memory of this process. Every other output goes to a file of its own, so that
/// no program waits for a reader. The files are new: one that exists is refused before a
/// program starts.
///
/// Each program begins a session of its own, without the terminal: Ctrl-C reaches R8
/// alone, and a program that asks the terminal for a password fails in place of waiting.
/// Where a program fails, R8 stops those that still run, with every process of their
/// groups. The hook of the host ([`rtemis_r8::progress::call()`]) is
/// called while the programs run, so that the user's interrupt ends them the same way, and
/// the unwinding of the hook goes on once all of them have ended. A program is asked to end
/// and has [`GRACE`] to do so.
///
/// A program can end while processes that it started still write, as the `gzip` of
/// `>(gzip > out.gz)` in a script does. R8 waits up to [`WAIT`] for those of its group,
/// while the other programs go on. Where one still runs then, R8 stops the step, which
/// fails ([`Ended::left_processes`]). A process that leaves the group by itself, as a
/// daemon does, is outside of this. After a failure or an interrupt R8 does not wait.
///
/// While the programs run, the signals SIGTERM and SIGHUP to R8's own process, which the
/// scheduler of a cluster or a closed terminal sends, stop the programs as well, and then
/// take their earlier effect on R8, unless the caller holds them by a [`crate::SignalHold`]. A signal that the process ignores stays ignored. No
/// program can be stopped where SIGKILL ends R8: the programs then run on until they end
/// by themselves, and the files of the step remain, incomplete.
///
/// `stop` ends the programs from another thread, as after the user's interrupt. Those that
/// ran then read [`Exit::Stopped`], and the step has failed ([`Outcome::failed()`]): what they
/// wrote can be incomplete. [`Stop::is_asked()`] tells this end from a failure of a program.
pub fn run(pipeline: &Pipeline, stop: &Stop) -> Result<Outcome, StartError> {
    if pipeline.programs.is_empty() {
        return Err(StartError::Empty);
    }
    #[cfg(unix)]
    return crate::system::run(pipeline, stop, WAIT, GRACE);
    #[cfg(not(unix))]
    {
        let _ = stop;
        Err(StartError::SystemUnsupported)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_broken_pipe_is_no_failure_where_the_reader_succeeded() {
        use Exit::{Code, Signal, Stopped};
        let cut = Signal(SIGPIPE);
        for (exits, failed, cut_short) in [
            (&[Code(0), Code(0)][..], None, &[][..]),
            (&[cut, Code(0)], None, &[0]),
            // `head` ends the sort, which ends the reader before it.
            (&[cut, cut, Code(0)], None, &[0, 1]),
            (&[cut, Code(2)], Some(1), &[]),
            (&[Code(141), Code(0)], Some(0), &[]),
            (&[Signal(9), Code(0)], Some(0), &[]),
            // The last program has no reader that could have ended.
            (&[Code(0), cut], Some(1), &[]),
            (&[cut, Code(1), Code(1)], Some(1), &[]),
            (&[Code(3), Code(1)], Some(0), &[]),
            (&[Stopped, cut, Code(1), Stopped], Some(2), &[]),
        ] {
            let ended = |exit: &Exit| Ended {
                exit: *exit,
                cpu_time: Duration::ZERO,
                peak_memory: 0,
                waited: Duration::ZERO,
                left_processes: false,
            };
            let o = Outcome {
                programs: exits.iter().map(ended).collect(),
                elapsed: Duration::ZERO,
            };
            assert_eq!(o.failed(), failed, "{exits:?}");
            let found: Vec<usize> = (0..exits.len()).filter(|i| o.is_cut_short(*i)).collect();
            assert_eq!(found, cut_short, "{exits:?}");
        }
    }
}
