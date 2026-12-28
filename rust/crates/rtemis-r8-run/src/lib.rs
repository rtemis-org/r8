//! Command line programs as steps of an R8 workflow.
//!
//! [`find()`] gives the file of a program, [`Environment::new()`] the variables that it
//! gets, and [`run()`] starts the programs of one step and waits for them. No system shell
//! reads an argument: each is one argument of the program, whatever its characters.
//!
//! [`RunFolder`] makes the folders of a run and of its steps, in which the programs work.
//!
//! The crate starts processes, makes those folders, and decides nothing else. Which
//! programs a step calls, whether they may start, and what a record holds of them, its
//! caller decides. A failure is typed, with its facts and without words.

mod environment;
mod find;
mod folder;
mod run;
#[cfg(unix)]
mod signals;
#[cfg(not(unix))]
#[path = "signals_none.rs"]
mod signals;
#[cfg(unix)]
mod system;

pub use environment::{Environment, UnsetVariable, is_library_path};
pub use find::{NotFound, find};
pub use folder::{RunFolder, StepFolder};
pub use run::{Ended, Exit, GRACE, Outcome, Pipeline, Program, StartError, Stop, WAIT, run};
pub use signals::SignalHold;
