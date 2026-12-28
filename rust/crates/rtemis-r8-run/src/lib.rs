//! Command line programs as steps of an R8 workflow.
//!
//! [`find()`] gives the file of a program, [`Environment::new()`] the variables that it
//! gets, and [`run()`] starts the programs of one step and waits for them. No system shell
//! reads an argument: each is one argument of the program, whatever its characters.
//!
//! [`RunFolder`] makes the folders of a run and of its steps, in which the programs work.
//!
//! [`ConsentStore`] keeps the programs that the user has allowed at each place.
//!
//! The crate starts processes, makes those folders, keeps those answers, and decides nothing else. Which
//! programs a step calls, whether they may start, and what a record holds of them, its
//! caller decides. A failure is typed, with its facts and without words.

mod consent;
mod environment;
mod find;
mod folder;
mod run;
#[cfg(unix)]
mod signals;
#[cfg(unix)]
mod system;

pub use consent::ConsentStore;
pub use environment::{Environment, UnsetVariable, is_library_path};
pub use find::{NotFound, find};
pub use folder::{RunFolder, StepFolder};
pub use run::{Ended, Exit, GRACE, Outcome, Pipeline, Program, StartError, WAIT, run};
