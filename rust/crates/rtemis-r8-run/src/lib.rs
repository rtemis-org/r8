//! Command line programs as steps of an R8 workflow.
//!
//! [`find()`] gives the file of a program, [`Environment::new()`] the variables that it
//! gets, and [`run()`] starts the programs of one step and waits for them. No system shell
//! reads an argument: each is one argument of the program, whatever its characters.
//!
//! [`RunFolder`] makes the folders of a run and of its steps, in which the programs work,
//! and links the inputs of a step beside them.
//!
//! [`prepare()`] gives the plan of a run before anything starts: the programs of each step,
//! and the steps whose results an earlier run holds. [`requested()`] gives the programs of a
//! workflow before a script has the arguments of its call.
//!
//! A step that calls one of r8's functions of tables, such as `filter()`, is computed here, over
//! the core's tables and the readers of `rtemis-r8-io`, for every host. [`tables`] gives the
//! same functions to a host for a call outside a workflow.
//!
//! [`PreparedRun::start()`] runs those steps in a thread of its own, whose events the host
//! takes by [`Run::next()`] or [`run_to_end()`].
//!
//! [`Outcome::records()`], [`this_machine()`], and [`this_process()`] give the parts of a
//! run's record that the system states, and [`process_state()`] whether the process of a
//! record still runs.
//!
//! [`user_zone()`] gives the zone in which the name of a run's folder states its start.
//!
//! [`ConsentStore`] keeps the programs that the user has allowed at each place.
//!
//! The feature `program`, on by default, holds all of it but [`tables`], which needs no process:
//! a build without the feature, such as r8 in the browser, has that module alone.
//!
//! The crate starts processes, computes those tables, makes those folders, keeps those answers,
//! and decides nothing else. Which programs a step calls, whether they may start, and what a record holds of
//! them, its caller decides. A failure is typed, with its facts, and `rtemis-r8` words it.

#[cfg(feature = "program")]
mod calls;
#[cfg(feature = "program")]
mod consent;
#[cfg(feature = "program")]
mod environment;
#[cfg(feature = "program")]
mod find;
#[cfg(feature = "program")]
mod folder;
#[cfg(feature = "program")]
mod inputs;
#[cfg(feature = "program")]
mod keys;
#[cfg(feature = "program")]
mod prepare;
#[cfg(all(unix, feature = "program"))]
mod record;
#[cfg(all(unix, feature = "program"))]
mod rerun;
#[cfg(feature = "program")]
mod results;
#[cfg(feature = "program")]
mod run;
#[cfg(all(unix, feature = "program"))]
mod signals;
#[cfg(all(not(unix), feature = "program"))]
#[path = "signals_none.rs"]
mod signals;
#[cfg(all(unix, feature = "program"))]
mod step;
#[cfg(all(unix, feature = "program"))]
mod system;
pub mod tables;
#[cfg(feature = "program")]
mod values;
#[cfg(all(unix, feature = "program"))]
mod workflow;
#[cfg(feature = "program")]
mod zone;

#[cfg(feature = "program")]
pub use consent::ConsentStore;
#[cfg(feature = "program")]
pub use environment::{Environment, UnsetVariable, is_language, is_library_path};
#[cfg(feature = "program")]
pub use find::{NotFound, find};
#[cfg(feature = "program")]
pub use folder::{RunFolder, StepFolder, pointer};
#[cfg(feature = "program")]
pub use inputs::{Input, LinkError, LinkedInputs, input_places};
#[cfg(feature = "program")]
pub use keys::build_id;
#[cfg(feature = "program")]
pub use prepare::{
    ChangedStep, FoundProgram, PrepareError, PreparedRun, PreparedStep, StepFault, StepIdentity,
    StepPlan, WorkflowCall, prepare, requested,
};
#[cfg(all(unix, feature = "program"))]
pub use record::{Called, ProcessState, process_state, this_machine, this_process};
#[cfg(feature = "program")]
pub use results::{DriveError, ResultFiles};
#[cfg(feature = "program")]
pub use run::{Ended, Exit, GRACE, Outcome, Pipeline, Program, StartError, Stop, WAIT, run};
#[cfg(feature = "program")]
pub use signals::SignalHold;
#[cfg(all(unix, feature = "program"))]
pub use step::StepFailure;
#[cfg(feature = "program")]
pub use values::{ConditionFault, format_step};
#[cfg(all(unix, feature = "program"))]
pub use workflow::{Event, Run, RunEnd, RunError, RunValue, StartFault, StartRefused, run_to_end};
#[cfg(feature = "program")]
pub use zone::user_zone;
