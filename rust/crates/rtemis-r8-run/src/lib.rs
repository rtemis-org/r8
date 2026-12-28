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
//! The crate starts processes, computes those tables, makes those folders, keeps those answers,
//! and decides nothing else. Which programs a step calls, whether they may start, and what a record holds of
//! them, its caller decides. A failure is typed, with its facts, and `rtemis-r8` words it.

mod calls;
mod consent;
mod environment;
mod find;
mod folder;
mod inputs;
mod prepare;
#[cfg(unix)]
mod record;
#[cfg(unix)]
mod rerun;
mod results;
mod run;
#[cfg(unix)]
mod signals;
#[cfg(not(unix))]
#[path = "signals_none.rs"]
mod signals;
#[cfg(unix)]
mod step;
#[cfg(unix)]
mod system;
pub mod tables;
mod values;
#[cfg(unix)]
mod workflow;
mod zone;

pub use consent::ConsentStore;
pub use environment::{Environment, UnsetVariable, is_language, is_library_path};
pub use find::{NotFound, find};
pub use folder::{RunFolder, StepFolder, pointer};
pub use inputs::{Input, LinkError, LinkedInputs, input_places};
pub use prepare::{
    ChangedStep, FoundProgram, PrepareError, PreparedRun, PreparedStep, StepFault, StepIdentity,
    StepPlan, WorkflowCall, prepare, requested,
};
#[cfg(unix)]
pub use record::{Called, ProcessState, process_state, this_machine, this_process};
pub use results::{DriveError, ResultFiles};
pub use run::{Ended, Exit, GRACE, Outcome, Pipeline, Program, StartError, Stop, WAIT, run};
pub use signals::SignalHold;
#[cfg(unix)]
pub use step::StepFailure;
pub use values::{ConditionFault, format_step};
#[cfg(unix)]
pub use workflow::{Event, Run, RunEnd, RunError, RunValue, StartFault, StartRefused, run_to_end};
pub use zone::user_zone;
