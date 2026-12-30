//! The r8 shell: a [`Session`] runs the statements of `rtemis-r8-lang` and
//! holds the values that they bind.
//!
//! [`Session::run`] is the whole interpreter. It reads no terminal and writes
//! to none: a [`Sink`] takes each [`Value`] that a statement gives and each
//! message, typed, and the host prints them. The binary `r8` is the host of a
//! terminal.
//!
//! ```
//! use rtemis_r8_shell::{Session, Transcript};
//!
//! let mut session = Session::new();
//! let mut out = Transcript::default();
//! session.run("cutoff = 10\ncutoff", &mut out).unwrap();
//! assert_eq!(out.text(), "cutoff: 10\n10\n");
//! ```

mod arguments;
mod arrays;
mod assert;
#[cfg(feature = "documents")]
mod banner;
mod block;
mod calculation;
mod call;
mod changes;
mod columns;
mod command;
mod complete;
#[cfg(feature = "documents")]
pub mod document;
pub mod editing;
mod file_values;
mod files;
mod follow;
mod habits;
mod help;
mod hidden;
mod highlight;
mod items;
mod known;
mod lint;
mod log;
mod methods;
mod output;
#[cfg(feature = "program")]
mod page;
mod parameters;
mod possible;
#[cfg(feature = "program")]
mod programs;
mod recipe;
mod records;
mod refusal;
mod remove;
mod script;
mod script_help;
mod script_parts;
mod select;
#[cfg(feature = "server")]
pub mod server;
mod session;
mod suggest;
mod syntax;
mod tables;
#[cfg(test)]
mod tests;
mod topics;
mod value;
mod view;
mod words;
mod workflow;

pub use rtemis_r8::message::call_fault_text;
pub use workflow::DeclaredWorkflow;

#[cfg(feature = "program")]
pub use banner::banner;
pub use columns::{ColumnSummary, column_summaries};
pub use command::Command;
pub use complete::Completion;
pub use files::read_file;
pub use follow::{CallHelp, Followed};
pub use habits::names_elsewhere;
pub use help::{
    ArgumentBlock, ArgumentHelp, FunctionHelp, HelpPart, HelpText, HelpTitle, code_parts,
};
pub use hidden::{HiddenFault, HiddenScript, restore};
pub use highlight::{Highlight, highlight_code, highlight_tokens, page_colors, theme_color};
pub use known::{FileColumns, FileRead, KnownFiles, files_beside};
pub use lint::statements_in_prose;
pub use log::{Entry, Log};
pub use output::{
    ChangeAnswer, Output, Sink, Transcript, fault_text, message_text, restarted_text, stopped_text,
};
#[cfg(feature = "program")]
pub use page::{chart_element, chart_page, escaped};
#[cfg(feature = "program")]
pub use programs::{NotStarted, ProgramCaller, ProgramOptions};
pub use recipe::{RecipeArguments, SelectionForm};
pub use records::{ChangedScript, changed_script};
pub use script::write_whole;
pub use script_help::{asks_help, script_help};
pub use session::{Failure, Session};
pub use topics::page_address;
pub use value::{Table, TypeLabel, Value};
pub use view::{no_editor_text, reading};
