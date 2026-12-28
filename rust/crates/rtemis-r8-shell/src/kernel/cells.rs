//! The cells of a notebook: each runs in the session of the kernel, and its values and
//! messages go to the front ends as they come.

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::text::notebook_html;
use rtemis_r8_lang::SourceSpan;
use rtemis_r8_shell::{
    Command, Failure, Session, Sink, Value, fault_text, message_text, stopped_text,
};
use serde_json::{Value as Json, json};

use super::charts::Charts;
use super::front::{Asked, Front};
use super::help;
use crate::interrupt::{self, Ended, guarded, or_else};

/// The characters of a line of `:values`.
const WIDTH: usize = 80;

/// The session of the kernel, the number of its last cell, and its charts.
#[derive(Default)]
pub struct Cells {
    session: Session,
    count: u64,
    charts: Charts,
}

/// Why a cell failed: a name, as of a class of errors, and the message.
struct Failed(String, String);

impl Cells {
    /// The cells of a new session, which keeps the hashes of files in the user's store. It starts
    /// the programs that the user has allowed in its folder, and asks about no other.
    pub fn new() -> Cells {
        let mut cells = Cells::default();
        let hashes = rtemis_r8_io::UserHashes::of_user();
        cells.session.keep_hashes(Box::new(hashes));
        let mut programs = crate::ProgramOptions::default();
        programs.store = rtemis_r8_run::ConsentStore::of_user();
        cells.session.set_program_options(programs);
        cells
    }

    /// The reply to a request that asks about the text of a cell; `None` for every other
    /// request, and where r8 itself fails.
    pub fn answer(&self, asked: &Asked) -> Option<Json> {
        let of = &asked.request;
        or_else(None, || help::answer(&self.session, &of.kind, &of.content))
    }

    /// `(front, asked) -> (reply, is_last)`: runs a cell, whose outputs `front` gets, and
    /// gives its reply, and whether the cells after it are left out.
    pub fn run(&mut self, front: &Front, asked: &Asked) -> (Json, bool) {
        self.charts.begin(&asked.request.metadata);
        if asked.is_left_out {
            // With a number, a front end would show the cell as one that ran.
            return (json!({"status": "aborted"}), false);
        }
        let code = asked.request.content["code"].as_str().unwrap_or_default();
        let is_silent = asked.flag("silent", false);
        if !is_silent && asked.flag("store_history", true) {
            self.count += 1;
        }
        let mut outputs = Outputs {
            front,
            asked,
            count: self.count,
            is_silent,
            plots: self.session.plots(),
            charts: &mut self.charts,
        };
        // A front end can ask for a stop as soon as it reads that the cell runs.
        front.begin();
        outputs.publish(
            "execute_input",
            json!({"code": code, "execution_count": self.count}),
        );
        let ended = guarded(|| {
            // The guard forgets a stop that came before it.
            if front.is_stopped() {
                interrupt::stop();
            }
            cell(&mut self.session, code, &mut outputs)
        });
        front.end();
        let Failed(name, message) = match ended {
            Ended::Whole(Ok(())) => {
                let reply = json!({
                    "status": "ok",
                    "execution_count": self.count,
                    "payload": [],
                    "user_expressions": {},
                });
                return (reply, false);
            }
            Ended::Whole(Err(failed)) => failed,
            Ended::Signal(_) => Failed("stopped".into(), stopped_text()),
            Ended::Fault(place) => Failed("fault".into(), fault_text(&place, true)),
        };
        let (first, rest) = message.split_once('\n').unwrap_or((&message, ""));
        // Quarto writes the name and the value above a traceback without styles, which would
        // state the first line twice.
        let mut traceback = vec![["\x1b[1m", first, "\x1b[0m"].concat()];
        traceback.extend(rest.lines().map(str::to_string));
        let code = [" [", &name, "]"].concat();
        let mut error = json!({
            "ename": name,
            "evalue": first.strip_suffix(&code).unwrap_or(first),
            "traceback": traceback,
        });
        outputs.publish("error", error.clone());
        error["status"] = json!("error");
        error["execution_count"] = json!(self.count);
        (error, asked.flag("stop_on_error", true))
    }
}

/// Runs a cell, which holds statements or one command, such as `:values`.
fn cell(session: &mut Session, code: &str, outputs: &mut Outputs) -> Result<(), Failed> {
    let refused = |message| Failed("command".into(), message);
    let ran = |ran: Result<(), Box<Failure>>| {
        ran.map_err(|f| Failed(f.error.code.to_string(), message_text(&f.error)))
    };
    let Some(command) = Command::of(code) else {
        return ran(session.run(code, outputs));
    };
    if let Some(help) = command.help(session) {
        let help = help.map_err(refused)?;
        outputs.stream("stdout", &help.to_string());
        return Ok(());
    }
    let done = match command {
        Command::RerunAll(_) => return ran(session.rerun_all(code, outputs)),
        Command::Values => {
            outputs.stream("stdout", &session.values(WIDTH));
            return Ok(());
        }
        Command::Log => {
            outputs.stream("stdout", session.log().text().trim_end());
            return Ok(());
        }
        Command::Save(arguments) => session.save(arguments, 0),
        Command::Distributions(argument) => session.set_plots(argument),
        Command::Title(title) => Ok(session.set_title(title)),
        Command::Run(file) => session.run_file(file, outputs, &mut |changed| {
            Err(changed.refusal_in_notebook())
        }),
        Command::Hash(file) => session.hash_file(file),
        other => Err(other.at_terminal_text("in a notebook")),
    };
    // Front ends paint the standard error as a failure.
    outputs.stream("stdout", &done.map_err(refused)?);
    Ok(())
}

/// The front ends, which take the outputs of a cell.
struct Outputs<'a> {
    front: &'a Front,
    asked: &'a Asked,
    count: u64,
    /// Whether the front end asked for no output.
    is_silent: bool,
    /// Whether the head of a table holds a plot of each column.
    plots: bool,
    charts: &'a mut Charts,
}

impl Outputs<'_> {
    fn publish(&self, kind: &str, content: Json) {
        if !self.is_silent {
            self.front.publish(kind, &content, self.asked);
        }
    }

    /// Sends the lines of `text` to the stream `name`, `stdout` or `stderr`.
    fn stream(&self, name: &str, text: &str) {
        let text = text.trim_end_matches('\n').to_string() + "\n";
        self.publish("stream", json!({"name": name, "text": text}));
    }
}

/// The line of a binding is the prompt's alone.
impl Sink for Outputs<'_> {
    fn value(&mut self, value: &Value, _: SourceSpan) {
        // A chart that no front end shows would keep the script of the next one.
        if self.is_silent {
            return;
        }
        let data = match value {
            Value::Chart(chart) => self.charts.data(chart, &self.asked.request.metadata),
            // The colors of the prompt.
            _ => json!({
                "text/plain": value.text(),
                "text/html": notebook_html(&value.layout_with(WIDTH, self.plots)),
            }),
        };
        self.publish(
            "execute_result",
            json!({"data": data, "metadata": {}, "execution_count": self.count}),
        );
    }

    fn binding(&mut self, _: &Diagnostic, _: SourceSpan) {}

    fn message(&mut self, message: &Diagnostic, _: SourceSpan) {
        self.stream("stderr", &message_text(message));
    }

    fn is_interrupted(&mut self) -> bool {
        interrupt::is_asked()
    }
}
