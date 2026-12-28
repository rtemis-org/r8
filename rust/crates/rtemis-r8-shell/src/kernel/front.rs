//! What the kernel tells the front ends beside the outputs of cells: the answers to their
//! requests, and whether it works.

use std::sync::{Arc, Condvar, Mutex};
use std::thread;
use std::time::Duration;

use serde_json::{Value as Json, json};

use super::message::{PROTOCOL, Request, Writer};
use super::zmtp::{Peer, Socket, locked};
use crate::interrupt;

/// How long the end of the kernel waits for the end of the cell that runs, which removes
/// its unfinished file. Jupyter waits five seconds for the kernel.
const CLOSE_TIME: Duration = Duration::from_secs(3);

/// A request, and the connection that takes its reply.
pub struct Asked {
    peer: Arc<Peer>,
    pub request: Request,
    /// Whether a cell before this one failed, so that it does not run.
    pub is_left_out: bool,
}

impl Asked {
    pub fn new(peer: Arc<Peer>, request: Request) -> Asked {
        Asked {
            peer,
            request,
            is_left_out: false,
        }
    }

    pub fn is_cell(&self) -> bool {
        self.request.kind == "execute_request"
    }

    /// The member `name` of the request, `true` or `false`; `or` where it states neither.
    pub fn flag(&self, name: &str, or: bool) -> bool {
        self.request.content[name].as_bool().unwrap_or(or)
    }
}

/// What the cell that runs is asked for.
#[derive(Debug, Default)]
struct State {
    is_running: bool,
    is_stopped: bool,
    /// The kernel ends, and starts no other cell.
    is_closing: bool,
}

/// The front ends, which share the kernel.
pub struct Front {
    writer: Writer,
    /// The socket that every front end hears.
    iopub: Socket,
    state: Mutex<State>,
    ended: Condvar,
}

impl Front {
    pub fn new(writer: Writer, iopub: Socket) -> Front {
        Front {
            writer,
            iopub,
            state: Mutex::default(),
            ended: Condvar::new(),
        }
    }

    /// Sends every front end the message `kind`, which `cause` led to.
    pub fn publish(&self, kind: &str, content: &Json, cause: &Asked) {
        let topic = [kind.as_bytes().to_vec()];
        let header = Some(&cause.request.header);
        let frames = self.writer.frames(&topic, kind, content, header);
        self.iopub.publish(&frames);
    }

    /// Sends every front end the message `kind` of the comm `id`, which no request led to.
    pub fn tell(&self, kind: &str, id: &str, data: &Json) {
        let content = json!({"comm_id": id, "data": data});
        let topic = [kind.as_bytes().to_vec()];
        let frames = self.writer.frames(&topic, kind, &content, None);
        self.iopub.publish(&frames);
    }

    /// Sends the front end that asked its reply.
    pub fn reply(&self, asked: &Asked, content: &Json) {
        let of = &asked.request;
        let kind = of.kind.trim_end_matches("_request").to_string() + "_reply";
        let frames = self
            .writer
            .frames(&of.route, &kind, content, Some(&of.header));
        asked.peer.send(&frames);
    }

    /// Does `work` for a request, during which the front ends show that the kernel works.
    pub fn during(&self, asked: &Asked, work: impl FnOnce()) {
        let state = |state: &str| {
            self.publish("status", &json!({"execution_state": state}), asked);
        };
        state("busy");
        work();
        state("idle");
    }

    /// Answers a request that runs no cell. A kind that the kernel does not know gets no
    /// reply, as the protocol asks.
    pub fn answer(&self, asked: &Asked) {
        let reply = match &*asked.request.kind {
            "kernel_info_request" => json!({
                "status": "ok",
                "protocol_version": PROTOCOL,
                "implementation": "r8",
                "implementation_version": env!("CARGO_PKG_VERSION"),
                "banner": concat!("r8 ", env!("CARGO_PKG_VERSION")),
                "language_info": {
                    "name": "r8",
                    "version": env!("CARGO_PKG_VERSION"),
                    "mimetype": "text/x-r8",
                    "file_extension": ".r8",
                },
                "help_links": [],
            }),
            "interrupt_request" => {
                stop(&mut locked(&self.state));
                json!({"status": "ok"})
            }
            "shutdown_request" => {
                self.close();
                let reply = json!({"status": "ok", "restart": asked.flag("restart", false)});
                self.reply(asked, &reply);
                self.publish("shutdown_reply", &reply, asked);
                std::process::exit(0);
            }
            "comm_info_request" => json!({"status": "ok", "comms": {}}),
            // The front end keeps the texts that it sent.
            "history_request" => json!({"status": "ok", "history": []}),
            _ => return,
        };
        self.reply(asked, &reply);
    }

    /// States that a cell runs, which a stop then ends. The thread of the cells waits here
    /// for the end of a kernel that closes.
    pub fn begin(&self) {
        let mut state = locked(&self.state);
        while state.is_closing {
            drop(state);
            thread::park();
            state = locked(&self.state);
        }
        (state.is_running, state.is_stopped) = (true, false);
    }

    /// Whether a stop of the cell came since [`Front::begin()`].
    pub fn is_stopped(&self) -> bool {
        locked(&self.state).is_stopped
    }

    pub fn end(&self) {
        locked(&self.state).is_running = false;
        self.ended.notify_all();
    }

    /// Ends the cell that runs, and lets no other start.
    fn close(&self) {
        let mut state = locked(&self.state);
        state.is_closing = true;
        stop(&mut state);
        let running = |s: &mut State| s.is_running;
        let _ = self.ended.wait_timeout_while(state, CLOSE_TIME, running);
    }
}

/// Ends the cell that runs. Between two cells a stop does nothing.
fn stop(state: &mut State) {
    if state.is_running {
        state.is_stopped = true;
        interrupt::stop();
    }
}
