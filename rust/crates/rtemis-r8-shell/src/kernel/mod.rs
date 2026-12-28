//! The kernel of r8 for Jupyter, which a front end starts with a connection file: it runs
//! the cells of a notebook in one session, and sends what they give.
//!
//! The thread that starts the kernel answers the requests of the shell socket, the cells
//! among them, one after another. The requests of the control socket, and a stop on either
//! socket, are answered on the threads of their connections, while a cell runs. So are the
//! questions of the viewers of tables.

mod cells;
mod charts;
mod connection;
mod front;
mod help;
mod install;
mod message;
mod tables;
mod zmtp;

use std::collections::VecDeque;
use std::convert::Infallible;
use std::net::SocketAddr;
use std::path::Path;
use std::sync::Arc;
use std::sync::mpsc::channel;
use std::thread;
use std::time::Duration;

use signal_hook::consts::SIGINT;

use crate::interrupt::listen;
use cells::Cells;
use connection::Connection;
use front::{Asked, Front};
pub use install::install;
use message::{Request, Writer};
use tables::Tables;
use zmtp::{Frames, Kind, Peer, Socket};

/// How long a cell that fails waits before its reply for the cells that a front end sent
/// with it, as "Run All" does, and which it then leaves out. A cell that a front end sends
/// after the reply runs.
const ABORT_TIME: Duration = Duration::from_millis(50);

/// `file -> never`: serves the front ends that know the connection file `file`, until one
/// of them ends the program. The error is the message for a file that the kernel does not
/// serve, or for a port that another program uses.
pub fn serve(file: &Path) -> Result<Infallible, String> {
    let text = std::fs::read_to_string(file).map_err(|e| {
        let file = file.display();
        format!(
            "r8 could not read {file}, the file that Jupyter writes when it starts r8: {e}.\n  \
             Suggestion: open a notebook with the kernel r8, for which Jupyter writes the file"
        )
    })?;
    let Connection {
        shell,
        control,
        stdin,
        iopub,
        heartbeat,
        key,
    } = Connection::read(&text)?;
    // A Ctrl-C ends the cell that runs, and no kernel.
    listen(&[SIGINT]);
    end_with_parent();
    let iopub = socket(iopub, Kind::Publisher, |_, _| {})?;
    let front = Arc::new(Front::new(Writer::new(key.clone()), iopub));
    let asked = move |peer: &Arc<Peer>, frames| {
        // A message without the right signature gets no answer.
        let request = Request::read(frames, &key).ok()?;
        Some(Asked::new(Arc::clone(peer), request))
    };
    let (sender, waiting) = channel();
    let tables = Tables::new(Arc::clone(&front));
    let _heartbeat = socket(heartbeat, Kind::Echo, |_, _| {})?;
    // No cell asks the user for a line.
    let _stdin = socket(stdin, Kind::Router, |_, _| {})?;
    let _control = {
        let (front, asked) = (Arc::clone(&front), asked.clone());
        socket(control, Kind::Router, move |peer, frames| {
            if let Some(asked) = asked(peer, frames) {
                front.during(&asked, || front.answer(&asked));
            }
        })?
    };
    let _shell = {
        let (front, tables) = (Arc::clone(&front), Arc::clone(&tables));
        socket(shell, Kind::Router, move |peer, frames| {
            let Some(asked) = asked(peer, frames) else {
                return;
            };
            // The notebooks of VS Code ask for a stop here, where it would wait for the end
            // of the cell that it is to stop.
            if asked.request.kind == "interrupt_request" {
                return front.during(&asked, || front.answer(&asked));
            }
            if matches!(
                &*asked.request.kind,
                "comm_open" | "comm_msg" | "comm_close"
            ) {
                return front.during(&asked, || tables.comm(&asked));
            }
            if tables.is_question(&asked) {
                return front.during(&asked, || tables.question(&asked));
            }
            let _ = sender.send(asked);
        })?
    };
    let mut cells = Cells::new();
    let mut next: VecDeque<Asked> = VecDeque::new();
    loop {
        let Some(asked) = next.pop_front().or_else(|| waiting.recv().ok()) else {
            // The shell socket holds the sender as long as the program runs.
            thread::park();
            continue;
        };
        front.during(&asked, || {
            if !asked.is_cell() {
                return match cells.answer(&asked) {
                    Some(reply) => front.reply(&asked, &reply),
                    None => front.answer(&asked),
                };
            }
            let (reply, is_last) = cells.run(&front, &tables, &asked);
            tables.take_session(cells.session());
            if is_last {
                thread::sleep(ABORT_TIME);
                next.extend(waiting.try_iter());
                next.iter_mut().for_each(|a| a.is_left_out = true);
            }
            front.reply(&asked, &reply);
        });
    }
}

/// `(address, kind, take) -> socket`: a socket of the kernel, or the message for an address
/// that it cannot take.
fn socket(
    address: SocketAddr,
    kind: Kind,
    take: impl Fn(&Arc<Peer>, Frames) + Send + Sync + 'static,
) -> Result<Socket, String> {
    Socket::listen(address, kind, take).map_err(|e| {
        format!(
            "r8 could not listen at {address}: {e}.\n  Suggestion: restart the kernel, for which \
             Jupyter chooses other ports"
        )
    })
}

/// Ends the program with the one that started it, where that is Jupyter, which asks for it
/// by a variable. A server that is killed ends no kernel itself.
fn end_with_parent() {
    #[cfg(unix)]
    if std::env::var_os("JPY_PARENT_PID").is_some() {
        use std::os::unix::process::parent_id;
        let parent = parent_id();
        thread::spawn(move || {
            while parent_id() == parent {
                thread::sleep(Duration::from_secs(1));
            }
            std::process::exit(0);
        });
    }
}
