//! The costs of a call from one process to another, for `bench/hosts.sh`: the
//! start of a worker, an empty call, and a table each way.
//!
//! ```text
//! r8-bench-hosts start  <label> <times> <program> [argument...]
//! r8-bench-hosts empty  <label> <times> pipe|socket <program> [argument...]
//! r8-bench-hosts table  <label> <times> <way> there|back <file> <program> [argument...]
//! r8-bench-hosts worker
//! ```
//!
//! Each prints lines of a label, a measure, and its median. A worker answers on
//! its standard input and output (`link.rs`); `worker.R` and `worker.py` are the
//! workers of R and Python.

mod link;

use std::fs::File;
use std::io::{Cursor, Read, Seek, Write};
use std::os::fd::{FromRawFd, OwnedFd};
use std::os::unix::net::UnixStream;
use std::path::Path;
use std::process::{Child, Command, Stdio};
use std::sync::Arc;
use std::time::Instant;

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::r8d::{Reader, open_file, write, write_file};
use rtemis_r8::table::owned::{OwnedTable, OwnedView};

use link::{Link, Mapped, peak};

/// A table with its type, its declarations, and the size of its file.
struct Table {
    x: OwnedTable,
    ty: QualifiedName,
    docs: Snapshot,
    size: usize,
}

impl Table {
    fn read<S: Read + Seek>(mut from: Reader<S>, size: usize) -> Table {
        let contents = from.contents();
        let ty = contents.type_name.clone();
        let docs = Snapshot::new(Arc::new(contents.lookup.clone()));
        let x = OwnedTable::from_file(&mut from, None, &docs)
            .expect("a table")
            .0;
        Table { x, ty, docs, size }
    }

    fn write(&self, to: impl Write) {
        write(to, OwnedView::new(&self.x), &self.ty, &self.docs).expect("a table's file");
    }
}

fn ms(since: Instant) -> f64 {
    since.elapsed().as_secs_f64() * 1e3
}

fn median(mut x: Vec<f64>) -> f64 {
    x.sort_by(f64::total_cmp);
    x[x.len() / 2]
}

/// The way that a table takes, the byte that names its message.
///
/// - `p`, pipe: the whole file in memory, then through the pipe.
/// - `c`, stream: the file through the pipe while the writer makes it.
/// - `f`, file: a file on the disk, which the system holds in its cache.
/// - `k`, kept file: as `f`, flushed to the drive as R8 writes every file
///   (`write_file()`), the result of a step that a workflow keeps.
/// - `m`, mapped file: a file on the disk that both processes map.
/// - `s`, mapped memory: memory without a file that both processes map.
/// - `i`, in place: as `s`, where the reader adds up the mapped bytes as doubles
///   in place of a read, the least that a reader of the memory itself could do.
fn way(name: &str) -> u8 {
    match name {
        "pipe" => b'p',
        "stream" => b'c',
        "file" => b'f',
        "kept-file" => b'k',
        "mapped-file" => b'm',
        "mapped-memory" => b's',
        "in-place" => b'i',
        _ => panic!("{name}: no way"),
    }
}

/// Sends `t` under the byte `op`, whose upper case asks for the table back, and
/// gives the milliseconds of its write.
fn send(link: &mut Link, op: u8, t: &Table, name: &str) -> f64 {
    let start = Instant::now();
    match op.to_ascii_lowercase() {
        b'p' => {
            let mut bytes = Vec::with_capacity(t.size);
            t.write(&mut bytes);
            let written = ms(start);
            link.send(op, &bytes).unwrap();
            return written;
        }
        b'c' => {
            link.stream(op, t.size, |to| t.write(to));
            return ms(start);
        }
        b'f' => t.write(File::create_new(name).expect("a new file")),
        b'k' => {
            let view = OwnedView::new(&t.x);
            write_file(Path::new(name), view, &t.ty, &t.docs, true).expect("a file");
        }
        _ => t.write(Cursor::new(&mut Mapped::open(name, t.size, true)[..])),
    }
    let written = ms(start);
    link.send(op, format!("{name} {}", t.size).as_bytes())
        .unwrap();
    written
}

/// The table of a message, `None` where its reader adds it up in place, and the
/// milliseconds of its read. A file or a memory that carried it is removed.
fn take(op: u8, body: &[u8]) -> (Option<Table>, f64) {
    let start = Instant::now();
    if op == b'p' || op == b'c' {
        let from = Reader::open(Cursor::new(body)).expect("a file");
        return (Some(Table::read(from, body.len())), ms(start));
    }
    let (name, size) = std::str::from_utf8(body).unwrap().split_once(' ').unwrap();
    let size = size.parse().unwrap();
    let table = match op {
        b'f' | b'k' => Some(Table::read(
            open_file(Path::new(name)).expect("a file"),
            size,
        )),
        b'i' => {
            let bytes = Mapped::open(name, size, false);
            let (cells, _) = bytes.as_chunks::<8>();
            std::hint::black_box(cells.iter().map(|b| f64::from_ne_bytes(*b)).sum::<f64>());
            None
        }
        _ => {
            let bytes = Mapped::open(name, size, false);
            Some(Table::read(
                Reader::open(Cursor::new(&bytes[..])).expect("a file"),
                size,
            ))
        }
    };
    let read = ms(start);
    Mapped::remove(name);
    (table, read)
}

/// The place of the next table: a new file, or a new memory.
fn place(op: u8, k: usize) -> String {
    let id = std::process::id();
    match op {
        b's' | b'i' => format!("/r8-{id}-{k}"),
        _ => std::env::temp_dir()
            .join(format!("r8-{id}-{k}.r8d"))
            .to_str()
            .unwrap()
            .into(),
    }
}

/// Answers until the caller closes the connection. An upper-case byte asks for
/// the table back, the same way.
fn worker() {
    // SAFETY: the descriptors that the caller gave this process, used here alone.
    let (from, to) = unsafe { (File::from_raw_fd(0), File::from_raw_fd(1)) };
    let mut link = Link {
        from: Box::new(from),
        to: Box::new(to),
    };
    link.send(b'h', b"").unwrap();
    let mut k = 0;
    while let Some((op, body)) = link.receive().unwrap() {
        if op == b'e' {
            link.send(b'e', b"").unwrap();
            continue;
        }
        let (table, read) = take(op.to_ascii_lowercase(), &body);
        let mut wrote = 0.0;
        if op.is_ascii_uppercase() {
            k += 1;
            let op = op.to_ascii_lowercase();
            wrote = send(&mut link, op, &table.expect("a table"), &place(op, k));
        }
        let facts: Vec<u8> = [read, wrote, peak()]
            .iter()
            .flat_map(|x| x.to_ne_bytes())
            .collect();
        link.send(b'a', &facts).unwrap();
    }
}

/// Starts a worker over pipes or a pair of sockets, and waits for its greeting.
fn start(program: &[String], sockets: bool) -> (Child, Link) {
    let mut command = Command::new(&program[0]);
    command.args(&program[1..]);
    let (child, mut link) = if sockets {
        let (ours, theirs) = UnixStream::pair().unwrap();
        let (input, output) = (
            OwnedFd::from(theirs.try_clone().unwrap()),
            OwnedFd::from(theirs),
        );
        let child = command
            .stdin(Stdio::from(input))
            .stdout(Stdio::from(output))
            .spawn()
            .unwrap();
        (
            child,
            Link {
                from: Box::new(ours.try_clone().unwrap()),
                to: Box::new(ours),
            },
        )
    } else {
        let mut child = command
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let (to, from) = (child.stdin.take().unwrap(), child.stdout.take().unwrap());
        (
            child,
            Link {
                from: Box::new(from),
                to: Box::new(to),
            },
        )
    };
    assert_eq!(link.receive().unwrap().expect("a greeting").0, b'h');
    (child, link)
}

fn end((mut child, link): (Child, Link)) {
    drop(link);
    assert!(child.wait().unwrap().success());
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let [what, label, times, rest @ ..] = &args[..] else {
        return worker();
    };
    let times: usize = times.parse().unwrap();
    let say = |measure: &str, x: Vec<f64>| println!("{label}\t{measure}\t{:.4}", median(x));
    match what.as_str() {
        "start" => {
            let once = |_| {
                let from = Instant::now();
                let started = start(rest, false);
                let took = ms(from);
                end(started);
                took
            };
            say("start_ms", (0..times).map(once).collect());
        }
        "empty" => {
            let (child, mut link) = start(&rest[1..], rest[0] == "socket");
            let mut once = |_| {
                let from = Instant::now();
                link.send(b'e', b"").unwrap();
                assert_eq!(link.receive().unwrap().expect("an answer").0, b'e');
                ms(from) * 1e3
            };
            (0..100).for_each(|k| assert!(once(k) > 0.0));
            let mut took: Vec<f64> = (0..times).map(once).collect();
            took.sort_by(f64::total_cmp);
            println!("{label}\tcall_p95_us\t{:.4}", took[times * 95 / 100]);
            say("call_us", took);
            end((child, link));
        }
        "table" => {
            let [name, back, file, program @ ..] = rest else {
                panic!("no table");
            };
            let (op, back) = (way(name), back == "back");
            let size = std::fs::metadata(file).unwrap().len() as usize;
            let t = Table::read(open_file(Path::new(file)).expect("a file"), size);
            let held = peak();
            let (child, mut link) = start(program, false);
            let asked = if back { op.to_ascii_uppercase() } else { op };
            let mut rounds: [Vec<f64>; 6] = Default::default();
            // The first round is a warm-up.
            for k in 0..=times {
                let from = Instant::now();
                let wrote = send(&mut link, asked, &t, &place(op, k));
                let (mut whole, mut read) = (0.0, 0.0);
                if back {
                    let (op, body) = link.receive().unwrap().expect("a table");
                    let (got, took) = take(op, &body);
                    (whole, read) = (ms(from), took);
                    assert_eq!(got.expect("a table").size, size);
                }
                let (_, facts) = link.receive().unwrap().expect("the facts");
                if !back {
                    whole = ms(from);
                }
                let (facts, _) = facts.as_chunks::<8>();
                let [took, gave, held] = [0, 1, 2].map(|i| f64::from_ne_bytes(facts[i]));
                if k > 0 {
                    for (all, x) in rounds
                        .iter_mut()
                        .zip([whole, wrote, took, gave, read, held])
                    {
                        all.push(x);
                    }
                }
            }
            let names = [
                "whole_ms",
                "write_ms",
                "worker_read_ms",
                "worker_write_ms",
                "read_ms",
            ];
            let worker_peak = rounds[5].pop().unwrap();
            for (name, x) in names.iter().zip(rounds) {
                say(name, x);
            }
            say("caller_held_mb", vec![held]);
            say("caller_peak_mb", vec![peak()]);
            say("worker_peak_mb", vec![worker_peak]);
            end((child, link));
        }
        _ => panic!("{what}: no measurement"),
    }
}
