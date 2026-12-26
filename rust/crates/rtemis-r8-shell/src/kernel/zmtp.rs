//! The sockets of the kernel: ZMTP 3.0, the wire of ZeroMQ, over TCP, with its mechanism
//! NULL, which neither encrypts nor asks who connects.
//!
//! Each connection has a thread that reads, and the thread that has a message writes it.
//! A peer that breaks the protocol or a limit loses its connection, and no other notices.
//! The limits hold for what a peer sends, before a signature is checked, since any program
//! of the computer can connect. What r8 sends has no limit of size or number: a table of
//! any length arrives whole.

use std::io::{self, BufReader, ErrorKind, Read, Write};
use std::net::{Shutdown, SocketAddr, TcpListener, TcpStream};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};
use std::thread;
use std::time::{Duration, Instant};

/// The bytes of a message at most, over all its frames. Tornado, the server under
/// JupyterLab, takes at most 10 MiB from a browser unless its settings say otherwise.
const MOST_BYTES: u64 = 16 << 20;
/// The frames of a message at most. A request of Jupyter has six, its addresses, and its
/// buffers, of which a request to run statements has none.
const MOST_FRAMES: usize = 32;
/// The open connections of a socket at most.
const MOST_PEERS: usize = 64;
/// How long a peer takes for its greeting and its READY at most.
const GREETING_TIME: Duration = Duration::from_secs(10);
/// How long a write waits for a peer that takes no byte.
const WRITE_TIME: Duration = Duration::from_secs(10);

/// The flags of a frame.
const MORE: u8 = 1;
const LONG: u8 = 2;
const COMMAND: u8 = 4;

/// A message: its frames.
pub type Frames = Vec<Vec<u8>>;

/// What a socket does with the peers that connect to it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind {
    /// Takes requests, each of which is answered over its connection.
    Router,
    /// Gives each peer the messages that it subscribed to.
    Publisher,
    /// Sends each message back, by which a front end sees that the kernel lives.
    Echo,
}

impl Kind {
    /// The name of the socket's type, and those of the peers that it serves.
    fn types(self) -> (&'static [u8], [&'static [u8]; 2]) {
        match self {
            Kind::Router => (b"ROUTER", [b"DEALER", b"REQ"]),
            Kind::Publisher => (b"PUB", [b"SUB", b"XSUB"]),
            Kind::Echo => (b"REP", [b"REQ", b"DEALER"]),
        }
    }
}

/// A connection to a front end.
#[derive(Debug)]
pub struct Peer {
    stream: Mutex<TcpStream>,
    /// The starts of the messages that a subscriber asks for.
    topics: Mutex<Frames>,
}

impl Peer {
    /// Writes `frames` as one message. A peer that takes no byte for [`WRITE_TIME`] loses
    /// its connection.
    pub fn send(&self, frames: &[Vec<u8>]) {
        self.write(&encoded(frames));
    }

    fn write(&self, bytes: &[u8]) {
        let mut stream = locked(&self.stream);
        if stream.write_all(bytes).is_err() {
            // Part of a message can be written, after which the peer reads no other.
            let _ = stream.shutdown(Shutdown::Both);
        }
    }

    fn subscribes(&self, frames: &[Vec<u8>]) -> bool {
        let start = frames.first().map(Vec::as_slice).unwrap_or_default();
        locked(&self.topics).iter().any(|t| start.starts_with(t))
    }
}

/// A socket that listens, and its open connections.
#[derive(Debug)]
pub struct Socket {
    #[cfg(test)]
    address: SocketAddr,
    peers: Peers,
}

type Peers = Arc<Mutex<Vec<Arc<Peer>>>>;

impl Socket {
    /// `(address, kind, take) -> socket`: listens at `address` alone, and gives `take` each
    /// message of a [`Kind::Router`] with its peer, on the thread of the connection.
    pub fn listen(
        address: SocketAddr,
        kind: Kind,
        take: impl Fn(&Arc<Peer>, Frames) + Send + Sync + 'static,
    ) -> io::Result<Socket> {
        let listener = TcpListener::bind(address)?;
        let socket = Socket {
            #[cfg(test)]
            address: listener.local_addr()?,
            peers: Peers::default(),
        };
        let (peers, take) = (Arc::clone(&socket.peers), Arc::new(take));
        thread::Builder::new().spawn(move || {
            loop {
                let Ok((stream, _)) = listener.accept() else {
                    // The program has no file left for a connection, or the peer has gone.
                    thread::sleep(Duration::from_millis(100));
                    continue;
                };
                let (peers, take) = (Arc::clone(&peers), Arc::clone(&take));
                let Some(open) = Open::new(stream, peers) else {
                    continue;
                };
                // A thread that does not start drops the connection with its closure.
                let _ = thread::Builder::new().spawn(move || open.serve(kind, &*take));
            }
        })?;
        Ok(socket)
    }

    /// The address at which the socket listens, for a test that takes any free port.
    #[cfg(test)]
    pub fn address(&self) -> SocketAddr {
        self.address
    }

    /// Writes `frames` to each peer that subscribed to its first frame, one after another.
    pub fn publish(&self, frames: &[Vec<u8>]) {
        let bytes = encoded(frames);
        // The list is free during the writes, which can wait for a peer.
        let peers = locked(&self.peers).clone();
        for peer in peers.iter().filter(|p| p.subscribes(frames)) {
            peer.write(&bytes);
        }
    }
}

/// An open connection, whose drop closes it and takes it from its socket.
struct Open {
    peer: Arc<Peer>,
    peers: Peers,
}

impl Drop for Open {
    fn drop(&mut self) {
        // The thread that reads shares the stream, and no writer is waited for.
        if let Ok(stream) = self.peer.stream.try_lock() {
            let _ = stream.shutdown(Shutdown::Both);
        }
        locked(&self.peers).retain(|p| !Arc::ptr_eq(p, &self.peer));
    }
}

impl Open {
    /// `None` for a connection above [`MOST_PEERS`], which closes.
    fn new(stream: TcpStream, peers: Peers) -> Option<Open> {
        stream.set_nodelay(true).ok()?;
        stream.set_write_timeout(Some(WRITE_TIME)).ok()?;
        let peer = Arc::new(Peer {
            stream: Mutex::new(stream),
            topics: Mutex::default(),
        });
        let mut open = locked(&peers);
        if open.len() >= MOST_PEERS {
            return None;
        }
        open.push(Arc::clone(&peer));
        drop(open);
        Some(Open { peer, peers })
    }

    /// Reads the connection to its end, or to the first break of the protocol.
    fn serve(&self, kind: Kind, take: &dyn Fn(&Arc<Peer>, Frames)) {
        let Ok(stream) = locked(&self.peer.stream).try_clone() else {
            return;
        };
        let mut from = BufReader::new(Timed {
            stream,
            end: Some(Instant::now() + GREETING_TIME),
        });
        if self.greet(&mut from, kind).is_err() {
            return;
        }
        from.get_mut().end = None;
        while let Ok(frames) = self.message(&mut from) {
            match kind {
                Kind::Router => take(&self.peer, frames),
                Kind::Echo => self.peer.send(&frames),
                Kind::Publisher => {
                    // The first byte tells a new topic, 1, from one that ends, 0.
                    let mut topics = locked(&self.peer.topics);
                    match frames[0].split_first() {
                        Some((1, topic)) if topics.len() < MOST_FRAMES => {
                            topics.push(topic.to_vec());
                        }
                        Some((0, topic)) => {
                            let at = topics.iter().position(|t| t == topic);
                            at.map(|at| topics.swap_remove(at));
                        }
                        _ => return,
                    }
                }
            }
        }
    }

    /// Writes the greeting and the READY of a socket of `kind`, and reads the peer's.
    fn greet(&self, from: &mut impl Read, kind: Kind) -> io::Result<()> {
        let (name, served) = kind.types();
        let mut greeting = [0; 64];
        // The signature, the version 3.0, and the mechanism. The version makes a later peer
        // keep to the commands of 3.0.
        (greeting[0], greeting[9], greeting[10]) = (0xff, 0x7f, 3);
        greeting[12..16].copy_from_slice(b"NULL");
        self.peer.write(&greeting);
        let mut theirs = [0; 64];
        // The first ten bytes tell a peer of ZMTP from any other program.
        from.read_exact(&mut theirs[..10])?;
        if (theirs[0], theirs[9] & 1) != (0xff, 1) {
            return Err(broken());
        }
        from.read_exact(&mut theirs[10..])?;
        if theirs[10] < 3 || theirs[12..32] != greeting[12..32] {
            // A version below 3, or another mechanism.
            return Err(broken());
        }
        let ready = [
            &b"\x05READY\x0bSocket-Type"[..],
            &[0, 0, 0, name.len() as u8],
            name,
        ];
        self.peer.write(&frame(COMMAND, &ready.concat()));
        let (flags, body) = read_frame(from, &mut 4096)?;
        let theirs = body.strip_prefix(b"\x05READY").and_then(socket_type);
        match theirs {
            Some(theirs) if flags == COMMAND && served.contains(&theirs) => Ok(()),
            _ => Err(broken()),
        }
    }

    /// The next message. A command among the messages is answered where it is a PING, and
    /// skipped otherwise.
    fn message(&self, from: &mut impl Read) -> io::Result<Frames> {
        let mut frames = Frames::new();
        let mut left = MOST_BYTES;
        loop {
            let (flags, body) = read_frame(from, &mut left)?;
            if flags & COMMAND != 0 {
                // The command holds a time of two bytes, and then what the answer repeats.
                if let Some(context) = body.strip_prefix(b"\x04PING").and_then(|b| b.get(2..)) {
                    let pong = [b"\x04PONG", context].concat();
                    self.peer.write(&frame(COMMAND, &pong));
                }
                left = MOST_BYTES - frames.iter().map(|f| f.len() as u64).sum::<u64>();
                continue;
            }
            frames.push(body);
            if flags & MORE == 0 {
                return Ok(frames);
            }
            if frames.len() == MOST_FRAMES {
                return Err(broken());
            }
        }
    }
}

/// A stream that reads until the time `end`, where it has one, however slowly its bytes
/// arrive.
struct Timed {
    stream: TcpStream,
    end: Option<Instant>,
}

impl Read for Timed {
    fn read(&mut self, into: &mut [u8]) -> io::Result<usize> {
        let left = self
            .end
            .map(|e| e.saturating_duration_since(Instant::now()));
        if left.is_some_and(|l| l.is_zero()) {
            return Err(ErrorKind::TimedOut.into());
        }
        self.stream.set_read_timeout(left)?;
        self.stream.read(into)
    }
}

/// `(from, left) -> (flags, body)`: the next frame, of `left` bytes at most, which it takes
/// from `left`. The memory grows with the bytes that arrive, whatever length the peer
/// states.
fn read_frame(from: &mut impl Read, left: &mut u64) -> io::Result<(u8, Vec<u8>)> {
    let mut flags = [0];
    from.read_exact(&mut flags)?;
    let [flags] = flags;
    if flags & !(MORE | LONG | COMMAND) != 0 || flags & (MORE | COMMAND) == MORE | COMMAND {
        return Err(broken());
    }
    let mut length = [0; 8];
    let start = if flags & LONG != 0 { 0 } else { 7 };
    from.read_exact(&mut length[start..])?;
    let length = u64::from_be_bytes(length);
    *left = left.checked_sub(length).ok_or_else(broken)?;
    let mut body = Vec::new();
    from.take(length).read_to_end(&mut body)?;
    match body.len() as u64 == length {
        true => Ok((flags & !LONG, body)),
        false => Err(ErrorKind::UnexpectedEof.into()),
    }
}

/// The value of `Socket-Type` among the properties of a READY: each has the length of its
/// name in one byte, its name, the length of its value in four, and its value.
fn socket_type(mut properties: &[u8]) -> Option<&[u8]> {
    loop {
        let (length, rest) = properties.split_first()?;
        let (name, rest) = rest.split_at_checked(usize::from(*length))?;
        let (length, rest) = rest.split_first_chunk::<4>()?;
        let (value, rest) = rest.split_at_checked(u32::from_be_bytes(*length) as usize)?;
        if name.eq_ignore_ascii_case(b"Socket-Type") {
            return Some(value);
        }
        properties = rest;
    }
}

fn encoded(frames: &[Vec<u8>]) -> Vec<u8> {
    let last = frames.len().saturating_sub(1);
    let flags = |i| if i < last { MORE } else { 0 };
    let frames = frames.iter().enumerate();
    frames.flat_map(|(i, f)| frame(flags(i), f)).collect()
}

fn frame(flags: u8, body: &[u8]) -> Vec<u8> {
    let mut frame = Vec::with_capacity(body.len() + 9);
    match u8::try_from(body.len()) {
        Ok(length) => frame.extend([flags, length]),
        Err(_) => {
            frame.push(flags | LONG);
            frame.extend((body.len() as u64).to_be_bytes());
        }
    }
    frame.extend(body);
    frame
}

/// The error of a peer that breaks the protocol, which loses its connection.
fn broken() -> io::Error {
    ErrorKind::InvalidData.into()
}

pub fn locked<T>(of: &Mutex<T>) -> MutexGuard<'_, T> {
    of.lock().unwrap_or_else(PoisonError::into_inner)
}

#[cfg(test)]
mod tests;
