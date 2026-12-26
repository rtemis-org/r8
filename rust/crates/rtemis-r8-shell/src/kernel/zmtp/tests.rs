use std::sync::mpsc::{Receiver, channel};

use super::*;

/// A socket at a free port, and the messages that it takes.
fn socket(kind: Kind) -> (Socket, Receiver<Frames>) {
    let (sender, taken) = channel();
    let sender = Mutex::new(sender);
    let at = "127.0.0.1:0".parse().expect("an address");
    let socket = Socket::listen(at, kind, move |peer, frames| {
        peer.send(&[b"answer".to_vec(), frames[0].clone()]);
        let _ = locked(&sender).send(frames);
    });
    (socket.expect("a socket"), taken)
}

fn connected(socket: &Socket) -> TcpStream {
    let stream = TcpStream::connect(socket.address()).expect("a connection");
    let limit = Some(Duration::from_secs(20));
    stream.set_read_timeout(limit).expect("a time limit");
    stream
}

/// The greeting and the READY of a socket of the type `name`, as libzmq writes them for the
/// version 3.1.
fn hello(name: &[u8]) -> Vec<u8> {
    let mut greeting = vec![0; 64];
    (greeting[0], greeting[8], greeting[9]) = (0xff, 1, 0x7f);
    (greeting[10], greeting[11]) = (3, 1);
    greeting[12..16].copy_from_slice(b"NULL");
    let ready = [
        &b"\x05READY\x0bSocket-Type"[..],
        &(name.len() as u32).to_be_bytes(),
        name,
        b"\x08Identity\0\0\0\x02me",
    ];
    greeting.extend(frame(COMMAND, &ready.concat()));
    greeting
}

/// A peer of the type `name`, after the greeting of the socket.
fn peer(socket: &Socket, name: &[u8]) -> TcpStream {
    let mut stream = connected(socket);
    stream.write_all(&hello(name)).expect("a write");
    let mut greeting = [0; 64];
    stream.read_exact(&mut greeting).expect("a greeting");
    assert_eq!(&greeting[..16], b"\xff\0\0\0\0\0\0\0\0\x7f\x03\0NULL");
    let (flags, ready) = read_frame(&mut stream, &mut 4096).expect("a READY");
    assert_eq!((flags, &ready[..6]), (COMMAND, &b"\x05READY"[..]));
    stream
}

fn message(stream: &mut TcpStream) -> Frames {
    let mut frames = Frames::new();
    let mut left = u64::MAX;
    loop {
        let (flags, body) = read_frame(stream, &mut left).expect("a frame");
        frames.push(body);
        if flags & MORE == 0 {
            return frames;
        }
    }
}

/// Whether the socket has closed the connection, whatever it wrote before.
fn is_closed(mut stream: TcpStream) -> bool {
    match stream.read_to_end(&mut Vec::new()) {
        Ok(_) => true,
        Err(e) => e.kind() == ErrorKind::ConnectionReset,
    }
}

/// A request arrives whole, and the socket answers its own peer alone.
#[test]
fn a_request_is_answered_over_its_connection() {
    let (socket, taken) = socket(Kind::Router);
    let (mut one, mut two) = (peer(&socket, b"DEALER"), peer(&socket, b"DEALER"));
    for (stream, name) in [(&mut one, "one"), (&mut two, "two")] {
        let frames = [
            name.into(),
            Vec::new(),
            vec![7; 255],
            vec![8; 256],
            vec![9; 1 << 20],
        ];
        // The bytes arrive in parts of a size that no frame ends at.
        for part in encoded(&frames).chunks(100_003) {
            stream.write_all(part).expect("a write");
        }
        assert_eq!(taken.recv().expect("a message"), frames);
        assert_eq!(message(stream), [b"answer".to_vec(), name.into()]);
    }
}

#[test]
fn a_heartbeat_comes_back_and_a_ping_is_answered() {
    let (socket, _taken) = socket(Kind::Echo);
    let mut stream = peer(&socket, b"REQ");
    stream
        .write_all(&frame(COMMAND, b"\x04PING\0\x0actx"))
        .expect("a write");
    let pong = read_frame(&mut stream, &mut 100).expect("a PONG");
    assert_eq!(pong, (COMMAND, b"\x04PONGctx".to_vec()));
    let beat = [Vec::new(), b"ping".to_vec()];
    stream.write_all(&encoded(&beat)).expect("a write");
    assert_eq!(message(&mut stream), beat);
}

/// Every message arrives in its order, however large, once the peer subscribed, and none
/// after it ended that.
#[test]
fn a_subscriber_gets_every_message() {
    let (socket, _taken) = socket(Kind::Publisher);
    let mut stream = peer(&socket, b"SUB");
    let subscribed = |is: bool| {
        while locked(&socket.peers)[0].subscribes(&[b"stream".to_vec()]) != is {
            thread::sleep(Duration::from_millis(1));
        }
    };
    stream.write_all(&frame(0, b"\x01")).expect("a write");
    subscribed(true);
    let sent: Vec<Frames> = (0..300)
        .map(|i| vec![b"stream".to_vec(), vec![i as u8; i * 1_000]])
        .collect();
    thread::scope(|scope| {
        scope.spawn(|| sent.iter().for_each(|m| socket.publish(m)));
        for expected in &sent {
            assert!(message(&mut stream) == *expected);
        }
    });
    stream.write_all(&frame(0, b"\0")).expect("a write");
    subscribed(false);
    stream.write_all(&frame(0, b"\x01other")).expect("a write");
    socket.publish(&[b"stream".to_vec()]);
    while !locked(&socket.peers)[0].subscribes(&[b"other".to_vec()]) {
        thread::sleep(Duration::from_millis(1));
    }
    socket.publish(&[b"other".to_vec()]);
    assert_eq!(message(&mut stream), [b"other".to_vec()]);
}

/// The limits of a message that arrives hold for none that r8 sends.
#[test]
fn an_output_above_the_limits_arrives_whole() {
    let (socket, _taken) = socket(Kind::Publisher);
    let mut stream = peer(&socket, b"SUB");
    stream.write_all(&frame(0, b"\x01")).expect("a write");
    while !locked(&socket.peers)[0].subscribes(&[Vec::new()]) {
        thread::sleep(Duration::from_millis(1));
    }
    let mut output = vec![Vec::new(); MOST_FRAMES + 1];
    output.push(vec![7; MOST_BYTES as usize * 2 + 1]);
    thread::scope(|scope| {
        scope.spawn(|| socket.publish(&output));
        assert!(message(&mut stream) == output);
    });
}

/// A peer that breaks the protocol or a limit loses its connection, and the socket serves
/// the next one.
#[test]
fn a_broken_peer_ends_its_own_connection_alone() {
    let (socket, taken) = socket(Kind::Router);
    let mut good = peer(&socket, b"DEALER");
    let long = |length: u64| [&[LONG][..], &length.to_be_bytes(), b"few"].concat();
    let many = encoded(&vec![Vec::new(); MOST_FRAMES + 1]);
    let over = [
        frame(MORE, &vec![0; (MOST_BYTES / 2) as usize]),
        long(MOST_BYTES / 2 + 1),
    ];
    for (what, bytes) in [
        ("a length of 2^63", long(1 << 63)),
        ("the largest length", long(u64::MAX)),
        ("a frame above the limit", long(MOST_BYTES + 1)),
        ("a message above the limit", over.concat()),
        ("too many frames", many),
        ("flags that do not exist", vec![0xf0, 0]),
        ("a command that goes on", vec![MORE | COMMAND, 0]),
    ] {
        let mut stream = peer(&socket, b"DEALER");
        // The socket can close the connection before it has read every byte.
        let _ = stream.write_all(&bytes);
        assert!(is_closed(stream), "{what}");
    }
    let mut greeting = hello(b"DEALER");
    greeting[12..17].copy_from_slice(b"PLAIN");
    let mut cut = hello(b"DEALER");
    cut.truncate(70);
    let page = b"GET / HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n".to_vec();
    for (what, bytes) in [
        ("a browser", page),
        ("another mechanism", greeting),
        ("a type that is not served", hello(b"SUB")),
        ("a greeting cut short", cut),
        ("no byte", Vec::new()),
    ] {
        let mut stream = connected(&socket);
        let _ = stream.write_all(&bytes);
        stream.shutdown(Shutdown::Write).expect("an end");
        assert!(is_closed(stream), "{what}");
    }
    // A frame cut short, whose rest never comes.
    let mut cut = peer(&socket, b"DEALER");
    cut.write_all(&[0, 200, 1, 2, 3]).expect("a write");
    drop(cut);
    good.write_all(&frame(0, b"still here")).expect("a write");
    assert_eq!(taken.recv().expect("a message"), [b"still here"]);
    assert!(taken.try_recv().is_err());
}

#[test]
fn the_connections_have_a_limit_and_a_closed_one_leaves_its_place() {
    let (socket, _taken) = socket(Kind::Router);
    let mut open: Vec<_> = (0..MOST_PEERS).map(|_| peer(&socket, b"DEALER")).collect();
    assert!(is_closed(connected(&socket)));
    open.pop();
    while locked(&socket.peers).len() == MOST_PEERS {
        thread::sleep(Duration::from_millis(1));
    }
    peer(&socket, b"DEALER");
}

/// A stream that has a time to end is read until then, however slowly its bytes arrive.
#[test]
fn a_slow_greeting_ends() {
    let listener = TcpListener::bind("127.0.0.1:0").expect("a listener");
    let mut slow = TcpStream::connect(listener.local_addr().unwrap()).expect("a connection");
    let (stream, _) = listener.accept().expect("a connection");
    let writes = thread::spawn(move || {
        while slow.write_all(&[0]).is_ok() {
            thread::sleep(Duration::from_millis(10));
        }
    });
    let from = Instant::now();
    let mut timed = Timed {
        stream,
        end: Some(from + Duration::from_millis(200)),
    };
    let read = timed.read_exact(&mut [0; 10_000]);
    assert!(read.is_err());
    assert!(from.elapsed() < Duration::from_secs(5));
    drop(timed);
    writes.join().expect("the writer ends");
}
