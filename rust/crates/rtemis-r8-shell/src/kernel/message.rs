//! The messages of Jupyter's protocol, version 5.3, as the frames of a socket, and their
//! signatures.

use std::hash::{BuildHasher, Hasher, RandomState};
use std::sync::atomic::{AtomicU64, Ordering::Relaxed};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use hmac::{Hmac, KeyInit, Mac};
use serde_json::{Value as Json, json};
use sha2::Sha256;

/// The version of the protocol that the kernel speaks.
pub const PROTOCOL: &str = "5.3";
/// The frame between the addresses of a message and its signature.
const MARK: &[u8] = b"<IDS|MSG>";

/// The key of the signatures, which is in no print of it.
#[derive(Clone)]
pub struct Key(Hmac<Sha256>);

impl std::fmt::Debug for Key {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        f.write_str("Key")
    }
}

impl Key {
    /// The key of the bytes `key`; `None` for an empty one, which protects nothing.
    pub fn new(key: &[u8]) -> Option<Key> {
        let key = Some(key).filter(|k| !k.is_empty())?;
        Hmac::new_from_slice(key).ok().map(Key)
    }

    fn over(&self, parts: &[Vec<u8>]) -> Hmac<Sha256> {
        let mut mac = self.0.clone();
        parts.iter().for_each(|p| mac.update(p));
        mac
    }

    /// The signature of `parts` in hexadecimal digits.
    pub fn sign(&self, parts: &[Vec<u8>]) -> Vec<u8> {
        let signature = self.over(parts).finalize().into_bytes();
        let digits = signature.iter().flat_map(|b| [b >> 4, b & 15]);
        digits.map(|d| b"0123456789abcdef"[d as usize]).collect()
    }

    /// Whether `signature` is that of `parts`, in a time that does not depend on where the
    /// two differ.
    fn verifies(&self, signature: &[u8], parts: &[Vec<u8>]) -> bool {
        let digit = |d: &u8| (*d as char).to_digit(16).map(|d| d as u8);
        let digits: Option<Vec<u8>> = signature.iter().map(digit).collect();
        let Some(digits) = digits.filter(|d| d.len() % 2 == 0) else {
            return false;
        };
        let bytes: Vec<u8> = digits.chunks(2).map(|d| d[0] << 4 | d[1]).collect();
        self.over(parts).verify_slice(&bytes).is_ok()
    }
}

/// A message that a front end sent, whose signature is right.
#[derive(Debug, Clone)]
pub struct Request {
    /// The addresses that lead the answer back.
    pub route: Vec<Vec<u8>>,
    pub kind: String,
    pub content: Json,
    /// What a front end adds to a request, such as the cell of a notebook.
    pub metadata: Json,
    /// The header, which each message that this one causes repeats.
    pub header: Json,
}

/// Why the frames of a message are refused.
#[derive(Debug, PartialEq, Eq)]
pub enum Refusal {
    /// There are too few frames, or no mark among them.
    Frames,
    Signature,
    /// The signature is right, and the header or the content is no JSON object.
    Content,
}

impl Request {
    /// `(frames, key) -> request`: verifies the signature over the bytes of the message,
    /// and reads its JSON after that alone.
    pub fn read(mut frames: Vec<Vec<u8>>, key: &Key) -> Result<Request, Refusal> {
        let mark = frames.iter().position(|f| f == MARK);
        let mut parts = frames.split_off(mark.ok_or(Refusal::Frames)?);
        // The mark, the signature, the header, the parent's header, the metadata, and the
        // content; the buffers after them are neither signed nor used.
        if parts.len() < 6 {
            return Err(Refusal::Frames);
        }
        parts.truncate(6);
        let signed = parts.split_off(2);
        if !key.verifies(&parts[1], &signed) {
            return Err(Refusal::Signature);
        }
        let object = |i: usize| -> Result<Json, Refusal> {
            let read: Option<Json> = serde_json::from_slice(&signed[i]).ok();
            read.filter(Json::is_object).ok_or(Refusal::Content)
        };
        let header = object(0)?;
        Ok(Request {
            route: frames,
            kind: header["msg_type"]
                .as_str()
                .ok_or(Refusal::Content)?
                .to_string(),
            content: object(3)?,
            metadata: serde_json::from_slice(&signed[2]).unwrap_or_default(),
            header,
        })
    }
}

/// Writes the messages of one kernel, each with an ID of its own.
#[derive(Debug)]
pub struct Writer {
    key: Key,
    session: String,
    written: AtomicU64,
}

impl Writer {
    pub fn new(key: Key) -> Writer {
        Writer {
            key,
            session: random_id(),
            written: AtomicU64::new(0),
        }
    }

    /// `(route, kind, content, parent) -> frames`: the message `kind`, which the message
    /// with the header `parent` caused; `None` for one that no message caused.
    pub fn frames(
        &self,
        route: &[Vec<u8>],
        kind: &str,
        content: &Json,
        parent: Option<&Json>,
    ) -> Vec<Vec<u8>> {
        let number = self.written.fetch_add(1, Relaxed);
        let since = SystemTime::now().duration_since(UNIX_EPOCH);
        let header = json!({
            "msg_id": format!("{}_{number}", self.session),
            "session": self.session,
            "username": "r8",
            "date": utc(since.unwrap_or_default()),
            "msg_type": kind,
            "version": PROTOCOL,
        });
        let none = json!({});
        let parts = [&header, parent.unwrap_or(&none), &none, content];
        let parts = parts.map(|p| p.to_string().into_bytes());
        let mut frames = route.to_vec();
        frames.extend([MARK.to_vec(), self.key.sign(&parts)]);
        frames.extend(parts);
        frames
    }
}

/// An ID that tells kernels apart, and keeps no secret.
pub fn random_id() -> String {
    // The standard library seeds each state at random.
    let part = || RandomState::new().build_hasher().finish();
    format!("{:016x}{:016x}", part(), part())
}

/// The time `since` 1970 in UTC, as ISO 8601 writes it: `2026-12-25T23:31:07.250000Z`.
fn utc(since: Duration) -> String {
    let seconds = since.as_secs();
    let (days, second) = (seconds / 86_400, seconds % 86_400);
    // The Gregorian calendar repeats after 146,097 days. A year counts from March, so that
    // a leap day is its last.
    let days = days + 719_468;
    let (era, day) = (days / 146_097, days % 146_097);
    let year = (day - day / 1_460 + day / 36_524 - day / 146_096) / 365;
    let day = day - (365 * year + year / 4 - year / 100);
    let month = (5 * day + 2) / 153;
    let date = day - (153 * month + 2) / 5 + 1;
    let (month, next) = if month < 10 {
        (month + 3, 0)
    } else {
        (month - 9, 1)
    };
    format!(
        "{:04}-{month:02}-{date:02}T{:02}:{:02}:{:02}.{:06}Z",
        era * 400 + year + next,
        second / 3_600,
        second / 60 % 60,
        second % 60,
        since.subsec_micros()
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    fn key() -> Key {
        Key::new(b"a-key").expect("a key")
    }

    #[test]
    fn a_message_is_read_as_it_was_written() {
        let writer = Writer::new(key());
        let parent = json!({"msg_id": "p"});
        let route = [b"front".to_vec()];
        let content = json!({"code": "a = \"é\""});
        let frames = writer.frames(&route, "execute_request", &content, Some(&parent));
        let read = Request::read(frames.clone(), &key()).expect("a request");
        assert_eq!(
            (&read.route[..], &*read.kind),
            (&route[..], "execute_request")
        );
        assert_eq!((&read.content, &read.metadata), (&content, &json!({})));
        assert_eq!(serde_json::from_slice::<Json>(&frames[4]).unwrap(), parent);
        let next = Request::read(writer.frames(&[], "status", &content, None), &key());
        let next = next.expect("a request");
        assert_ne!(next.header["msg_id"], read.header["msg_id"]);
        assert_eq!(next.header["session"], read.header["session"]);
    }

    /// A changed byte of any signed part, another key, and a signature that is cut or no
    /// text of digits are refused before the JSON is read.
    #[test]
    fn a_wrong_signature_is_refused_before_the_content_is_read() {
        let frames = Writer::new(key()).frames(&[], "execute_request", &json!({}), None);
        for i in 1..frames.len() {
            let mut changed = frames.clone();
            changed[i] = b"{ no JSON".to_vec();
            let refused = Request::read(changed, &key()).expect_err("a refusal");
            assert_eq!(refused, Refusal::Signature, "{i}");
        }
        for signature in [&frames[1][..62], &frames[1][..63], b"", "é".as_bytes()] {
            let mut changed = frames.clone();
            changed[1] = signature.to_vec();
            let refused = Request::read(changed, &key()).expect_err("a refusal");
            assert_eq!(refused, Refusal::Signature);
        }
        let other = Key::new(b"another").expect("a key");
        assert_eq!(
            Request::read(frames.clone(), &other).expect_err("a refusal"),
            Refusal::Signature
        );
        assert_eq!(
            Request::read(frames[1..].to_vec(), &key()).expect_err("a refusal"),
            Refusal::Frames
        );
        assert_eq!(
            Request::read(frames[..5].to_vec(), &key()).expect_err("a refusal"),
            Refusal::Frames
        );
    }

    #[test]
    fn a_signed_message_that_is_no_object_is_refused() {
        let frames = Writer::new(key()).frames(&[], "status", &json!([1]), None);
        let refused = Request::read(frames, &key()).expect_err("a refusal");
        assert_eq!(refused, Refusal::Content);
    }

    /// The signature is the one that Python's `hmac` gives for the same bytes.
    #[test]
    fn a_signature_is_that_of_other_programs() {
        let parts = [&b"{}"[..], b"{}", b"{}", b"{}"].map(<[u8]>::to_vec);
        let signature = String::from_utf8(key().sign(&parts)).expect("digits");
        assert_eq!(
            signature,
            "434d47bfc35f6089a2c98408570e91ce4f96557d875dd0fe71a5c51442bf766e"
        );
        assert!(Key::new(b"").is_none());
        assert_eq!(format!("{:?}", key()), "Key");
    }

    #[test]
    fn a_time_is_written_in_utc() {
        for (micros, text) in [
            (0, "1970-01-01T00:00:00.000000Z"),
            (951_827_696_000_001, "2000-02-29T12:34:56.000001Z"),
            (1_798_761_599_999_999, "2026-12-31T23:59:59.999999Z"),
            (4_107_542_400_000_000, "2100-03-01T00:00:00.000000Z"),
        ] {
            assert_eq!(utc(Duration::from_micros(micros)), text);
        }
    }
}
