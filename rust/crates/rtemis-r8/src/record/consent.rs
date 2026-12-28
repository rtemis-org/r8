//! The record of a consent: the magic bytes, the format version, the version of `rtemis-r8` that
//! writes it, the CRC-32C of the payload, four bytes little-endian, and the payload, which is
//! the place, and each allowed call with its workflow, its step, its path, and its time.

use super::workflow::{r_command, w_command};
use super::{FORMAT, R, RecordError, Res, W, crc32c, reads_writer};
use crate::consent::{AllowedProgram, ConsentRecord};

/// The magic bytes that open the record of a consent.
const MAGIC: [u8; 4] = *b"R8C\0";

/// `record -> bytes`: the bytes of the record of a consent, of the current format.
pub fn encode_consent(record: &ConsentRecord) -> Vec<u8> {
    let ConsentRecord { place, programs } = record;
    let mut payload = W(Vec::with_capacity(256));
    payload.str(place);
    payload.seq(programs, |w, p| {
        let AllowedProgram {
            workflow,
            step,
            command,
            path,
            at,
        } = p;
        w.qn(workflow);
        w.name(step);
        w_command(w, command);
        w.str(path);
        w.i64(*at);
    });
    let mut out = W(Vec::with_capacity(payload.0.len() + 16));
    out.0.extend_from_slice(&MAGIC);
    out.u32(FORMAT);
    out.str(env!("CARGO_PKG_VERSION"));
    out.0.extend_from_slice(&crc32c(&payload.0).to_le_bytes());
    out.0.extend_from_slice(&payload.0);
    out.0
}

/// `bytes -> record`: the record of a consent; `None` for bytes that are damaged, or that a
/// build of another major or minor version wrote. The user is then asked again.
pub fn decode_consent(bytes: &[u8]) -> Option<ConsentRecord> {
    read(bytes).ok()
}

fn read(bytes: &[u8]) -> Res<ConsentRecord> {
    let rest = bytes.strip_prefix(&MAGIC).ok_or(RecordError::Magic)?;
    let mut r = R { b: rest, depth: 0 };
    let (format, writer) = (r.u32()?, r.str()?);
    if format != FORMAT || !reads_writer(writer) {
        return Err(RecordError::Writer(writer.to_string()));
    }
    let (crc, payload) = r.b.split_first_chunk::<4>().ok_or(RecordError::Truncated)?;
    if u32::from_le_bytes(*crc) != crc32c(payload) {
        return Err(RecordError::Checksum);
    }
    let mut r = R {
        b: payload,
        depth: 0,
    };
    let record = ConsentRecord {
        place: r.str()?.to_string(),
        programs: r.seq(10, |r| {
            Ok(AllowedProgram {
                workflow: r.qn()?,
                step: r.name()?,
                command: r_command(r)?,
                path: r.str()?.to_string(),
                at: r.i64()?,
            })
        })?,
    };
    if !r.b.is_empty() {
        return Err(RecordError::Trailing);
    }
    Ok(record)
}
