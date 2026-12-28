//! The record of a consent: a frame ([`super::Frame`]) around the place, and each allowed call
//! with its workflow, its step, its path, and its time.

use super::workflow::{r_command, w_command};
use super::{Frame, RecordError, Res, W};
use crate::consent::{AllowedProgram, ConsentRecord};

/// The frame of the record of a consent.
const FRAME: Frame = Frame {
    magic: *b"R8C\0",
    other: RecordError::Magic,
    format: |_| RecordError::Magic,
    writer: RecordError::Writer,
};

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
    FRAME.around(payload)
}

/// `bytes -> record`: the record of a consent; `None` for bytes that are damaged, or that a
/// build of another major or minor version wrote. The user is then asked again.
pub fn decode_consent(bytes: &[u8]) -> Option<ConsentRecord> {
    read(bytes).ok()
}

fn read(bytes: &[u8]) -> Res<ConsentRecord> {
    let mut r = FRAME.payload(bytes)?;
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
