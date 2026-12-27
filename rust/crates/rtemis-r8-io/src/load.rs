//! The bytes of a delimited file, decompressed where the file is a gzip stream.

use std::fs::File;
use std::io::{ErrorKind, Read, Seek, SeekFrom};
use std::path::Path;

use rtemis_r8::memory::try_with_capacity;

use crate::Encoding;
use crate::memory::{MemoryRefused, ReadMemory, TEXT, text_need};
use crate::records::FileState;

/// The two bytes that every gzip member begins with. No text begins with them: the
/// second one continues a character of UTF-8, and the first is a control character
/// in the other encodings.
const GZIP: [u8; 2] = [0x1F, 0x8B];

/// Why the bytes of a file are not given.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum NotLoaded {
    /// The file does not read, or does not decompress.
    File(FileState),
    /// The memory limit refuses the text, or the allocator does.
    Memory(Box<MemoryRefused>),
}

/// `error -> text`: why a file does not read, after "`labs.csv` does not read:".
///
/// A stale handle is that of a file that changed after it was opened: a page of a
/// browser gives r8 a file that the user chose, and the browser stops reading it once it
/// changes on the disk.
pub(crate) fn unread_text(error: &std::io::Error) -> String {
    match error.kind() {
        ErrorKind::StaleNetworkFileHandle => {
            "it may have changed or moved after it was chosen, so choose it again".to_string()
        }
        _ => error.to_string(),
    }
}

/// `(path, label, encoding, memory) -> bytes`: the bytes of the text of the
/// delimited file `path`, which a refusal names `label`.
///
/// The first two bytes of the file, `1F 8B`, state that it is a gzip stream, which is
/// decompressed, every member of it; the name of the file decides nothing, since a
/// download that a browser decompressed keeps its name. The need of the text, with
/// the text that `encoding` decodes it to, is admitted by `memory` before the text is
/// loaded.
pub fn load_bytes(
    path: &Path,
    label: &str,
    encoding: Encoding,
    memory: &mut ReadMemory,
) -> Result<Vec<u8>, NotLoaded> {
    let unread = |e: std::io::Error| {
        NotLoaded::File(FileState::Unreadable {
            file: label.to_string(),
            why: unread_text(&e),
            encoding: false,
        })
    };
    let mut file = File::open(path).map_err(unread)?;
    let size = file.metadata().map_err(unread)?.len();
    let mut head = Vec::new();
    (&mut file).take(2).read_to_end(&mut head).map_err(unread)?;
    file.seek(SeekFrom::Start(0)).map_err(unread)?;
    if head == GZIP {
        return decompress(file, size, label, encoding, memory);
    }
    let mut bytes = admitted(size, &head, encoding, memory)?;
    file.read_to_end(&mut bytes).map_err(unread)?;
    Ok(bytes)
}

/// `(path, size) -> (bytes, is_whole)`: the first `size` bytes of the text of the
/// delimited file `path`, decompressed as by [`load_bytes()`], and whether they are the
/// whole text. No more of the file is read than they take.
pub(crate) fn load_start(path: &Path, size: usize) -> std::io::Result<(Vec<u8>, bool)> {
    let mut file = File::open(path)?;
    let mut head = Vec::new();
    (&mut file).take(2).read_to_end(&mut head)?;
    file.seek(SeekFrom::Start(0))?;
    let mut bytes = Vec::new();
    // One byte more tells whether the text goes on.
    let most = size as u64 + 1;
    match head == GZIP {
        #[cfg(feature = "gzip")]
        true => flate2::read::MultiGzDecoder::new(file)
            .take(most)
            .read_to_end(&mut bytes)?,
        #[cfg(not(feature = "gzip"))]
        true => return Err(ErrorKind::Unsupported.into()),
        false => file.take(most).read_to_end(&mut bytes)?,
    };
    let is_whole = bytes.len() <= size;
    bytes.truncate(size);
    Ok((bytes, is_whole))
}

/// An empty vector with room for the `size` bytes of a text that begins with `head`,
/// whose need `memory` admits.
fn admitted(
    size: u64,
    head: &[u8],
    encoding: Encoding,
    memory: &mut ReadMemory,
) -> Result<Vec<u8>, NotLoaded> {
    memory
        .admit_unshaped(&text_need(size, head, encoding))
        .map_err(NotLoaded::Memory)?;
    let failed = |r| NotLoaded::Memory(Box::new(memory.refused_unshaped(r)));
    try_with_capacity(usize::try_from(size).unwrap_or(usize::MAX), TEXT).map_err(failed)
}

/// The text of the gzip stream `file` of `size` bytes.
///
/// The last 4 bytes of a stream state the size of the text of its last member, modulo
/// 2^32: the size of the whole text for a stream of one member below 4 GiB, and less
/// than it for every other. The text is loaded into that room where it fits. A longer
/// text, and one whose stated size the memory refuses, is decompressed once to count
/// its bytes, which holds none of them, so that the need admitted is the exact one and
/// a damaged stream is refused as damaged.
#[cfg(feature = "gzip")]
fn decompress(
    mut file: File,
    size: u64,
    label: &str,
    encoding: Encoding,
    memory: &mut ReadMemory,
) -> Result<Vec<u8>, NotLoaded> {
    use flate2::read::MultiGzDecoder;

    let damaged = |e: std::io::Error| {
        let why = match e.kind() {
            ErrorKind::UnexpectedEof => "it is cut short".to_string(),
            ErrorKind::InvalidInput | ErrorKind::InvalidData => {
                "its content is damaged".to_string()
            }
            _ => unread_text(&e),
        };
        NotLoaded::File(FileState::NotDecompressed {
            file: label.to_string(),
            why,
        })
    };
    let mut stated = [0u8; 4];
    file.seek(SeekFrom::Start(size.saturating_sub(4)))
        .and_then(|_| file.read_exact(&mut stated))
        .map_err(damaged)?;
    let stated = u64::from(u32::from_le_bytes(stated));
    let from_start = |file: &mut File| file.seek(SeekFrom::Start(0)).map_err(damaged);

    from_start(&mut file)?;
    let mut head = Vec::new();
    MultiGzDecoder::new(&mut file)
        .take(2)
        .read_to_end(&mut head)
        .map_err(damaged)?;
    // The text in the room of `room` bytes, or `None` for a longer one.
    let load = |file: &mut File, room: u64, mut bytes: Vec<u8>| {
        from_start(file)?;
        let mut text = MultiGzDecoder::new(file);
        (&mut text)
            .take(room)
            .read_to_end(&mut bytes)
            .map_err(damaged)?;
        // The read past the room also checks the end of the stream.
        let longer = text.read(&mut [0u8; 1]).map_err(damaged)? > 0;
        Ok((!longer).then_some(bytes))
    };
    if let Ok(bytes) = admitted(stated, &head, encoding, memory)
        && let Some(bytes) = load(&mut file, stated, bytes)?
    {
        return Ok(bytes);
    }
    from_start(&mut file)?;
    let counted = std::io::copy(&mut MultiGzDecoder::new(&mut file), &mut std::io::sink())
        .map_err(damaged)?;
    let bytes = admitted(counted, &head, encoding, memory)?;
    load(&mut file, counted, bytes)?.ok_or_else(|| {
        NotLoaded::File(FileState::Unreadable {
            file: label.to_string(),
            why: "it changed while it was read".to_string(),
            encoding: false,
        })
    })
}

/// The refusal of a gzip stream by a build without the feature `gzip`.
#[cfg(not(feature = "gzip"))]
fn decompress(
    _file: File,
    _size: u64,
    label: &str,
    _encoding: Encoding,
    _memory: &mut ReadMemory,
) -> Result<Vec<u8>, NotLoaded> {
    Err(NotLoaded::File(FileState::Compressed {
        file: label.to_string(),
    }))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_file_that_changed_is_asked_for_again_whatever_its_format() {
        let error = || std::io::Error::from(ErrorKind::StaleNetworkFileHandle);
        let text = "it may have changed or moved after it was chosen, so choose it again";
        assert_eq!(unread_text(&error()), text);
        #[cfg(feature = "parquet")]
        {
            let of_reader = parquet::errors::ParquetError::External(Box::new(error()));
            let read = crate::parquet::ParquetError::from(of_reader);
            assert_eq!(read.to_string(), text);
        }
        let other = std::io::Error::from(ErrorKind::PermissionDenied);
        assert_eq!(unread_text(&other), other.to_string());
    }
}
