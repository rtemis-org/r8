//! The messages between the two processes, and the memory that both map.
//!
//! A message is a byte that names it, the length of its body as a `u64`, and
//! the body, in the byte order of the machine.

use std::ffi::CString;
use std::io::{BufWriter, Read, Result, Write};
use std::ops::{Deref, DerefMut};

/// The bytes that a table written straight to the pipe gathers before a write.
const CHUNK: usize = 1 << 20;

/// The two ends of a process's connection.
pub struct Link {
    pub from: Box<dyn Read>,
    pub to: Box<dyn Write>,
}

impl Link {
    pub fn send(&mut self, op: u8, body: &[u8]) -> Result<()> {
        let mut head = vec![op];
        head.extend_from_slice(&(body.len() as u64).to_ne_bytes());
        if body.len() <= 4096 {
            head.extend_from_slice(body);
            return self.to.write_all(&head);
        }
        self.to.write_all(&head)?;
        self.to.write_all(body)
    }

    /// The next message, or `None` where the other process has closed the
    /// connection.
    pub fn receive(&mut self) -> Result<Option<(u8, Vec<u8>)>> {
        let mut head = [0u8; 9];
        if self.from.read(&mut head[..1])? == 0 {
            return Ok(None);
        }
        self.from.read_exact(&mut head[1..])?;
        let mut body = vec![0u8; u64::from_ne_bytes(head[1..].try_into().unwrap()) as usize];
        self.from.read_exact(&mut body)?;
        Ok(Some((head[0], body)))
    }

    /// Sends the `size` bytes that `write` gives while it makes them.
    pub fn stream(&mut self, op: u8, size: usize, write: impl FnOnce(&mut dyn Write)) {
        let mut to = BufWriter::with_capacity(CHUNK, &mut self.to);
        to.write_all(&[op]).unwrap();
        to.write_all(&(size as u64).to_ne_bytes()).unwrap();
        write(&mut to);
        to.flush().unwrap();
    }
}

/// Memory that both processes map: a file, or an object of memory without a
/// file (`shm_open()`), whose name starts with `/r8-`.
pub struct Mapped {
    at: *mut u8,
    len: usize,
}

impl Mapped {
    /// The memory at `name`, made with `len` bytes where `make` is true.
    pub fn open(name: &str, len: usize, make: bool) -> Mapped {
        let path = CString::new(name).unwrap();
        let flags = libc::O_RDWR
            | if make {
                libc::O_CREAT | libc::O_EXCL
            } else {
                0
            };
        // SAFETY: the calls of the system take a path that ends in a zero and a
        // descriptor that this function opened; each result is checked.
        unsafe {
            let fd = match name.starts_with("/r8-") {
                true => libc::shm_open(path.as_ptr(), flags, 0o600),
                false => libc::open(path.as_ptr(), flags, 0o600),
            };
            assert!(fd >= 0, "{name}: {}", std::io::Error::last_os_error());
            assert!(!make || libc::ftruncate(fd, len as libc::off_t) == 0);
            let both = libc::PROT_READ | libc::PROT_WRITE;
            let at = libc::mmap(std::ptr::null_mut(), len, both, libc::MAP_SHARED, fd, 0);
            assert!(
                at != libc::MAP_FAILED,
                "{}",
                std::io::Error::last_os_error()
            );
            libc::close(fd);
            Mapped { at: at.cast(), len }
        }
    }

    /// Removes the name; the memory stays while a process maps it.
    pub fn remove(name: &str) {
        let path = CString::new(name).unwrap();
        // SAFETY: the path ends in a zero.
        let done = unsafe {
            match name.starts_with("/r8-") {
                true => libc::shm_unlink(path.as_ptr()),
                false => libc::unlink(path.as_ptr()),
            }
        };
        assert_eq!(done, 0, "{name}");
    }
}

impl Deref for Mapped {
    type Target = [u8];
    fn deref(&self) -> &[u8] {
        // SAFETY: the mapping holds `len` bytes until the drop.
        unsafe { std::slice::from_raw_parts(self.at, self.len) }
    }
}

impl DerefMut for Mapped {
    fn deref_mut(&mut self) -> &mut [u8] {
        // SAFETY: as in `deref()`; one process writes before the other reads.
        unsafe { std::slice::from_raw_parts_mut(self.at, self.len) }
    }
}

impl Drop for Mapped {
    fn drop(&mut self) {
        // SAFETY: the mapping that `open()` made.
        unsafe { libc::munmap(self.at.cast(), self.len) };
    }
}

/// The most memory that this process has held, in MB, the pages of a mapping
/// that it touched included.
pub fn peak() -> f64 {
    // SAFETY: the call fills the struct that it is given.
    let most = unsafe {
        let mut used: libc::rusage = std::mem::zeroed();
        libc::getrusage(libc::RUSAGE_SELF, &mut used);
        used.ru_maxrss as f64
    };
    most / if cfg!(target_os = "macos") { 1e6 } else { 1e3 }
}
