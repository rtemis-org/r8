//! The hashes of files that a user's computer keeps between processes, so that a file whose
//! facts are as they were is read no second time: the entries of the store, and the bytes
//! of its one file. The core opens no file; `rtemis-r8-io` reads and appends the bytes.
//!
//! The file is a sequence of entries of [`ENTRY_BYTES`] bytes, without a header, so that two
//! processes that make it at once leave a file that reads. A process adds an entry by one
//! write at the end, and the last entry of a path holds. Each entry ends with a checksum. One
//! that does not match it counts as not kept, such as two entries that a network drive has
//! mixed, or an entry of another form: the file is then read once more. The store holds no
//! path, only the SHA-256 of each.
//!
//! An entry, whose numbers are little-endian:
//!
//! | Bytes | Holds |
//! |--:|:--|
//! | 0..32 | the SHA-256 of the path |
//! | 32..40 | the size |
//! | 40..52 | the time of change of the contents: seconds (`i64`) and nanoseconds (`u32`) |
//! | 52..64 | the time of change of the inode, alike; zeros where the system has none |
//! | 64..72 | the inode; zero where the system has none |
//! | 72..104 | the SHA-256 of the contents |
//! | 104 | the code of the format that the first bytes state; 0 where they state none |
//! | 105 | the version of the list of formats that the code is from |
//! | 106..108 | flags: bit 0, the system has inodes; a reader refuses every other bit |
//! | 108..112 | the day of the last use, from 1970-01-01 |
//! | 112..120 | zeros |
//! | 120..128 | the first bytes of the SHA-256 of `R8K1` and the bytes before |

use std::collections::HashMap;

use crate::canonical::sha256;

/// The bytes of one entry.
pub const ENTRY_BYTES: usize = 128;

/// The form of an entry, which its checksum reads, so that an entry of another form does not
/// match.
const FORM: &[u8] = b"R8K1";

/// The place of the checksum in an entry.
const CHECKSUM: usize = 120;

const HAS_INODE: u16 = 1;

/// The days after which an entry that no process has used leaves the file.
const UNUSED_DAYS: u32 = 90;

/// The days after which a use of an entry adds it again, with the day of that use. An entry
/// thus leaves the file after 60 to 90 days without use.
const NOTED_DAYS: u32 = 30;

/// The entries in use, 32 MB, above which the file is written anew with the [`KEPT`] ones of
/// the last use.
const MOST: usize = 250_000;

/// See [`MOST`]. The difference is what the file takes until the next time.
const KEPT: usize = 200_000;

/// The entries without use that a file holds at least before it is written anew.
const LEAST_WASTE: usize = 1_000;

/// A time of the drive, in seconds from 1970-01-01 and nanoseconds.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FileTime {
    /// The seconds, negative before 1970.
    pub seconds: i64,
    /// The nanoseconds after them.
    pub nanoseconds: u32,
}

/// What Unix states of a file beside its contents.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Inode {
    /// The file's number on its drive.
    pub number: u64,
    /// The time of change of the inode. It changes also where a program sets the time of the
    /// contents back, as `cp -p` does.
    pub changed: FileTime,
}

/// The facts of a file by which its kept hash holds: each must be equal.
///
/// The number of the drive is no part of them. It differs after a restart or a new mount, and
/// between the nodes of a cluster.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FileFacts {
    /// The size, in bytes.
    pub size: u64,
    /// The time of change of the contents.
    pub modified: FileTime,
    /// The inode; `None` on Windows.
    pub inode: Option<Inode>,
}

/// What the store keeps of the contents of a file.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct KeptHash {
    /// The SHA-256 of the contents.
    pub contents: [u8; 32],
    /// The format that the first bytes state, by its position in
    /// [`crate::file_format::FileFormat::ALL`], from 1; 0 where they state none.
    pub format: u8,
    /// The version of the list of formats that `format` is from
    /// ([`crate::file_format::FORMATS`]).
    pub formats: u8,
    /// The day of the last use, from 1970-01-01.
    pub day: u32,
}

impl KeptHash {
    /// `today -> whether`: whether a use today is to be noted, by the entry with its new day.
    pub fn is_due(&self, today: u32) -> bool {
        today.saturating_sub(self.day) > NOTED_DAYS
    }
}

/// The entry of the file at `path`, an absolute path, as its bytes.
pub fn entry(path: &str, facts: &FileFacts, kept: &KeptHash) -> [u8; ENTRY_BYTES] {
    entry_of(&sha256(path.as_bytes()), facts, kept)
}

fn entry_of(path: &[u8; 32], facts: &FileFacts, kept: &KeptHash) -> [u8; ENTRY_BYTES] {
    let none = Inode {
        number: 0,
        changed: FileTime {
            seconds: 0,
            nanoseconds: 0,
        },
    };
    let inode = facts.inode.unwrap_or(none);
    let flags = if facts.inode.is_some() { HAS_INODE } else { 0 };
    let mut out = [0; ENTRY_BYTES];
    let mut at = 0;
    let mut put = |bytes: &[u8]| {
        out[at..at + bytes.len()].copy_from_slice(bytes);
        at += bytes.len();
    };
    put(path);
    put(&facts.size.to_le_bytes());
    for time in [facts.modified, inode.changed] {
        put(&time.seconds.to_le_bytes());
        put(&time.nanoseconds.to_le_bytes());
    }
    put(&inode.number.to_le_bytes());
    put(&kept.contents);
    put(&[kept.format, kept.formats]);
    put(&flags.to_le_bytes());
    put(&kept.day.to_le_bytes());
    let checksum = checksum(&out);
    out[CHECKSUM..].copy_from_slice(&checksum);
    out
}

fn checksum(entry: &[u8; ENTRY_BYTES]) -> [u8; 8] {
    let whole = sha256(&[FORM, &entry[..CHECKSUM]].concat());
    part(&whole, 0)
}

/// The `N` bytes of `bytes` from `at` on.
fn part<const N: usize>(bytes: &[u8], at: usize) -> [u8; N] {
    bytes[at..at + N].try_into().expect("N bytes")
}

/// What an entry states: the SHA-256 of the path, the facts, and what is kept; `None` for an
/// entry that is damaged or of another form.
fn read(entry: &[u8; ENTRY_BYTES]) -> Option<([u8; 32], FileFacts, KeptHash)> {
    let flags = u16::from_le_bytes(part(entry, 106));
    if entry[CHECKSUM..] != checksum(entry) || flags & !HAS_INODE != 0 {
        return None;
    }
    let time = |at| FileTime {
        seconds: i64::from_le_bytes(part(entry, at)),
        nanoseconds: u32::from_le_bytes(part(entry, at + 8)),
    };
    let facts = FileFacts {
        size: u64::from_le_bytes(part(entry, 32)),
        modified: time(40),
        inode: (flags == HAS_INODE).then(|| Inode {
            number: u64::from_le_bytes(part(entry, 64)),
            changed: time(52),
        }),
    };
    let kept = KeptHash {
        contents: part(entry, 72),
        format: entry[104],
        formats: entry[105],
        day: u32::from_le_bytes(part(entry, 108)),
    };
    Some((part(entry, 0), facts, kept))
}

/// `(size of the file, entry) -> bytes`: what a process writes at the end of the file, in one
/// write.
///
/// A write that a full drive cut short leaves a part of an entry. Zeros then fill it up, so
/// that the entry after it stands at a multiple of [`ENTRY_BYTES`], where a reader looks.
pub fn appended(size: u64, entry: &[u8; ENTRY_BYTES]) -> Vec<u8> {
    let over = (size % ENTRY_BYTES as u64) as usize;
    let mut out = vec![0; (ENTRY_BYTES - over) % ENTRY_BYTES];
    out.extend_from_slice(entry);
    out
}

/// The entries of a file, by path.
#[derive(Debug, Clone, Default)]
pub struct KeptEntries {
    by_path: HashMap<[u8; 32], (FileFacts, KeptHash)>,
    /// The entries of the file, with the damaged ones and those that a later one replaced.
    in_file: usize,
}

impl KeptEntries {
    /// The entries of the file whose bytes are `bytes`. A last one that is cut short is left
    /// out.
    pub fn read(bytes: &[u8]) -> KeptEntries {
        let (entries, _) = bytes.as_chunks::<ENTRY_BYTES>();
        let mut by_path = HashMap::with_capacity(entries.len());
        for (path, facts, kept) in entries.iter().filter_map(read) {
            by_path.insert(path, (facts, kept));
        }
        KeptEntries {
            by_path,
            in_file: entries.len(),
        }
    }

    /// `(path, facts) -> what is kept`: that of the file at `path`, where its facts are those
    /// under which it was kept.
    pub fn find(&self, path: &str, facts: &FileFacts) -> Option<&KeptHash> {
        let (of, kept) = self.by_path.get(&sha256(path.as_bytes()))?;
        (of == facts).then_some(kept)
    }

    /// Keeps `kept` for the file at `path`, in place of what is held for it.
    pub fn add(&mut self, path: &str, facts: &FileFacts, kept: &KeptHash) {
        (self.by_path).insert(sha256(path.as_bytes()), (*facts, *kept));
        self.in_file += 1;
    }

    /// `today -> bytes`: the file written anew, with the last entry of each path that a
    /// process has used within 90 days, and of more than 250,000 the 200,000 used last; `None` where it is not worth a write, since at most
    /// half of its entries, or at most 1,000, would go.
    pub fn renewed(&self, today: u32) -> Option<Vec<u8>> {
        let is_used = |k: &KeptHash| today.saturating_sub(k.day) <= UNUSED_DAYS;
        let mut used: Vec<_> = (self.by_path.iter())
            .filter(|(_, (_, kept))| is_used(kept))
            .collect();
        if used.len() > MOST {
            used.sort_unstable_by_key(|(path, (_, kept))| (std::cmp::Reverse(kept.day), **path));
            used.truncate(KEPT);
        } else if self.in_file - used.len() <= used.len().max(LEAST_WASTE) {
            return None;
        }
        used.sort_unstable_by_key(|(path, _)| **path);
        let entries = used.iter().map(|(path, (f, k))| entry_of(path, f, k));
        Some(entries.flatten().collect())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const DAY: u32 = 20_000;

    fn facts(size: u64) -> FileFacts {
        let time = |seconds| FileTime {
            seconds,
            nanoseconds: 999_999_999,
        };
        FileFacts {
            size,
            modified: time(-1),
            inode: Some(Inode {
                number: u64::MAX,
                changed: time(1_800_000_000),
            }),
        }
    }

    fn kept(of: u8, day: u32) -> KeptHash {
        KeptHash {
            contents: [of; 32],
            format: 3,
            formats: 1,
            day,
        }
    }

    fn found(bytes: &[u8], path: &str, f: &FileFacts) -> Option<u8> {
        let entries = KeptEntries::read(bytes);
        entries.find(path, f).map(|k| k.contents[0])
    }

    #[test]
    fn an_entry_reads_back() {
        let on_windows = FileFacts {
            inode: None,
            ..facts(u64::MAX)
        };
        for f in [facts(0), on_windows] {
            let bytes = entry("/data/s1.bam", &f, &kept(7, DAY));
            assert_eq!(
                read(&bytes),
                Some((sha256(b"/data/s1.bam"), f, kept(7, DAY)))
            );
        }
    }

    /// The bytes of the form, which every host and every version of it reads.
    #[test]
    fn the_form_of_an_entry_is_fixed() {
        let bytes = entry("/data/s1.bam", &facts(258), &kept(7, DAY));
        assert_eq!(bytes[..32], sha256(b"/data/s1.bam"));
        let mut rest = vec![2, 1, 0, 0, 0, 0, 0, 0];
        rest.extend([255; 8]);
        rest.extend([255, 201, 154, 59]);
        rest.extend([0, 210, 73, 107, 0, 0, 0, 0]);
        rest.extend([255, 201, 154, 59]);
        rest.extend([255; 8]);
        rest.extend([7; 32]);
        rest.extend([3, 1, 1, 0, 32, 78, 0, 0]);
        rest.extend([0; 8]);
        assert_eq!(bytes[32..CHECKSUM], rest);
        let own = sha256(&[b"R8K1", &bytes[..CHECKSUM]].concat());
        assert_eq!(bytes[CHECKSUM..], own[..8]);
    }

    /// Each fact that differs, and another path, makes the file one that is read again.
    #[test]
    fn a_hash_holds_for_equal_facts_alone() {
        let f = facts(10);
        let bytes = entry("a", &f, &kept(7, DAY));
        assert_eq!(found(&bytes, "a", &f), Some(7));
        assert_eq!(found(&bytes, "b", &f), None);
        let inode = f.inode.expect("an inode");
        let later = |t: FileTime| FileTime {
            nanoseconds: t.nanoseconds - 1,
            ..t
        };
        let with = |i| FileFacts { inode: i, ..f };
        let number = Inode { number: 1, ..inode };
        let changed = Inode {
            changed: later(inode.changed),
            ..inode
        };
        let modified = FileFacts {
            modified: later(f.modified),
            ..f
        };
        for other in [
            facts(11),
            modified,
            with(None),
            with(Some(number)),
            with(Some(changed)),
        ] {
            assert_eq!(found(&bytes, "a", &other), None, "{other:?}");
        }
    }

    #[test]
    fn the_last_entry_of_a_path_holds() {
        let f = facts(10);
        let bytes = [("a", 1), ("b", 2), ("a", 3)].map(|(p, of)| entry(p, &f, &kept(of, DAY)));
        let mut bytes = bytes.concat();
        assert_eq!(found(&bytes, "a", &f), Some(3));
        assert_eq!(found(&bytes, "b", &f), Some(2));
        // The file has changed, so the hash under its earlier facts does not hold.
        bytes.extend(entry("a", &facts(11), &kept(4, DAY)));
        assert_eq!(found(&bytes, "a", &f), None);
        let mut entries = KeptEntries::read(&bytes);
        entries.add("a", &f, &kept(5, DAY));
        assert_eq!(entries.find("a", &f), Some(&kept(5, DAY)));
    }

    /// Damage at any byte costs the entry that holds it, and no other.
    #[test]
    fn a_damaged_entry_is_not_kept() {
        let f = facts(10);
        let whole = ["a", "b"].map(|p| entry(p, &f, &kept(1, DAY))).concat();
        for at in 0..ENTRY_BYTES {
            let mut bytes = whole.clone();
            bytes[at] ^= 1;
            assert_eq!(found(&bytes, "a", &f), None, "{at}");
            assert_eq!(found(&bytes, "b", &f), Some(1), "{at}");
        }
        assert!(KeptEntries::read(&[0; 1_000]).by_path.is_empty());
        assert!(KeptEntries::read(b"").by_path.is_empty());
    }

    /// A write cut short at any byte leaves the entries after it readable.
    #[test]
    fn an_entry_after_a_part_of_one_reads() {
        let f = facts(10);
        let one = |p| entry(p, &f, &kept(1, DAY));
        for cut in 0..=ENTRY_BYTES {
            let mut bytes = one("a").to_vec();
            bytes.extend(&one("b")[..cut]);
            assert_eq!(found(&bytes, "a", &f), Some(1), "{cut}");
            bytes.extend(appended(bytes.len() as u64, &one("c")));
            assert_eq!(bytes.len() % ENTRY_BYTES, 0);
            assert_eq!(found(&bytes, "a", &f), Some(1), "{cut}");
            let b = (cut == ENTRY_BYTES).then_some(1);
            assert_eq!(found(&bytes, "b", &f), b, "{cut}");
            assert_eq!(found(&bytes, "c", &f), Some(1), "{cut}");
        }
    }

    #[test]
    fn a_file_is_written_anew_where_most_of_it_would_go() {
        let f = facts(10);
        let mut entries = KeptEntries::default();
        let paths: Vec<String> = (0..1_500).map(|i| i.to_string()).collect();
        for p in &paths {
            entries.add(p, &f, &kept(1, DAY));
        }
        assert_eq!(entries.renewed(DAY), None);
        for p in &paths {
            entries.add(p, &f, &kept(2, DAY));
        }
        assert_eq!(entries.renewed(DAY), None, "half of it");
        entries.add("last", &f, &kept(3, DAY + UNUSED_DAYS));
        entries.add("0", &f, &kept(3, DAY));
        entries.add("0", &f, &kept(4, DAY));
        let renewed = entries.renewed(DAY + UNUSED_DAYS).expect("a new file");
        assert_eq!(renewed.len(), 1_501 * ENTRY_BYTES);
        assert_eq!(found(&renewed, "0", &f), Some(4));
        assert_eq!(found(&renewed, "1499", &f), Some(2));
        // A day later the entries that no process has used go.
        let renewed = entries.renewed(DAY + UNUSED_DAYS + 1).expect("a new file");
        assert_eq!(renewed.len(), ENTRY_BYTES);
        assert_eq!(found(&renewed, "last", &f), Some(3));
        // A clock that was set back removes nothing.
        assert_eq!(
            entries.renewed(0).map(|b| b.len()),
            Some(1_501 * ENTRY_BYTES)
        );
    }

    /// Of more files than a store holds, those stay that a process has used last.
    #[test]
    fn a_file_of_many_entries_keeps_those_used_last() {
        let f = facts(10);
        let mut entries = KeptEntries::default();
        for i in 0..MOST {
            entries.add(&i.to_string(), &f, &kept(1, DAY + u32::from(i < KEPT)));
        }
        assert_eq!(entries.renewed(DAY + 1), None);
        entries.add("last", &f, &kept(1, DAY));
        let renewed = entries.renewed(DAY + 1).expect("a new file");
        assert_eq!(renewed.len(), KEPT * ENTRY_BYTES);
        let renewed = KeptEntries::read(&renewed);
        assert!(renewed.by_path.values().all(|(_, k)| k.day == DAY + 1));
        assert_eq!(renewed.renewed(DAY + 1), None);
    }
}
