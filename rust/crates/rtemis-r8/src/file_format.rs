//! The format of a file, from its first bytes or from the ending of its name.
//!
//! The first bytes state the formats of [`is_read_from_contents()`], also where the
//! name states another. The name states every other format, such as `fastq`. The core
//! reads no file: the reader gives the bytes ([`format_of()`]).

use crate::ir::files::known_format;

/// The number of first bytes that [`format_of()`] reads at most: a block of BGZF, whole
/// or decompressed.
pub const HEAD: usize = 1 << 16;

/// The formats that the first bytes state. `gz` is a gzip stream of any contents, and
/// `zip` a ZIP archive of any.
const FROM_CONTENTS: [&str; 13] = [
    "bam", "bcf", "csi", "tbi", "cram", "bai", "vcf", "vcf.gz", "parquet", "hdf5", "r8d", "gz",
    "zip",
];

/// The formats whose files begin with fixed bytes.
const FIRST: [(&[u8], &str); 7] = [
    (b"CRAM", "cram"),
    (b"BAI\x01", "bai"),
    (VCF, "vcf"),
    (b"PAR1", "parquet"),
    (HDF5, "hdf5"),
    (b"PK\x03\x04", "zip"),
    (&crate::r8d::MAGIC, "r8d"),
];

/// The formats whose files are BGZF, by the first bytes of the decompressed contents.
const IN_BGZF: [(&[u8], &str); 5] = [
    (b"BAM\x01", "bam"),
    (b"BCF\x02", "bcf"),
    (b"CSI\x01", "csi"),
    (b"TBI\x01", "tbi"),
    (VCF, "vcf.gz"),
];

const VCF: &[u8] = b"##fileformat=VCF";
const HDF5: &[u8] = b"\x89HDF\r\n\x1a\n";

/// Whether a file that begins with `head` is a gzip stream.
pub fn is_gzip(head: &[u8]) -> bool {
    head.starts_with(&[0x1F, 0x8B])
}

/// Whether a file that begins with `head` is BGZF, the gzip of `bgzip` in blocks of at
/// most 64 KiB, which an index of positions needs: a member of gzip with the extra field
/// `BC` of 2 bytes.
pub fn is_bgzf(head: &[u8]) -> bool {
    let two = |at: usize| {
        Some(usize::from(u16::from_le_bytes([
            *head.get(at)?,
            *head.get(at + 1)?,
        ])))
    };
    // The third byte is the method deflate, and bit 2 of the fourth marks extra fields.
    if !is_gzip(head) || head.get(2) != Some(&8) || head.get(3).is_none_or(|f| f & 4 == 0) {
        return false;
    }
    let (mut at, Some(size)) = (12, two(10)) else {
        return false;
    };
    let end = at + size;
    while at + 4 <= end {
        let Some(length) = two(at + 2) else {
            return false;
        };
        if head[at..].starts_with(b"BC") && length == 2 {
            return true;
        }
        at += 4 + length;
    }
    false
}

/// `(first bytes, decompressed bytes) -> format`: the format that the first bytes `head`
/// of a file state, at most [`HEAD`] of them. `inflated` holds the first decompressed
/// bytes of a file that [`is_bgzf()`] finds, and is empty for any other.
pub fn format_of(head: &[u8], inflated: &[u8]) -> Option<&'static str> {
    let find = |of: &[(&[u8], &'static str)], bytes: &[u8]| {
        of.iter().find(|(m, _)| bytes.starts_with(m)).map(|x| x.1)
    };
    if is_gzip(head) {
        let known = is_bgzf(head).then(|| find(&IN_BGZF, inflated)).flatten();
        return known.or(Some("gz"));
    }
    // A block of the user's own can stand before an HDF5 file, whose first bytes are then
    // at 512 bytes or at a doubling of it.
    let mut blocks = (9..16).map(|k| 1_usize << k);
    find(&FIRST, head).or_else(|| {
        blocks
            .any(|at| head.get(at..).is_some_and(|x| x.starts_with(HDF5)))
            .then_some("hdf5")
    })
}

/// Whether the first bytes of a file state the format `format`, so that its name does not
/// decide.
pub fn is_read_from_contents(format: &str) -> bool {
    FROM_CONTENTS.contains(&format)
}

/// The formats that are stored in a container, each with it.
const STORED_IN: [(&str, &str); 14] = [
    ("crai", "gz"),
    ("rda", "gz"),
    ("rdata", "gz"),
    ("rds", "gz"),
    ("h5ad", "hdf5"),
    ("h5mu", "hdf5"),
    ("loom", "hdf5"),
    ("nc", "hdf5"),
    ("docx", "zip"),
    ("npz", "zip"),
    ("ods", "zip"),
    ("pptx", "zip"),
    ("pt", "zip"),
    ("xlsx", "zip"),
];

/// Whether a file whose first bytes state `found` can be of the format `wanted`, which
/// the first bytes do not state: `found` is the container that `wanted` is stored in,
/// such as `hdf5` for `h5ad`, or a container that stands for none of [`STORED_IN`].
pub(crate) fn can_hold(found: &str, wanted: &str) -> bool {
    let stored = STORED_IN.iter().find(|(f, _)| *f == wanted);
    matches!(found, "gz" | "hdf5" | "zip") && stored.is_none_or(|(_, c)| *c == found)
}

/// The endings of `name` without their first point, the longest first: `vcf.gz` and `gz`
/// of `s1.vcf.gz`.
fn endings(name: &str) -> impl Iterator<Item = String> {
    let points = name.match_indices('.').filter(|(at, _)| *at > 0);
    points.map(|(at, _)| name[at + 1..].to_ascii_lowercase())
}

/// Whether the name `name` ends in the format `format`, in either case and by any of the
/// format's names: `reads.FQ.gz` in `fastq.gz`.
pub(crate) fn name_has_format(name: &str, format: &str) -> bool {
    endings(name).any(|e| known_format(&e) == format)
}

/// The format in which the name `name` ends, where it is one that the first bytes state.
pub(crate) fn named_format(name: &str) -> Option<&'static str> {
    endings(name).find_map(|e| {
        let known = known_format(&e);
        FROM_CONTENTS.into_iter().find(|f| *f == known)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The head of a gzip member with the extra fields `extra`.
    fn gzip(extra: &[u8]) -> Vec<u8> {
        let mut out = vec![0x1F, 0x8B, 8, if extra.is_empty() { 0 } else { 4 }];
        out.extend([0; 6]);
        if !extra.is_empty() {
            out.extend((extra.len() as u16).to_le_bytes());
            out.extend(extra);
        }
        out
    }

    #[test]
    fn the_first_bytes_state_a_format() {
        let block = gzip(b"BC\x02\x00\x1b\x00");
        let after_another = gzip(b"XX\x01\x00\x07BC\x02\x00\x1b\x00");
        let mut user_block = vec![0; 1024];
        user_block.extend(HDF5);
        for (head, inflated, format) in [
            (&b"CRAM\x03\x00"[..], &b""[..], Some("cram")),
            (b"BAI\x01\x02", b"", Some("bai")),
            (b"##fileformat=VCFv4.3\n", b"", Some("vcf")),
            (b"PAR1", b"", Some("parquet")),
            (b"\x89HDF\r\n\x1a\n\x00", b"", Some("hdf5")),
            (&user_block, b"", Some("hdf5")),
            (b"\x89R8D\r\n\x1a\n", b"", Some("r8d")),
            (&block, b"BAM\x01", Some("bam")),
            (&after_another, b"BAM\x01", Some("bam")),
            (&block, b"BCF\x02\x02", Some("bcf")),
            (&block, b"CSI\x01", Some("csi")),
            (&block, b"TBI\x01", Some("tbi")),
            (&block, b"##fileformat=VCFv4.3", Some("vcf.gz")),
            (&block, b"chr1\t1", Some("gz")),
            // The gzip of another program is no BGZF, whatever its contents are.
            (&gzip(b""), b"##fileformat=VCFv4.3", Some("gz")),
            (&gzip(b"XX\x02\x00\x1b\x00"), b"BAM\x01", Some("gz")),
            (b"PK\x03\x04\x14", b"", Some("zip")),
            (b"BAM\x01", b"", None),
            (b"id,age\n", b"", None),
            (b"", b"", None),
        ] {
            assert_eq!(format_of(head, inflated), format, "{head:?}");
        }
        // A head that ends within its extra fields.
        for n in 0..after_another.len() - 6 {
            assert!(!is_bgzf(&after_another[..n]), "{n}");
        }
    }

    #[test]
    fn a_name_ends_in_a_format_by_any_of_its_names() {
        assert!(name_has_format("reads.R1.FQ.gz", "fastq.gz"));
        assert!(name_has_format("genome.fa", "fasta"));
        assert!(!name_has_format("genome.fa", "fastq"));
        assert!(!name_has_format(".fastq", "fastq"));
        assert_eq!(named_format("s1.g.vcf.bgz"), Some("vcf.gz"));
        assert_eq!(named_format("s1.vcf.gz.tbi"), Some("tbi"));
        assert_eq!(named_format("s1.h5ad"), None);
    }
}
