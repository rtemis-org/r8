//! The format of a file, from its first bytes or from the ending of its name.
//!
//! The first bytes state the formats of [`FileFormat`], also where the
//! name states another. The name states every other format, such as `fastq`. The core
//! reads no file: the reader gives the bytes ([`format_of()`]).

use crate::ir::files::{format_of_name, is_known_text, known_format};

/// The number of first bytes that [`format_of()`] reads at most: a block of BGZF, whole
/// or decompressed.
pub const HEAD: usize = 1 << 16;

/// The version of the list of formats, which a kept hash states beside its format
/// ([`crate::kept_hashes::KeptHash`]). A change of the formats that [`format_of()`] finds
/// raises it, so that a file whose format was found by another list is read again.
pub const FORMATS: u8 = 1;

/// A format that the first bytes of a file state. [`FileFormat::Gz`] is a gzip stream of
/// any contents, and [`FileFormat::Zip`] a ZIP archive of any.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[allow(missing_docs)]
pub enum FileFormat {
    Bam,
    Bcf,
    Csi,
    Tbi,
    Cram,
    Bai,
    Vcf,
    VcfGz,
    Parquet,
    Hdf5,
    R8d,
    Gz,
    Zip,
}

impl FileFormat {
    /// Every format. A `.r8d` file and a kept hash hold a format by its position here,
    /// from 1.
    pub const ALL: [FileFormat; 13] = [
        FileFormat::Bam,
        FileFormat::Bcf,
        FileFormat::Csi,
        FileFormat::Tbi,
        FileFormat::Cram,
        FileFormat::Bai,
        FileFormat::Vcf,
        FileFormat::VcfGz,
        FileFormat::Parquet,
        FileFormat::Hdf5,
        FileFormat::R8d,
        FileFormat::Gz,
        FileFormat::Zip,
    ];

    /// The name of the format in a type, such as `vcf.gz`.
    pub fn name(self) -> &'static str {
        match self {
            FileFormat::Bam => "bam",
            FileFormat::Bcf => "bcf",
            FileFormat::Csi => "csi",
            FileFormat::Tbi => "tbi",
            FileFormat::Cram => "cram",
            FileFormat::Bai => "bai",
            FileFormat::Vcf => "vcf",
            FileFormat::VcfGz => "vcf.gz",
            FileFormat::Parquet => "parquet",
            FileFormat::Hdf5 => "hdf5",
            FileFormat::R8d => "r8d",
            FileFormat::Gz => "gz",
            FileFormat::Zip => "zip",
        }
    }

    /// The format of the name `name`; `None` for a format that the first bytes do not
    /// state, such as `fastq`.
    pub fn of_name(name: &str) -> Option<FileFormat> {
        FileFormat::ALL.into_iter().find(|f| f.name() == name)
    }
}

/// The formats whose files begin with fixed bytes.
const FIRST: [(&[u8], FileFormat); 7] = [
    (b"CRAM", FileFormat::Cram),
    (b"BAI\x01", FileFormat::Bai),
    (VCF, FileFormat::Vcf),
    (b"PAR1", FileFormat::Parquet),
    (HDF5, FileFormat::Hdf5),
    (b"PK\x03\x04", FileFormat::Zip),
    (&crate::r8d::MAGIC, FileFormat::R8d),
];

/// The formats whose files are BGZF, by the first bytes of the decompressed contents.
const IN_BGZF: [(&[u8], FileFormat); 5] = [
    (b"BAM\x01", FileFormat::Bam),
    (b"BCF\x02", FileFormat::Bcf),
    (b"CSI\x01", FileFormat::Csi),
    (b"TBI\x01", FileFormat::Tbi),
    (VCF, FileFormat::VcfGz),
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
pub fn format_of(head: &[u8], inflated: &[u8]) -> Option<FileFormat> {
    let find = |of: &[(&[u8], FileFormat)], bytes: &[u8]| {
        of.iter().find(|(m, _)| bytes.starts_with(m)).map(|x| x.1)
    };
    if is_gzip(head) {
        let known = is_bgzf(head).then(|| find(&IN_BGZF, inflated)).flatten();
        return known.or(Some(FileFormat::Gz));
    }
    // A block of the user's own can stand before an HDF5 file, whose first bytes are then
    // at 512 bytes or at a doubling of it.
    let mut blocks = (9..16).map(|k| 1_usize << k);
    find(&FIRST, head).or_else(|| {
        blocks
            .any(|at| head.get(at..).is_some_and(|x| x.starts_with(HDF5)))
            .then_some(FileFormat::Hdf5)
    })
}

/// Whether the first bytes of a file state the format `format`, so that its name does not
/// decide.
pub fn is_read_from_contents(format: &str) -> bool {
    FileFormat::of_name(format).is_some()
}

/// The formats that are stored in a container, each with it.
const STORED_IN: [(&str, FileFormat); 14] = [
    ("crai", FileFormat::Gz),
    ("rda", FileFormat::Gz),
    ("rdata", FileFormat::Gz),
    ("rds", FileFormat::Gz),
    ("h5ad", FileFormat::Hdf5),
    ("h5mu", FileFormat::Hdf5),
    ("loom", FileFormat::Hdf5),
    ("nc", FileFormat::Hdf5),
    ("docx", FileFormat::Zip),
    ("npz", FileFormat::Zip),
    ("ods", FileFormat::Zip),
    ("pptx", FileFormat::Zip),
    ("pt", FileFormat::Zip),
    ("xlsx", FileFormat::Zip),
];

/// Whether a file whose first bytes state `found` can be of the format `wanted`, which
/// the first bytes do not state: `found` is the container that `wanted` is stored in,
/// such as `hdf5` for `h5ad`, or a container that stands for none of [`STORED_IN`].
pub(crate) fn can_hold(found: FileFormat, wanted: &str) -> bool {
    let stored = STORED_IN.iter().find(|(f, _)| *f == wanted);
    matches!(found, FileFormat::Gz | FileFormat::Hdf5 | FileFormat::Zip)
        && stored.is_none_or(|(_, c)| *c == found)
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
pub(crate) fn named_format(name: &str) -> Option<FileFormat> {
    FileFormat::of_name(&format_of_name(name)?)
}

/// `(format of the contents, name) -> format`: the format in which `name` ends, where r8
/// knows it and contents of the format `found` are never in it, such as `csv` for a BAM file.
/// `None` for contents that state no format, and for an ending that r8 does not know.
pub fn contradicted_format(found: Option<FileFormat>, name: &str) -> Option<String> {
    let named = format_of_name(name)?;
    let is_stored = |f: &str| STORED_IN.iter().any(|(stored, _)| *stored == f);
    let is_known = is_read_from_contents(&named) || is_stored(&named) || is_known_text(&named);
    (found.is_some() && is_known && !contents_admit(found, &named)).then_some(named)
}

/// Whether the first bytes that state `found` admit the format `wanted`, whatever the
/// name of the file is.
pub(crate) fn contents_admit(found: Option<FileFormat>, wanted: &str) -> bool {
    match (found, FileFormat::of_name(wanted)) {
        (_, Some(own)) => found == Some(own),
        (Some(f), None) => can_hold(f, wanted) && (f == FileFormat::Gz || !wanted.ends_with(".gz")),
        (None, None) => !wanted.ends_with(".gz"),
    }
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
            assert_eq!(
                format_of(head, inflated).map(FileFormat::name),
                format,
                "{head:?}"
            );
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
        assert_eq!(named_format("s1.g.vcf.bgz"), Some(FileFormat::VcfGz));
        assert_eq!(named_format("s1.vcf.gz.tbi"), Some(FileFormat::Tbi));
        assert_eq!(named_format("s1.h5ad"), None);
    }

    /// Contents that state no format, and an ending that r8 does not know, contradict nothing.
    #[test]
    fn a_name_contradicts_the_contents_of_another_format() {
        let (bam, zip) = (Some(FileFormat::Bam), Some(FileFormat::Zip));
        for (found, name, format) in [
            (bam, "out.csv", Some("csv")),
            (bam, "out.vcf.gz", Some("vcf.gz")),
            (zip, "out.h5ad", Some("h5ad")),
            (bam, "out.BAM", None),
            (bam, "s1.v2", None),
            (bam, "out", None),
            (zip, "out.xlsx", None),
            (Some(FileFormat::Gz), "out.csv.gz", None),
            (None, "out.bam", None),
        ] {
            assert_eq!(
                contradicted_format(found, name).as_deref(),
                format,
                "{name}"
            );
        }
    }
}
