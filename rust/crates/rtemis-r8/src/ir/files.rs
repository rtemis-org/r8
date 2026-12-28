//! The arguments of the types of a file and of a directory: which formats,
//! endings, and paths they take, and the refusal of each other one. The
//! builders ([`super::build::file`], [`super::build::directory`]) and the
//! checks of a document read them here.

use unicode_normalization::UnicodeNormalization;

use super::types::FieldType;
use crate::access::Form;
use crate::diagnostic::messages::string_literal;
use crate::problem::Syntax;

/// The other names of a format, each with the name that r8 uses.
const ALIASES: &[(&str, &str)] = &[
    ("fa", "fasta"),
    ("fas", "fasta"),
    ("fna", "fasta"),
    ("fq", "fastq"),
    ("h5", "hdf5"),
    ("jpg", "jpeg"),
    ("tif", "tiff"),
    ("vcf.bgz", "vcf.gz"),
    ("yml", "yaml"),
];

/// An argument of `type_file()` or `type_directory()` that is refused.
#[derive(Debug, Clone, PartialEq)]
pub enum FileFault {
    /// `format` is not the name that r8 uses for a format.
    Format {
        /// The format as given.
        given: String,
        /// The name to write, where `given` is another name of a known format
        /// or differs from a name in its case or a leading point.
        write: Option<String>,
    },
    /// An item of `secondary_files` is not an ending.
    Ending {
        /// The item.
        given: String,
    },
    /// An item of `must_contain` is not a path inside the directory.
    Path {
        /// The item.
        given: String,
    },
    /// A list holds an item twice.
    Repeated {
        /// `secondary_files` or `must_contain`.
        argument: &'static str,
        /// The item.
        item: String,
    },
    /// A type built without its constructor holds a list out of the order of
    /// its UTF-8 bytes, by which two types of the same items are equal.
    Unordered {
        /// `secondary_files` or `must_contain`.
        argument: &'static str,
    },
}

impl FileFault {
    /// The codes that [`FileFault::code`] gives, each an entry of the catalog.
    pub const CODES: [&'static str; 5] = [
        "file_format_invalid",
        "secondary_file_invalid",
        "directory_path_invalid",
        "file_list_repeated",
        "file_list_unordered",
    ];

    /// The stable code of the refusal.
    pub fn code(&self) -> &'static str {
        match self {
            FileFault::Format { .. } => "file_format_invalid",
            FileFault::Ending { .. } => "secondary_file_invalid",
            FileFault::Path { .. } => "directory_path_invalid",
            FileFault::Repeated { .. } => "file_list_repeated",
            FileFault::Unordered { .. } => "file_list_unordered",
        }
    }

    /// The sentence of the refusal in the syntax `s`, without its period.
    pub(crate) fn sentence(&self, s: &dyn Syntax) -> String {
        let text = |t: &str| string_literal(s, t);
        match self {
            FileFault::Format {
                given,
                write: Some(name),
            } => format!(
                "`format` must be {}, the name of this format in r8, not {}",
                text(name),
                text(given)
            ),
            FileFault::Format { given, write: None } => format!(
                "`format` must be the name of a file format in lowercase, such as {} or {}, not {}",
                text("bam"),
                text("vcf.gz"),
                text(given)
            ),
            FileFault::Ending { given } => format!(
                "`secondary_files` must hold endings of file names, not {}; write {} for `s1.bam.bai` beside `s1.bam`, and {} for `genome.dict` beside `genome.fa`, where `^` drops the ending `.fa`",
                text(given),
                text(".bai"),
                text("^.dict")
            ),
            FileFault::Path { given } if given.contains('*') => format!(
                "`must_contain` must hold the paths of single files and folders, not the pattern {}; name each one, such as {}",
                text(given),
                text("logs/run.txt")
            ),
            FileFault::Path { given } => format!(
                "`must_contain` must hold paths inside the directory, with `/` between the names, such as {}, not {}",
                text("logs/run.txt"),
                text(given)
            ),
            FileFault::Repeated { argument, item } => format!(
                "`{argument}` must hold each item once; {} is given twice",
                text(item)
            ),
            FileFault::Unordered { argument } => {
                format!("`{argument}` must be in the order of the bytes of its items")
            }
        }
    }
}

/// Whether `name` has the form of a format's name: parts of lowercase letters
/// of ASCII, digits, `_`, `+`, and `-`, with a point between them.
fn is_format(name: &str) -> bool {
    name.split('.').all(|part| {
        !part.is_empty()
            && (part.bytes()).all(|b| {
                b.is_ascii_lowercase() || b.is_ascii_digit() || matches!(b, b'_' | b'+' | b'-')
            })
    })
}

/// `name -> name`: the name that r8 uses for the format `name`, also for the
/// format inside a compressed one: `fastq.gz` for `fq.gz`.
pub(crate) fn known_format(name: &str) -> String {
    let of = |n: &str| ALIASES.iter().find(|(a, _)| *a == n).map(|(_, k)| *k);
    match (of(name), name.strip_suffix(".gz").and_then(of)) {
        (Some(known), _) => known.to_string(),
        (None, Some(inner)) => format!("{inner}.gz"),
        (None, None) => name.to_string(),
    }
}

/// The formats whose compressed form `gz` has a name of its own, beside those of
/// [`ALIASES`].
const COMPRESSED: &[&str] = &[
    "bed",
    "bedgraph",
    "broadpeak",
    "csv",
    "gff3",
    "gtf",
    "json",
    "maf",
    "narrowpeak",
    "sam",
    "tar",
    "tsv",
    "txt",
    "vcf",
];

/// `file name -> format`: the format that the ending of `name` states:
/// `vcf.gz` for `calls.vcf.gz`, `fastq.gz` for `r1.fq.gz`, and `gz` for
/// `sample.v2.gz`, whose inner ending is no format that r8 knows. `None` for a
/// name without an ending.
pub(crate) fn format_of_name(name: &str) -> Option<String> {
    let name = name.to_ascii_lowercase();
    let (stem, last) = name.rsplit_once('.').filter(|(stem, _)| !stem.is_empty())?;
    let inner = (stem.rsplit_once('.')).filter(|(s, _)| !s.is_empty() && last.ends_with("gz"));
    let two = inner.map(|(_, inner)| known_format(&format!("{inner}.{last}")));
    let is_known = |two: &String| two.ends_with(".gz") && is_known_text(two);
    let format = two.filter(is_known).unwrap_or_else(|| known_format(last));
    is_format(&format).then_some(format)
}

/// Whether r8 knows `format`, or the format that `format` compresses, by a name of its own.
pub(crate) fn is_known_text(format: &str) -> bool {
    let inner = format.strip_suffix(".gz").unwrap_or(format);
    COMPRESSED.contains(&inner) || ALIASES.iter().any(|(_, known)| *known == inner)
}

/// `(name, ending) -> name`: the name of the secondary file `ending` of the
/// file `name`: `s1.bam.bai` for `.bai` beside `s1.bam`, and `genome.dict` for
/// `^.dict` beside `genome.fa`. Each `^` removes the last ending of the name,
/// and a name without one stays whole.
pub fn secondary_name(name: &str, ending: &str) -> String {
    let added = ending.trim_start_matches('^');
    let mut stem = name;
    for _ in 0..ending.len() - added.len() {
        // The point that begins the name of a hidden file starts no ending.
        stem = (stem.rfind('.').filter(|&at| at > 0)).map_or(stem, |at| &stem[..at]);
    }
    format!("{stem}{added}")
}

/// Whether `format` is a name that r8 uses for a format.
pub(super) fn check_format(format: &str) -> Result<(), FileFault> {
    let name = known_format(&format.trim_start_matches('.').to_ascii_lowercase());
    if name == format && is_format(format) {
        return Ok(());
    }
    Err(FileFault::Format {
        given: format.to_string(),
        write: is_format(&name).then_some(name),
    })
}

/// Whether `ending` is an ending of a file's name, such as `.bai`, after one
/// `^` for each ending of the file's name that it replaces.
fn is_ending(ending: &str) -> bool {
    let names = ending.trim_start_matches('^').strip_prefix('.');
    names.is_some_and(|n| {
        n.split('.').all(|part| !part.is_empty())
            && !n.contains(['/', '\\', '^', '*'])
            && !n.contains(char::is_control)
    })
}

/// Whether `path` names an entry inside a directory: names with `/` between
/// them, none of them empty, `.`, or `..`. `*` and `\`, a pattern and the
/// separator of Windows, are refused.
fn is_inner_path(path: &str) -> bool {
    path.split('/').all(|n| !matches!(n, "" | "." | ".."))
        && !path.contains(['*', '\\'])
        && !path.contains(char::is_control)
}

/// The faults of the list `items` of `argument`, each with its position. Two
/// paths that are one text in the normalization form C of Unicode are one
/// path.
pub(crate) fn list_faults(argument: &'static str, items: &[Box<str>]) -> Vec<(usize, FileFault)> {
    let mut seen = std::collections::HashSet::new();
    let endings = argument == SECONDARY_FILES;
    let mut out: Vec<(usize, FileFault)> = (items.iter().enumerate())
        .filter_map(|(i, item)| {
            let given = item.to_string();
            let fault = match endings {
                true if !is_ending(item) => FileFault::Ending { given },
                false if !is_inner_path(item) => FileFault::Path { given },
                _ if !seen.insert(item.nfc().collect::<String>()) => FileFault::Repeated {
                    argument,
                    item: given,
                },
                _ => return None,
            };
            Some((i, fault))
        })
        .collect();
    if out.is_empty()
        && let Some(i) = items.windows(2).position(|w| w[0] > w[1])
    {
        out.push((i + 1, FileFault::Unordered { argument }));
    }
    out
}

/// The argument of the endings of the files beside a file.
pub(crate) const SECONDARY_FILES: &str = "secondary_files";
/// The argument of the entries that a directory holds.
pub(super) const MUST_CONTAIN: &str = "must_contain";

/// `items` in the order of their UTF-8 bytes, the order of both lists.
pub(crate) fn sorted(mut items: Box<[Box<str>]>) -> Box<[Box<str>]> {
    items.sort_unstable();
    items
}

/// The refusal of a value of the type `ty` of a file or a directory in a host
/// that has no class for one.
pub fn no_value(ty: &FieldType) -> Form {
    let what = match ty {
        FieldType::Directory { .. } => "directory",
        _ => "file",
    };
    Form::new(
        "file_value_not_held",
        format!(
            "R8 cannot hold a {what} as a value; declare the field as a string, and give the path of the {what}"
        ),
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::RSyntax;

    #[test]
    fn a_format_has_one_name() {
        for name in [
            "bam", "vcf.gz", "fastq.gz", "hdf5", "mzml", "tar.gz", "10x_h5",
        ] {
            assert_eq!(check_format(name), Ok(()), "{name}");
        }
        let write = |given: &str| match check_format(given) {
            Err(FileFault::Format { write, .. }) => write,
            other => panic!("{given}: {other:?}"),
        };
        for (given, name) in [
            ("fa", "fasta"),
            ("fq.gz", "fastq.gz"),
            ("vcf.bgz", "vcf.gz"),
            ("BAM", "bam"),
            (".bam", "bam"),
            (".FA.gz", "fasta.gz"),
        ] {
            assert_eq!(write(given).as_deref(), Some(name), "{given}");
        }
        for given in ["", ".", "my format", "vcf..gz", "bam.", "a/b", "é"] {
            assert_eq!(write(given), None, "{given}");
        }
        for (_, known) in ALIASES {
            assert_eq!(check_format(known), Ok(()), "{known}");
        }
    }

    #[test]
    fn endings_and_paths() {
        for x in [".bai", ".tar.gz", "^.dict", "^^.idx"] {
            assert!(is_ending(x), "{x}");
        }
        for x in [
            "", "bai", "^", ".", "..", ".bai.", ".a/b", ".^b", ".*", "s1.bai", ".a\nb",
        ] {
            assert!(!is_ending(x), "{x}");
        }
        for x in [
            "quant.sf",
            "aux_info/meta_info.json",
            ".hidden",
            "a b",
            "..a",
        ] {
            assert!(is_inner_path(x), "{x}");
        }
        for x in [
            "", "/a", "a/", "a//b", ".", "./a", "a/../b", "*.sf", "a\\b", "a\0",
        ] {
            assert!(!is_inner_path(x), "{x}");
        }
    }

    #[test]
    fn a_list_is_a_set_in_the_order_of_its_bytes() {
        let faults = |argument, items: &[&str]| {
            let items: Vec<Box<str>> = items.iter().map(|x| (*x).into()).collect();
            list_faults(argument, &items)
        };
        assert_eq!(faults(SECONDARY_FILES, &[".bai", ".csi", "^.bai"]), vec![]);
        // The letter é as one character and as two.
        let found = faults(MUST_CONTAIN, &["a", "e\u{301}", "\u{e9}"]);
        assert!(matches!(found[..], [(2, FileFault::Repeated { .. })]));
        assert_eq!(
            faults(MUST_CONTAIN, &["b", "a"]),
            vec![(
                1,
                FileFault::Unordered {
                    argument: MUST_CONTAIN
                }
            )]
        );
    }

    #[test]
    fn sentences() {
        let text = |f: FileFault| f.sentence(&RSyntax);
        assert_eq!(
            text(check_format("fa").unwrap_err()),
            "`format` must be \"fasta\", the name of this format in r8, not \"fa\""
        );
        assert_eq!(
            text(check_format("my format").unwrap_err()),
            "`format` must be the name of a file format in lowercase, such as \"bam\" or \"vcf.gz\", not \"my format\""
        );
        let given = || "x*".to_string();
        assert!(text(FileFault::Path { given: given() }).contains("not the pattern \"x*\""));
        assert_eq!(
            text(FileFault::Path { given: "/a".into() }),
            "`must_contain` must hold paths inside the directory, with `/` between the names, such as \"logs/run.txt\", not \"/a\""
        );
    }

    #[test]
    fn a_secondary_file_has_the_name_of_its_ending() {
        for (name, ending, beside) in [
            ("s1.bam", ".bai", "s1.bam.bai"),
            ("genome.fa", "^.dict", "genome.dict"),
            ("genome.fa.gz", "^^.dict", "genome.dict"),
            ("genome", "^.dict", "genome.dict"),
            (".genome", "^.dict", ".genome.dict"),
        ] {
            assert_eq!(secondary_name(name, ending), beside);
        }
    }

    #[test]
    fn the_ending_of_a_name_states_a_format() {
        for (name, want) in [
            ("sorted.bam", Some("bam")),
            ("A.BAM", Some("bam")),
            ("r1.fq.gz", Some("fastq.gz")),
            ("calls.vcf.bgz", Some("vcf.gz")),
            ("counts.tsv.gz", Some("tsv.gz")),
            ("sample.v2.gz", Some("gz")),
            ("photo.jpg", Some("jpeg")),
            (".vcf.gz", Some("gz")),
            ("log", None),
            (".bashrc", None),
            ("log.", None),
            ("a.b c", None),
        ] {
            assert_eq!(format_of_name(name).as_deref(), want, "{name}");
        }
    }
}
