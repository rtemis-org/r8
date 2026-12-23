//! The descriptor that a read of a table file takes: its place, the arguments
//! that a read by it refuses, and how it reads the cells.
//!
//! spec: R8/r8d#the-descriptor

use rtemis_r8::diagnostic::Received;
use rtemis_r8::r8d::Found;

use crate::format::Format;
use crate::records::IoRefusal;

/// The argument `descriptor` of a read.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DescriptorChoice<'a> {
    /// The descriptor that the file has, where it has one: `TRUE`.
    Own,
    /// No descriptor; the read takes the cells alone: `FALSE`.
    Ignored,
    /// The descriptor of the `.r8h` file at a path.
    File(&'a str),
}

/// Where a read looks for a descriptor.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DescriptorPlace {
    /// A `.r8h` file.
    File {
        /// Its path.
        path: String,
        /// Whether the call names the file, so that a read without it is
        /// refused (`file_missing`); otherwise the read takes the cells alone.
        named: bool,
    },
    /// The key `r8` of the Parquet file of the cells.
    Key,
}

/// The path of the `.r8h` file beside the file `path`.
pub fn path_beside(path: &str) -> String {
    format!("{path}.r8h")
}

/// Where a read of the file `path` of `format` looks for its descriptor, or
/// `None` for a read of the cells alone. A path given is always that of a
/// `.r8h` file; the file's own descriptor is the key `r8` of a Parquet file and
/// the `.r8h` file beside a CSV or TSV file.
///
/// The host looks at the disk: this function opens nothing, so that a host
/// without files decides the same way.
/// spec: R8/r8d#the-descriptor
pub fn descriptor_place(
    path: &str,
    format: Format,
    choice: DescriptorChoice<'_>,
) -> Option<DescriptorPlace> {
    match (choice, format) {
        (DescriptorChoice::Ignored, _) => None,
        (DescriptorChoice::File(d), _) => Some(DescriptorPlace::File {
            path: d.to_string(),
            named: true,
        }),
        (DescriptorChoice::Own, Format::Parquet) => Some(DescriptorPlace::Key),
        (DescriptorChoice::Own, Format::Csv | Format::Tsv) => Some(DescriptorPlace::File {
            path: path_beside(path),
            named: false,
        }),
    }
}

/// The arguments of a read that state how the cells read, which a read by a
/// descriptor refuses, in the order in which it names the first one.
pub const CELL_ARGUMENTS: [&str; 13] = [
    "infer_types",
    "na_strings",
    "na_strings_in",
    "na_quoted",
    "recode_in",
    "limits",
    "limits_in",
    "categorical_text_max_levels",
    "categorical_integer_max_levels",
    "keep_text_in",
    "delimiter",
    "encoding",
    "time_zone",
];

/// The refusal of the first of [`CELL_ARGUMENTS`] among `given`, the names of
/// the arguments that the call states, in a read of `file` by the descriptor
/// `found` (`descriptor_option`); `None` where the call states none of them.
/// `received` describes the argument of the name it takes.
pub fn refused_argument(
    given: &[&str],
    file: &str,
    found: Found<'_>,
    received: &dyn Fn(&str) -> Received,
) -> Option<IoRefusal> {
    let argument = CELL_ARGUMENTS.into_iter().find(|a| given.contains(a))?;
    Some(IoRefusal::DescriptorOption {
        argument: argument.to_string(),
        file: file.to_string(),
        descriptor: found.citation(),
        received: received(argument),
    })
}

/// How a read by a descriptor takes the cells, as a write of the table writes
/// them ([`crate::write()`], the module `parquet`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DescribedCells {
    /// The texts of a missing cell.
    pub missing: [&'static str; 2],
    /// Whether a quoted cell of such a text is missing
    /// ([`crate::ReadOptions::na_quoted`]): a CSV or TSV file quotes a text
    /// that reads as a missing cell, and a Parquet file has nulls and no quotes.
    pub na_quoted: bool,
    /// The cells that do not read that the read lists for each column
    /// ([`crate::ReadOptions::limit`]): one tells that the column differs from
    /// the descriptor.
    pub limit: usize,
}

impl DescribedCells {
    /// Of a file of `format`.
    pub fn of(format: Format) -> DescribedCells {
        DescribedCells {
            missing: ["", "NA"],
            na_quoted: format == Format::Parquet,
            limit: 1,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rtemis_r8::diagnostic::Refusal;
    use rtemis_r8::problem::Neutral;

    #[test]
    fn a_choice_and_a_format_give_the_place() {
        let file = |path: &str, named| {
            Some(DescriptorPlace::File {
                path: path.to_string(),
                named,
            })
        };
        let given = DescriptorChoice::File("d/x.r8h");
        for f in Format::ALL {
            assert_eq!(descriptor_place("v", f, DescriptorChoice::Ignored), None);
            assert_eq!(descriptor_place("v", f, given), file("d/x.r8h", true));
        }
        let own = |path, f| descriptor_place(path, f, DescriptorChoice::Own);
        assert_eq!(own("v.csv", Format::Csv), file("v.csv.r8h", false));
        assert_eq!(own("v.tsv", Format::Tsv), file("v.tsv.r8h", false));
        assert_eq!(
            own("v.parquet", Format::Parquet),
            Some(DescriptorPlace::Key)
        );
    }

    #[test]
    fn a_read_by_a_descriptor_refuses_the_first_argument_of_the_cells() {
        let refused = |given: &[&str], found| {
            refused_argument(given, "v.parquet", found, &crate::records::text)
        };
        assert_eq!(refused(&["file", "type", "verbosity"], Found::Key), None);
        let r = refused(&["time_zone", "type", "limits"], Found::Key).unwrap();
        assert_eq!(r.code(), "descriptor_option");
        assert_eq!(r.received(&Neutral), crate::records::text("limits"));
        assert!(
            r.headline(&Neutral)
                .contains("the descriptor in its key `r8`")
        );
        let r = refused(&["encoding"], Found::File("x.r8h")).unwrap();
        assert!(r.headline(&Neutral).contains("its descriptor `x.r8h`"));
    }
}
