//! The write of a table to a file, in the place of its target.

use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8::diagnostic::{Diagnostic, Object, Received};
use rtemis_r8_io::Cells;
use rtemis_r8_io::descriptor::path_beside;
use rtemis_r8_io::records::IoRefusal;

#[cfg(feature = "parquet")]
use super::parquet::parquet_cells;
#[cfg(not(feature = "parquet"))]
use super::parquet_left_out::parquet_cells;
use super::vectors::Vector;
use crate::diagnostic::record_r;
use crate::interrupt::interruptible_if;

/// Writes columns as a delimited file to `to`.
///
/// `columns` holds the columns by name; `delimiter` is the byte between two
/// cells. The outer error is R's; the inner one, why the file is not written.
fn delimited_cells(
    columns: &List,
    to: &mut dyn std::io::Write,
    delimiter: i32,
) -> Result<std::result::Result<(), String>> {
    let names: Vec<String> = columns.iter().map(|(k, _)| k.to_string()).collect();
    let names: Vec<&str> = names.iter().map(String::as_str).collect();
    let held: Vec<Robj> = columns.values().collect();
    let vectors = held.iter().map(Vector::of).collect::<Result<Vec<_>>>()?;
    let cells: Vec<&dyn Cells> = vectors.iter().map(|v| v as &dyn Cells).collect();
    let rows = held.first().map_or(0, |c| c.len());
    let delimiter = u8::try_from(delimiter).unwrap_or(b',');
    Ok(rtemis_r8_io::write(to, &names, &cells, rows, delimiter).map_err(|e| e.to_string()))
}

/// The targets of a write of a table to `path`: `path`, and with a
/// descriptor beside a CSV or TSV file, `<path>.r8h`.
fn write_targets(path: &str, beside: bool) -> Vec<std::path::PathBuf> {
    let mut targets = vec![std::path::PathBuf::from(path)];
    if beside {
        targets.push(std::path::PathBuf::from(path_beside(path)));
    }
    targets
}

/// The record of a write of a table that does not write a file
/// (`rtemis_r8::file::NotWritten`), each target named as the call gave
/// `label`, `<label>.r8h` for the descriptor beside it; `cells`, where the
/// write placed the file of the cells before the failure, which the record
/// states.
fn not_written_record(
    e: &rtemis_r8::file::WriteError,
    path: &str,
    label: &str,
    cells: bool,
) -> List {
    let n = rtemis_r8::file::NotWritten::of(e, |p| {
        if p == std::path::Path::new(path) {
            label.to_string()
        } else {
            path_beside(label)
        }
    });
    record_r(&n.record(cells.then_some(label), &rtemis_r8::problem::RSyntax))
}

/// Checks a write of a table before any work: the table has a column
/// (`IoRefusal::of_columns()`) and no sensitive one
/// (`IoRefusal::of_sensitive()`), and the targets take a file
/// (`rtemis_r8::file::check()`): `path`, and with a descriptor beside a CSV or
/// TSV file, `<path>.r8h`. A target that exists without `overwrite` is
/// refused (`file_exists`), with every such file, and so is a directory
/// (`file_not_written`).
///
/// @param x The table.
/// @param columns Integer: The number of its columns.
/// @param path Character: The file.
/// @param label Character: The file as the call gave it, which a refusal
///   names.
/// @param beside Logical: Whether the write writes a descriptor beside the
///   file, `<path>.r8h`.
/// @param overwrite Logical: Whether the write replaces the files that exist.
/// @return `NULL`, or the record as a list, which `r8_raise()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn write_table_check(
    x: Robj,
    columns: i32,
    path: &str,
    label: &str,
    beside: bool,
    overwrite: bool,
) -> Result<Robj> {
    let received = || crate::diagnostic::received_of(unsafe { x.get() });
    let sensitive = crate::value::sensitive_columns(unsafe { x.get() });
    let n = columns as usize;
    let refusal = IoRefusal::of_columns(n, received)
        .or_else(|| IoRefusal::of_sensitive(sensitive, n, received));
    if let Some(r) = refusal {
        let refused = Diagnostic::refusal(&r, &rtemis_r8::problem::RSyntax);
        return Ok(record_r(&refused).into());
    }
    let targets = write_targets(path, beside);
    let targets: Vec<&std::path::Path> = targets.iter().map(|p| p.as_path()).collect();
    Ok(match rtemis_r8::file::check(&targets, overwrite) {
        Ok(()) => ().into(),
        Err(e) => not_written_record(&e, path, label, false).into(),
    })
}

/// Writes the columns of a table as the file `path` in its format, with the
/// table's descriptor where `descriptor` holds one, through a new file in the
/// directory of each file written, which then takes its place
/// (`rtemis_r8::file::Replacement`), and words the message of the write
/// (`rtemis_r8::file::write_message()`). The check of the targets refuses a
/// file that exists, the `.r8h` file of a descriptor beside a CSV or TSV file
/// included, without `overwrite` (`file_exists`), before anything is written;
/// the new files take their places once both are written, the cells first, so
/// that a write that fails before the places leaves every target as it was,
/// and the record of a place of the descriptor that fails states that the
/// cells are written. A write of a CSV or TSV file without a descriptor keeps
/// the `.r8h` file beside it, and states it
/// (`rtemis_r8_io::message::descriptor_kept()`).
///
/// @param columns List: The columns by name, of UTF-8.
/// @param path Character: The file.
/// @param label Character: The file as the call gave it, which the message and
///   a refusal name.
/// @param format Character \{"csv", "tsv", "parquet"\}: The format.
/// @param delimiter Integer: The byte between two cells of a CSV or TSV file.
/// @param descriptor The table's descriptor, or `NULL`: a raw vector, the
///   bytes of the `.r8h` file beside a CSV or TSV file, or a character, its
///   base64 text, which a Parquet file holds under the key `r8`.
/// @param overwrite Logical: Whether the write replaces the files that exist.
/// @return `list(message = <file_written record>, kept = <descriptor_kept
///   record or NULL>)`, `kept` of a `.r8h` file that is kept beside the file; or
///   `list(record = <list>)`, the record of a file that is not written:
///   `file_exists`, or `file_not_written`.
/// @keywords internal
/// @noRd
#[extendr]
fn write_table_file(
    columns: List,
    path: &str,
    label: &str,
    format: &str,
    delimiter: i32,
    descriptor: Robj,
    overwrite: bool,
) -> Result<Robj> {
    use rtemis_r8::file::{DescriptorWritten, Replacement, WriteError};
    use std::io::Write;
    use std::path::Path;
    let parquet = format == "parquet";
    let key = descriptor.as_str().map(str::to_string);
    let bytes = descriptor.as_raw_slice().map(<[u8]>::to_vec);
    let r8h = path_beside(path);
    let r8h_label = path_beside(label);
    let target = Path::new(path);
    let refused = |e: &WriteError, cells: bool| -> Robj {
        list!(record = not_written_record(e, path, label, cells)).into()
    };
    let targets = write_targets(path, bytes.is_some());
    let targets: Vec<&Path> = targets.iter().map(|p| p.as_path()).collect();
    if let Err(e) = rtemis_r8::file::check(&targets, overwrite) {
        return Ok(refused(&e, false));
    }
    #[cfg(not(feature = "parquet"))]
    if parquet {
        return Ok(super::parquet_left_out::not_written(label));
    }
    interruptible_if(true, move || {
        let (file, cells) = match Replacement::open(target, overwrite) {
            Ok(r) => r,
            Err(e) => return Ok(refused(&e, false)),
        };
        let mut out = std::io::BufWriter::new(file);
        let written = if parquet {
            let keys: Vec<(&str, &str)> = key.iter().map(|k| ("r8", k.as_str())).collect();
            parquet_cells(&columns, &mut out, &keys)?
        } else {
            delimited_cells(&columns, &mut out, delimiter)?
        };
        let written = written.and_then(|()| out.flush().map_err(|e| e.to_string()));
        drop(out);
        if let Err(why) = written {
            return Ok(refused(&WriteError::Io(target.to_path_buf(), why), false));
        }
        let beside = match &bytes {
            Some(b) => {
                let r = Path::new(&r8h);
                let (mut f, new) = match Replacement::open_beside(r, target, overwrite) {
                    Ok(o) => o,
                    Err(e) => return Ok(refused(&e, false)),
                };
                if let Err(e) = f.write_all(b) {
                    return Ok(refused(
                        &WriteError::Io(r.to_path_buf(), e.to_string()),
                        false,
                    ));
                }
                drop(f);
                Some(new)
            }
            None => None,
        };
        let size = match cells.place() {
            Ok(n) => n,
            Err(e) => return Ok(refused(&e, false)),
        };
        let descriptor = match beside {
            Some(new) => match new.place() {
                Ok(n) => Some(DescriptorWritten::File(&r8h_label, n)),
                Err(e) => return Ok(refused(&e, true)),
            },
            None if key.is_some() => Some(DescriptorWritten::Key),
            None => None,
        };
        let rows = columns.values().next().map_or(0, |c| c.len()) as u64;
        let what = Received {
            rows: Some(rows),
            columns: Some(columns.len() as u64),
            ..Received::of(Object::Table)
        };
        let message = rtemis_r8::file::write_message(
            label,
            &what,
            format,
            size,
            descriptor,
            &rtemis_r8::problem::RSyntax,
        );
        let left = descriptor.is_none() && Path::new(&r8h).exists();
        let kept: Robj = match rtemis_r8_io::format::Format::from_name(format) {
            Some(f) if left && !parquet => {
                let caller = "R8::write_table";
                record_r(&rtemis_r8_io::message::descriptor_kept(
                    label, &r8h_label, caller, f,
                ))
                .into()
            }
            _ => ().into(),
        };
        Ok(list!(message = record_r(&message), kept = kept).into())
    })
}

extendr_module! {
    mod write;
    fn write_table_check;
    fn write_table_file;
}
