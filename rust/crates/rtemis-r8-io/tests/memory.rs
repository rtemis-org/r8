//! The memory of a read: the bound of the rows, the needs that a read states
//! before each allocation, the columns reserved once, and the refusal
//! `read_memory`.

mod columns;
use columns::Column;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::memory::{MemoryLimit, MemoryRefusal};
use rtemis_r8::problem::RSyntax;
use rtemis_r8_io::memory::{self, Layout, ReadMemory, Source};
use rtemis_r8_io::{
    ColumnSpec, Csv, Kind, Options, ReadError, ReadOptions, Scalar, Stored, read_stored,
};

fn specs(kinds: &[Kind]) -> Vec<ColumnSpec> {
    kinds
        .iter()
        .map(|k| ColumnSpec::new(k.clone()).missing(vec![String::new(), "NA".to_string()]))
        .collect()
}

fn part(need: &rtemis_r8::memory::Need, name: &str) -> u64 {
    need.parts
        .iter()
        .filter(|(n, _)| *n == name)
        .map(|(_, b)| *b)
        .sum()
}

/// The bound counts each line end after the header, a line feed, a carriage
/// return and line feed, or a carriage return alone, and a last line without
/// one; a quoted line feed adds one, so the bound is at least the rows.
#[test]
fn the_rows_are_bounded_by_the_line_ends() {
    let bound = |t: &str| Csv::new(t, Options::default()).unwrap().rows_bound();
    assert_eq!(bound("a,b\n1,2\n3,4\n"), 2);
    assert_eq!(bound("a,b\n1,2\n3,4"), 2);
    assert_eq!(bound("a,b\r\n1,2\r\n3,4\r\n"), 2);
    assert_eq!(bound("a,b\r1,2\r3,4"), 2);
    assert_eq!(bound("a,b\n"), 0);
    assert_eq!(bound("a,b"), 0);
    let quoted = "a,b\n\"x\ny\",2\n";
    let csv = Csv::new(quoted, Options::default()).unwrap();
    let read = csv.read(&specs(&[Kind::Infer, Kind::Infer]), &ReadOptions::default());
    assert_eq!(read.unwrap().rows, 1);
    assert_eq!(csv.rows_bound(), 2);
}

/// Each column is reserved once for the bound of the rows, the inferred ones
/// again at each wider kind, so that no cell is copied to grow a column.
#[test]
fn each_column_is_reserved_once_for_the_rows() {
    let t = "a,b,c,d\n1,1.5,x,2024-01-02\n2,2,y,2024-01-03\n3,3,z,\n";
    let csv = Csv::new(t, Options::default()).unwrap();
    let kinds = [Kind::Infer, Kind::Infer, Kind::Text, Kind::Date];
    let read = csv.read(&specs(&kinds), &ReadOptions::default()).unwrap();
    assert_eq!(read.rows, 3);
    match &read.columns[0] {
        Column::Integer(x) => assert_eq!(x.allocated_bytes(), 3 * 4),
        c => panic!("an integer column: {c:?}"),
    }
    match &read.columns[1] {
        Column::Double(x) => assert_eq!(x.allocated_bytes(), 3 * 8),
        c => panic!("a double column: {c:?}"),
    }
    match &read.columns[3] {
        Column::Date(x) => assert_eq!(x.allocated_bytes(), 3 * 4),
        c => panic!("a date column: {c:?}"),
    }
}

/// The need before the columns: the text that the host holds, the columns at
/// the width of their kinds and an inferred one at 12 bytes a row, the ends of
/// the kept texts, and the texts of the cells at most the text.
#[test]
fn the_need_of_the_columns_follows_from_the_bound() {
    let t = "a,b,c\n1,2,x\n3,4,y\n";
    let csv = Csv::new(t, Options::default()).unwrap();
    let mut s = specs(&[Kind::Integer, Kind::Infer, Kind::Text]);
    let need = csv.need(&s, t.len() as u64);
    assert_eq!(part(&need, memory::TEXT), t.len() as u64);
    assert_eq!(part(&need, memory::COLUMNS), 2 * (4 + 12 + 8));
    assert_eq!(part(&need, memory::TEXTS), t.len() as u64);
    s[2] = s[2].clone().keep_text(true);
    assert_eq!(
        part(&csv.need(&s, 0), memory::COLUMNS),
        2 * (4 + 12 + 8 + 8)
    );
    let numbers = specs(&[Kind::Integer, Kind::Double, Kind::Date]);
    assert_eq!(part(&csv.need(&numbers, 0), memory::TEXTS), 0);
}

/// The need of R's vectors: each vector at R's width, a string of R for each
/// cell of text that is not missing, and the largest, over the columns in
/// order, of the columns not yet freed and the vectors built so far.
#[test]
fn the_need_of_the_result_counts_the_hosts_vectors() {
    let t = "a,b\n1,xy\n2,\n3,xyz\n";
    let csv = Csv::new(t, Options::default()).unwrap();
    let s = specs(&[Kind::Integer, Kind::Text]);
    let read = csv.read(&s, &ReadOptions::default()).unwrap();
    let need = read.result_need(Layout::R);
    // The peak is at the column of text: its 3 offsets, 5 bytes, and a byte
    // of bits held, the
    // integers freed, and both vectors with the strings built.
    assert_eq!(part(&need, memory::COLUMNS), 24 + 5 + 1);
    assert_eq!(part(&need, memory::VECTORS), 12 + 24);
    assert_eq!(
        part(&need, memory::STRINGS),
        memory::r_string_bytes(2) + memory::r_string_bytes(3)
    );
    let arrow = read.result_need(Layout::Arrow);
    assert_eq!(part(&arrow, memory::STRINGS), 5);
}

/// A need above the limit before the columns is `read_memory`, which names the
/// file as the call gave it, the need by part, and the bound of the rows.
#[test]
fn a_read_above_the_limit_is_refused() {
    let t = "a,b\n1,2\n3,4\n";
    let csv = Csv::new(t, Options::default()).unwrap();
    let s = specs(&[Kind::Infer, Kind::Infer]);
    let mut m = ReadMemory::new(
        MemoryLimit::Bytes(20),
        "R8::read_table",
        "a/x.csv",
        Source::File,
    );
    let r = m
        .admit(&csv.need(&s, t.len() as u64), csv.rows_bound(), 2)
        .unwrap_err();
    let d = Diagnostic::refusal(&*r, &RSyntax);
    assert_eq!(d.code, "read_memory");
    assert_eq!(
        d.headline,
        "The read of `a/x.csv` needs about 72 B of memory, more than the 20 B that the setting \"memory_limit\" admits."
    );
    assert_eq!(
        d.received.unwrap().text.unwrap(),
        "about 72 B: 48 B for the columns, 12 B for the text of the file, and 12 B for the texts of the cells; the file `a/x.csv` of at most 2 rows and 2 columns"
    );
}

/// The bytes for the texts of the cells in the refusal of a read of `t` whose other parts
/// the limit admits; `None` where the read is admitted.
fn texts_refused(t: &str, specs: &[ColumnSpec]) -> Option<u64> {
    let csv = Csv::new(t, Options::default()).unwrap();
    let held = t.len() as u64;
    let others = held + memory::columns_bytes(specs, csv.rows_bound());
    let limit = MemoryLimit::Bytes(others);
    let mut m = ReadMemory::new(limit, "R8::read_table", "x.csv", Source::File);
    let refused = csv.admit(specs, held, &mut m).err()?;
    let MemoryRefusal::Over { need, .. } = &refused.memory else {
        panic!("a refusal of the limit: {refused:?}")
    };
    Some(part(need, memory::TEXTS))
}

/// Where the limit refuses the size of the file for the texts of the cells, the cells
/// themselves are counted: a column of numbers builds no text, and a column that becomes
/// text at its last cell builds one for each cell. No count is below the texts that the
/// read builds.
#[test]
fn the_texts_of_the_cells_are_counted_where_the_limit_refuses_the_file() {
    let infer = specs(&[Kind::Infer, Kind::Infer]);
    let table = |cell: &dyn Fn(usize) -> String| -> String {
        let row = |i| format!("{i},{}\n", cell(i));
        std::iter::once("a,b\n".to_string())
            .chain((0..100).map(row))
            .collect()
    };
    let numbers = table(&|i| match i % 3 {
        0 => format!("{i}.25"),
        1 => String::new(),
        _ => "NA".to_string(),
    });
    assert_eq!(texts_refused(&numbers, &infer), None);
    let late = table(&|i| {
        if i < 99 {
            format!("{i}")
        } else {
            "x".to_string()
        }
    });
    let texts = "a,b\n".to_string() + &"some text,another\n".repeat(100);
    // Each of these cells makes a column of numbers one of text.
    let cells = [
        "007",
        "\"\"",
        "\"NA\"",
        "1e999x",
        "99999999999999999999",
        "2024-01-02",
    ];
    let made = cells.map(|last| table(&|i| if i < 99 { format!("{i}") } else { last.into() }));
    let mut kept = infer.clone();
    kept[1] = kept[1].clone().keep_text(true);
    let smart = specs(&[Kind::Smart, Kind::Smart]);
    let declared = specs(&[Kind::Integer, Kind::Text]);
    let mut recoded = declared.clone();
    recoded[1] = recoded[1]
        .clone()
        .recode([("5", Scalar::Text("five".into()))]);
    for t in [&late, &texts].into_iter().chain(&made) {
        for specs in [&infer, &kept, &recoded, &smart, &declared] {
            let csv = Csv::new(t, Options::default()).unwrap();
            let read = csv.read(specs, &ReadOptions::default());
            // A read whose cells do not all read gives the texts that it built.
            let read = read.unwrap_or_else(|e| e.into_columns().unwrap());
            let built: u64 = (0..2)
                .filter_map(|k| read.texts_of(k))
                .map(|x| x.byte_lens().flatten().sum::<u64>())
                .sum();
            let counted = texts_refused(t, specs).unwrap_or(0);
            assert!(counted >= built, "{counted} for {built} in {t:?}");
            assert!(counted <= t.len() as u64);
        }
    }
    // The digits of 0 to 98 and `x`, 189 bytes, whose memory doubles as it grows beside
    // the earlier bytes; the column of numbers counts none.
    assert_eq!(texts_refused(&late, &infer), Some(3 * 189));
}

/// The cells are not counted where the limit admits the size of the file for their texts:
/// the need that the message `memory_share` states holds the size of the file, and one byte
/// less counts the cells, of which none is a text.
#[test]
fn the_cells_are_not_counted_where_the_limit_admits_the_file() {
    let t = "a,b\n".to_string() + &"1,2\n".repeat(50);
    let csv = Csv::new(&t, Options::default()).unwrap();
    let specs = specs(&[Kind::Infer, Kind::Infer]);
    let held = t.len() as u64;
    let most = csv.need(&specs, held).total();
    let texts = |limit: u64| {
        let limit = MemoryLimit::Bytes(limit);
        let mut m = ReadMemory::new(limit, "R8::read_table", "x.csv", Source::File);
        csv.admit(&specs, held, &mut m).unwrap();
        part(&m.share().unwrap().need, memory::TEXTS)
    };
    assert_eq!(texts(most), held);
    assert_eq!(texts(most - 1), 0);
}

/// A column that the allocator refuses ends the read with the refusal of the
/// part, which the host raises as `read_memory`.
#[test]
fn a_refused_allocation_ends_the_read() {
    let s = specs(&[Kind::Integer]);
    let e = read_stored(
        &s,
        1 << 50,
        |_| std::iter::empty::<Stored<'static>>(),
        |_| Kind::Integer,
        &ReadOptions::default(),
    )
    .unwrap_err();
    let ReadError::Memory(e @ MemoryRefusal::Failed { part, .. }) = &e else {
        panic!("a refused allocation: {e}")
    };
    assert_eq!(*part, memory::COLUMNS);
    let m = ReadMemory::new(
        MemoryLimit::Available,
        "R8::read_table",
        "x.csv",
        Source::File,
    );
    let d = Diagnostic::refusal(&m.refused(e.clone(), 1 << 50, 1), &RSyntax);
    assert_eq!(d.code, "read_memory");
    assert!(
        d.headline
            .starts_with("`r8read_table()` ran out of memory: it needed at least ")
    );
}

#[cfg(feature = "parquet")]
mod parquet {
    use super::*;
    use rtemis_r8_io::parquet::{Parquet, ParquetError};

    fn fixture(name: &str) -> String {
        format!("{}/tests/fixtures/{name}", env!("CARGO_MANIFEST_DIR"))
    }

    /// A Parquet file's stored cells are counted from its metadata before they
    /// are read; a need above the limit is `read_memory`.
    #[test]
    fn a_parquet_read_states_its_need_from_the_metadata() {
        let p = Parquet::open(&fixture("arrow_snappy.parquet")).unwrap();
        let stored = p.stored_need();
        assert!(part(&stored, memory::STORED) >= p.rows() * 8);
        let s = vec![ColumnSpec::new(Kind::Infer); p.header().len()];
        let mut m = ReadMemory::new(
            MemoryLimit::Bytes(1),
            "R8::read_table",
            "f.parquet",
            Source::File,
        );
        let Err(ReadError::Parquet(ParquetError::Memory(r))) =
            p.read_within(&s, &ReadOptions::default(), &mut m)
        else {
            panic!("a refusal of memory")
        };
        let d = Diagnostic::refusal(&*r, &RSyntax);
        assert_eq!(d.code, "read_memory");
        assert!(
            d.received
                .unwrap()
                .text
                .unwrap()
                .contains("for the stored cells")
        );
        let mut m = ReadMemory::new(
            MemoryLimit::Unlimited,
            "R8::read_table",
            "f.parquet",
            Source::File,
        );
        let read = p.read_within(&s, &ReadOptions::default(), &mut m).unwrap();
        assert_eq!(read.rows, p.rows());
    }

    /// A read holds the stored cells of one column at a time, so that it runs under a
    /// limit that the stored cells of all its columns exceed. The texts of a column are
    /// admitted once it is read, and refused by what they need.
    #[test]
    fn a_parquet_read_holds_the_stored_cells_of_one_column() {
        let path = &fixture("arrow_snappy.parquet");
        let p = Parquet::open(path).unwrap();
        let specs = vec![ColumnSpec::new(Kind::Infer); p.header().len()];
        let columns = memory::columns_bytes(&specs, p.rows());
        let read = |limit: u64| {
            let limit = MemoryLimit::Bytes(limit);
            let mut m = ReadMemory::new(limit, "R8::read_table", "f.parquet", Source::File);
            p.read_within(&specs, &ReadOptions::default(), &mut m)
        };
        let of_all: u64 = p
            .header()
            .iter()
            .map(|name| Parquet::open_columns(path, Some(std::slice::from_ref(name))).unwrap())
            .map(|p| p.stored_need().total())
            .sum();
        let whole = read(of_all + columns).unwrap();
        assert_eq!(whole.columns.len(), specs.len());
        let Err(ReadError::Parquet(ParquetError::Memory(r))) =
            read(p.stored_need().total() + columns)
        else {
            panic!("a refusal of memory for the texts")
        };
        let d = Diagnostic::refusal(&*r, &RSyntax);
        // The refusal is worded as the one before the first column.
        let Err(ReadError::Parquet(ParquetError::Memory(first))) = read(1) else {
            panic!("a refusal of memory before the first column")
        };
        let first = Diagnostic::refusal(&*first, &RSyntax);
        let words = |d: &Diagnostic| -> Vec<String> {
            let words = d.headline.split_whitespace().map(str::to_string);
            let is_word = |w: &String| !w.starts_with(|c: char| c.is_ascii_digit());
            let is_unit = |w: &String| ["B", "KiB"].contains(&w.as_str());
            words.filter(|w| is_word(w) && !is_unit(w)).collect()
        };
        assert_eq!((&d.code, words(&d)), (&first.code, words(&first)));
        let text = d.received.unwrap().text.unwrap();
        assert!(text.contains("for the texts of the cells"), "{text}");
    }
}
