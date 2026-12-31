use std::path::PathBuf;

use rtemis_r8::civil::Zone;
use rtemis_r8::table::owned::OwnedColumn;

use super::*;
use crate::missing_double;
use crate::read::Scalar;

/// A Parquet file of the test `name`, which its drop removes.
struct Written(PathBuf);

impl Written {
    /// A file of `columns`, of 12 rows in groups of 4.
    fn new(name: &str, columns: &[(&str, Column<'_>)]) -> Written {
        let of = std::process::id();
        let path = std::env::temp_dir().join(format!("r8-groups-{name}-{of}.parquet"));
        let (names, cells): (Vec<&str>, Vec<Column<'_>>) =
            columns.iter().map(|(name, c)| (*name, again(c))).unzip();
        let to = File::create(&path).unwrap();
        write_groups(to, &names, &cells, 12, &[], 4).unwrap();
        Written(path)
    }

    fn open(&self) -> Parquet {
        Parquet::open(self.0.to_str().unwrap()).unwrap()
    }

    /// Overwrites the pages of the column `k` in the row group `group`.
    fn damage(&self, group: usize, k: usize) {
        let (start, length) = self
            .open()
            .reader
            .metadata()
            .row_group(group)
            .column(k)
            .byte_range();
        let mut bytes = std::fs::read(&self.0).unwrap();
        bytes[start as usize..(start + length) as usize].fill(0xFF);
        std::fs::write(&self.0, bytes).unwrap();
    }
}

impl Drop for Written {
    fn drop(&mut self) {
        let _ = std::fs::remove_file(&self.0);
    }
}

fn again<'a>(c: &Column<'a>) -> Column<'a> {
    match *c {
        Column::Logical(x) => Column::Logical(x),
        Column::Integer(x) => Column::Integer(x),
        Column::Double(x) => Column::Double(x),
        Column::Text(x) => Column::Text(x),
        Column::Factor { codes, levels } => Column::Factor { codes, levels },
        Column::Date(x) => Column::Date(x),
        Column::DateTime(x) => Column::DateTime(x),
        Column::Civil(x) => Column::Civil(x),
    }
}

struct Texts(&'static [Option<&'static str>]);

impl TextCells for Texts {
    fn text(&self, i: usize) -> Option<&str> {
        self.0[i]
    }
}

fn kept(rows: &[u64]) -> RowsKept {
    let mut kept = RowsKept::none(12);
    rows.iter().for_each(|r| kept.keep(*r));
    kept
}

fn read(
    p: &Parquet,
    specs: &[ColumnSpec],
    options: &ReadOptions,
    kept: Option<&RowsKept>,
) -> Result<ColumnsRead, ReadError> {
    let mut memory = ReadMemory::new(MemoryLimit::Unlimited, "R8::read_table", "", Source::File);
    p.read_rows_within(specs, options, &mut memory, kept)
}

const NA: i32 = MISSING_INTEGER;
const DAY: i64 = 86_400_000_000;

/// The choices of rows of a file of three groups of 4: none, every one, those of one
/// group, and some of each.
const CHOICES: [&[u64]; 7] = [
    &[],
    &[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11],
    &[0, 1, 2, 3],
    &[4, 5, 6, 7],
    &[9],
    &[3, 4, 11],
    &[0, 2, 5, 8, 10],
];

/// A read of some rows is the whole read cut to them, for each type and each way that a
/// column's kind follows from its cells.
#[test]
fn a_read_of_some_rows_is_the_whole_read_cut_to_them() {
    let nan = f64::NAN;
    let na = missing_double();
    let logical = [1, 0, NA, 1, NA, NA, NA, NA, 0, 0, 1, 1];
    let integer = [1, 2, 3, NA, 5, 6, 7, 8, NA, NA, NA, NA];
    let double = [0.5, nan, na, 1.0, 2.0, 3.0, 4.0, 5.0, na, na, nan, 6.0];
    let text = Texts(&[
        Some("1"),
        Some("2"),
        None,
        Some("3"),
        Some("4"),
        Some("5"),
        Some("6"),
        Some("7"),
        Some("8"),
        Some("9.5"),
        Some("NA"),
        Some(""),
    ]);
    let mixed = Texts(&[
        Some("1"),
        Some("2"),
        None,
        Some("3"),
        Some("4"),
        Some("5"),
        Some("6"),
        Some("7"),
        Some("8"),
        Some("9"),
        Some("ten"),
        Some("<11"),
    ]);
    let few = Texts(&[
        Some("a"),
        Some("a"),
        Some("a"),
        Some("a"),
        Some("b"),
        Some("b"),
        Some("b"),
        Some("b"),
        Some("b"),
        Some("a"),
        None,
        None,
    ]);
    let date = [0, 1, 2, NA, 4, 5, 6, 7, 8, 9, 10, 11];
    let instant = [0, DAY, MISSING_DATETIME, 3, 4, 5, 6, 7, 8, 9, 10, 11];
    // Instants of which the last group holds one beyond the range of the type.
    let beyond = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, i64::MAX];
    let columns = [
        ("logical", Column::Logical(&logical)),
        ("integer", Column::Integer(&integer)),
        ("double", Column::Double(&double)),
        ("text", Column::Text(&text)),
        ("mixed", Column::Text(&mixed)),
        ("few", Column::Text(&few)),
        ("date", Column::Date(&date)),
        ("instant", Column::DateTime(&instant)),
        ("civil", Column::Civil(&instant)),
        ("beyond", Column::DateTime(&beyond)),
    ];
    let file = Written::new("each", &columns);
    let p = file.open();
    let zone = Zone::from_name("Europe/Athens").unwrap();
    let options = [
        ReadOptions::default(),
        ReadOptions::default().zone(Some(zone)),
        ReadOptions::default().categoricals(Categoricals::new(5, 5)),
    ];
    let spec = |kind: Kind| {
        ColumnSpec::new(kind)
            .declared(false)
            .missing(vec![String::new(), "NA".to_string()])
    };
    let infer_texts = spec(Kind::Infer).infer_texts(true);
    let open = |ordered| spec(Kind::FactorOpen { ordered }).declared(true);
    let specs = [
        spec(Kind::Infer),
        spec(Kind::Smart),
        infer_texts,
        spec(Kind::Infer).keep_text(true),
        spec(Kind::Text).declared(true).keep_text(true),
        open(false),
        spec(Kind::Infer).declared(true),
        spec(Kind::Smart).recode(vec![("1".to_string(), Scalar::Integer(4))]),
    ];
    let mut compared = 0;
    for (o, options) in options.iter().enumerate() {
        for (s, spec) in specs.iter().enumerate() {
            for k in 0..columns.len() {
                let name = columns[k].0;
                let one = [name.to_string()];
                let path = file.0.to_str().unwrap();
                let one = Parquet::open_columns(path, Some(&one)).unwrap();
                let spec = std::slice::from_ref(spec);
                // A cell that no read takes, whose parts have a test of their own, or an
                // argument that the column does not take.
                let whole = match read(&one, spec, options, None) {
                    Ok(read) => read,
                    Err(ReadError::Incomplete(_) | ReadError::Argument(_)) => continue,
                    Err(e) => panic!("{name}, {o}, {s}: {e}"),
                };
                for rows in CHOICES {
                    let at = format!("{name}, options {o}, spec {s}, rows {rows:?}");
                    let kept = kept(rows);
                    let part = read(&one, spec, options, Some(&kept)).expect(&at);
                    let places: Vec<u32> = rows.iter().map(|r| *r as u32).collect();
                    let cut = |c: &OwnedColumn| c.take(&places).unwrap();
                    assert_eq!(part.rows, rows.len() as u64, "{at}");
                    let shown = |c: &OwnedColumn| format!("{:?} {c:?}", c.stored_type());
                    let columns = whole.columns.iter().map(cut);
                    let columns: Vec<String> = columns.map(|c| shown(&c)).collect();
                    let parts: Vec<String> = part.columns.iter().map(shown).collect();
                    assert_eq!(parts, columns, "{at}");
                    let texts = |read: &ColumnsRead| -> Vec<OwnedColumn> {
                        let texts = read.texts.iter().map(|(_, t)| t.clone());
                        texts.map(OwnedColumn::Character).collect()
                    };
                    let whole_texts: Vec<_> = texts(&whole).iter().map(cut).collect();
                    assert_eq!(texts(&part), whole_texts, "{at}");
                    assert!(
                        part.replaced.iter().all(|r| rows.contains(&r.first_row)),
                        "{at}"
                    );
                    assert_eq!(part.categoricals, whole.categoricals, "{at}");
                    compared += 1;
                }
            }
        }
    }
    assert!(compared > 1_000, "{compared} reads compared");
    assert_eq!(p.rows(), 12);
}

/// Whole numbers of 64 bits: the type of the whole column, from the statistics where
/// they put every value in the range of an integer, and otherwise from every cell.
#[test]
fn whole_numbers_have_the_type_of_the_whole_column() {
    let path = std::env::temp_dir().join(format!("r8-groups-long-{}.parquet", std::process::id()));
    let write = |cells: [i64; 12], statistics: bool| {
        use parquet::file::properties::EnabledStatistics;
        let field = Type::primitive_type_builder("x", PhysicalType::INT64)
            .with_repetition(Repetition::REQUIRED)
            .build();
        let schema = Type::group_type_builder("schema")
            .with_fields(vec![Arc::new(field.unwrap())])
            .build();
        let enabled = match statistics {
            true => EnabledStatistics::Chunk,
            false => EnabledStatistics::None,
        };
        let props = WriterProperties::builder().set_statistics_enabled(enabled);
        let to = File::create(&path).unwrap();
        let schema = Arc::new(schema.unwrap());
        let mut w = SerializedFileWriter::new(to, schema, Arc::new(props.build())).unwrap();
        for cells in cells.chunks(4) {
            let mut group = w.next_row_group().unwrap();
            let mut column = group.next_column().unwrap().unwrap();
            let ColumnWriter::Int64ColumnWriter(to) = column.untyped() else {
                panic!("a column of INT64")
            };
            to.write_batch(cells, None, None).unwrap();
            column.close().unwrap();
            group.close().unwrap();
        }
        w.close().unwrap();
        Written(path.clone())
    };
    let small = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12];
    let mut large = small;
    large[11] = 1 << 40;
    let mut larger = small;
    larger[11] = i64::MAX;
    let specs = [ColumnSpec::new(Kind::Infer).declared(false)];
    let first = kept(&[0, 1]);
    for (cells, every, column) in [
        (small, false, OwnedColumn::Integer(vec![1, 2].into())),
        (large, true, OwnedColumn::Double(vec![1.0, 2.0].into())),
    ] {
        for statistics in [true, false] {
            let file = write(cells, statistics);
            let p = file.open();
            let options = ReadOptions::default();
            let reads_every = p.reads_every_cell(0, &specs[0], &options);
            assert_eq!(reads_every, every || !statistics);
            let read = read(&p, &specs, &options, Some(&first)).unwrap();
            assert_eq!(read.columns, std::slice::from_ref(&column));
        }
    }
    let file = write(larger, true);
    let read = read(&file.open(), &specs, &ReadOptions::default(), Some(&first)).unwrap();
    assert!(matches!(read.columns[0], OwnedColumn::Character(_)));
}

/// A cell that a file states is present stays present, a `NaN` with the bits of the missing
/// double included.
#[test]
fn a_present_nan_is_no_missing_value() {
    let path = std::env::temp_dir().join(format!("r8-present-nan-{}.parquet", std::process::id()));
    let field = Type::primitive_type_builder("x", PhysicalType::DOUBLE)
        .with_repetition(Repetition::REQUIRED)
        .build();
    let schema = Type::group_type_builder("schema")
        .with_fields(vec![Arc::new(field.unwrap())])
        .build();
    let to = File::create(&path).unwrap();
    let props = Arc::new(WriterProperties::builder().build());
    let mut w = SerializedFileWriter::new(to, Arc::new(schema.unwrap()), props).unwrap();
    let mut group = w.next_row_group().unwrap();
    let mut column = group.next_column().unwrap().unwrap();
    let ColumnWriter::DoubleColumnWriter(to) = column.untyped() else {
        panic!("a column of DOUBLE")
    };
    let cells = [0xfff8_0000_0000_07a2, 0x7ff0_0000_0000_07a2].map(f64::from_bits);
    to.write_batch(&cells, None, None).unwrap();
    column.close().unwrap();
    group.close().unwrap();
    w.close().unwrap();
    let file = Written(path);
    let specs = [ColumnSpec::new(Kind::Infer).declared(false)];
    let read = read(&file.open(), &specs, &ReadOptions::default(), None).unwrap();
    let OwnedColumn::Double(x) = &read.columns[0] else {
        panic!("a column of doubles")
    };
    assert!(x.iter().all(|x| x.is_nan() && !is_missing_double(*x)));
}

/// The row groups without a row kept stay unread, of a column whose kind its type gives.
#[test]
fn a_group_without_a_row_kept_is_not_read() {
    let cells = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12];
    let few = Texts(&[Some("a"); 12]);
    let file = Written::new(
        "damaged",
        &[("x", Column::Integer(&cells)), ("t", Column::Text(&few))],
    );
    file.damage(0, 0);
    file.damage(0, 1);
    let p = file.open();
    let specs = vec![ColumnSpec::new(Kind::Infer).declared(false); 2];
    let options = ReadOptions::default();
    let x = read(&p, &specs, &options, Some(&kept(&[5, 11]))).unwrap();
    assert_eq!(x.columns[0], OwnedColumn::Integer(vec![6, 12].into()));
    assert!(read(&p, &specs, &options, Some(&kept(&[3]))).is_err());
    assert!(read(&p, &specs, &options, None).is_err());
    // Texts read as categorical take their levels from every cell.
    let options = options.categoricals(Categoricals::new(5, 5));
    assert!(read(&p, &specs, &options, Some(&kept(&[5]))).is_err());
}

/// A cell that does not read refuses a read of its row, with the row of the file, and no
/// read of others, whether the column reads some of its cells or every one.
#[test]
fn a_cell_that_does_not_read_refuses_the_reads_of_its_row() {
    let cells = Texts(&[
        Some("1"),
        Some("2"),
        Some("x"),
        Some("4"),
        Some("5"),
        Some("6"),
        Some("7"),
        Some("x"),
        Some("9"),
        Some("-9"),
        Some("11"),
        Some("12"),
    ]);
    let file = Written::new("unread", &[("x", Column::Text(&cells))]);
    let p = file.open();
    let declared = ColumnSpec::new(Kind::Integer).missing(vec!["-9".to_string()]);
    let smart = ColumnSpec::new(Kind::Smart).declared(false);
    let smart = smart.missing(vec!["-9".to_string()]);
    let options = ReadOptions::default();
    let specs = [declared];
    let part = read(&p, &specs, &options, Some(&kept(&[0, 6, 9]))).unwrap();
    assert_eq!(part.columns[0], OwnedColumn::Integer(vec![1, 7, NA].into()));
    assert_eq!((part.replaced[0].cells, part.replaced[0].first_row), (1, 9));
    let Err(ReadError::Incomplete(e)) = read(&p, &specs, &options, Some(&kept(&[6, 7]))) else {
        panic!("a cell that does not read")
    };
    let unread = e.into_columns().unread;
    assert_eq!((unread[0].cells, unread[0].rows.as_slice()), (1, &[7][..]));
    assert!(p.reads_every_cell(0, &smart, &options));
    let part = read(&p, &[smart], &options, Some(&kept(&[0, 1]))).unwrap();
    assert!(part.replaced.is_empty() && part.unread.is_empty());
    assert_eq!(part.columns[0].len(), 2);
}

/// The need of a read of some rows counts their columns, the groups that are read, and
/// a column that is built whole before it is cut.
#[test]
fn the_need_of_a_part_counts_the_groups_that_it_reads() {
    let cells = [1.5; 12];
    let file = Written::new("need", &[("x", Column::Double(&cells))]);
    let p = file.open();
    let specs = [ColumnSpec::new(Kind::Double)];
    let least = |kept: Option<&RowsKept>| {
        let fits = |limit: &u64| {
            let limit = MemoryLimit::Bytes(*limit);
            let mut memory = ReadMemory::new(limit, "R8::read_table", "", Source::File);
            let options = ReadOptions::default();
            p.read_rows_within(&specs, &options, &mut memory, kept)
                .is_ok()
        };
        (1..10_000)
            .find(fits)
            .expect("a limit that admits the read")
    };
    // 8 bytes a value, 10 bytes a place, and 8 bytes a cell of the column.
    assert_eq!(least(None), 12 * (8 + 10 + 8));
    assert_eq!(least(Some(&kept(&[5]))), 4 * (8 + 10) + 8);
    assert_eq!(least(Some(&kept(&[]))), 1);
}
