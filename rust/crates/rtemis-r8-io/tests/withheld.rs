//! The texts of the data that a read withholds: those of a column declared
//! `sensitive`, and those of every column under the host's option.

use rtemis_r8::ir::FieldType;
use rtemis_r8::problem::{Neutral, Syntax, ValuesHidden};
use rtemis_r8::rules::Shown;
use rtemis_r8_io::message::{found_text, inference_lines, withheld_type};
use rtemis_r8_io::{
    ColumnSpec, ColumnsRead, Csv, Kind, Limits, Options, ReadError, ReadOptions, Replacement,
};

/// The host-neutral syntax under the option.
const HIDDEN: ValuesHidden<'static> = ValuesHidden {
    syntax: &Neutral,
    hidden: true,
};

fn header() -> Vec<String> {
    ["crp", "lab"].map(str::to_string).to_vec()
}

/// A read of two columns of numbers with texts that do not read, whose first
/// column is `sensitive` where `sensitive`, before [`ColumnsRead::withhold()`].
fn numbers(sensitive: bool) -> (ColumnsRead, Vec<ColumnSpec>) {
    let specs = vec![
        ColumnSpec::new(Kind::Double).sensitive(sensitive),
        ColumnSpec::new(Kind::Double),
    ];
    let read = Csv::new(
        "crp,lab\n<0.3,1\nbad,odd\n<0.3,2\n1.5,odd\n",
        Options::default(),
    )
    .unwrap()
    .read(&specs, &ReadOptions::default())
    .or_else(ReadError::into_columns)
    .unwrap();
    (read, specs)
}

/// Each entry of `unread`: its column, text, cells, and first rows.
fn unread(r: &ColumnsRead) -> Vec<(usize, Option<&str>, u64, Vec<u64>)> {
    r.unread
        .iter()
        .map(|u| (u.column, u.text.as_deref(), u.cells, u.rows.clone()))
        .collect()
}

fn found(r: &ColumnsRead, s: &dyn Syntax) -> Vec<String> {
    r.unread_cells
        .iter()
        .map(|c| found_text(r, c, &header(), s))
        .collect()
}

/// A read without a mark and without the option states every text.
#[test]
fn a_read_that_withholds_nothing_states_its_texts() {
    let (mut r, specs) = numbers(false);
    r.withhold(&specs, false);
    assert_eq!(
        unread(&r),
        [
            (0, Some("<0.3"), 2, vec![0, 2]),
            (0, Some("bad"), 1, vec![1]),
            (1, Some("odd"), 2, vec![1, 3])
        ]
    );
    assert_eq!(found(&r, &Neutral)[0], "crp = \"<0.3\"");
}

/// The texts of a `sensitive` column are one entry, with the sum of their cells
/// and their first rows, and the mark stands for the text of a cell. Another
/// column states its texts.
#[test]
fn a_sensitive_column_states_its_cells_without_their_texts() {
    let (mut r, specs) = numbers(true);
    r.withhold(&specs, false);
    assert_eq!(
        unread(&r),
        [(0, None, 3, vec![0, 1, 2]), (1, Some("odd"), 2, vec![1, 3])]
    );
    let of = found(&r, &Neutral);
    assert_eq!(of[0], "crp = <sensitive>");
    assert_eq!(of[3], "lab = \"odd\"");
}

/// Under the option no column states a text, and a `sensitive` column keeps
/// its mark.
#[test]
fn the_option_withholds_the_texts_of_every_column() {
    let (mut r, specs) = numbers(true);
    r.withhold(&specs, true);
    assert_eq!(
        unread(&r),
        [(0, None, 3, vec![0, 1, 2]), (1, None, 2, vec![1, 3])]
    );
    let of = found(&r, &HIDDEN);
    assert_eq!(of[0], "crp = <sensitive>");
    assert_eq!(of[3], "");
}

/// The texts that `"smart"` read as missing, and the limits, are one entry for
/// each reason; a missing code, which the caller gave, stays.
#[test]
fn the_replaced_texts_of_the_data_are_one_entry_for_each_reason() {
    let mut t = String::from("crp,lab\n");
    for k in 0..60 {
        t.push_str(match k {
            1 => "<0.1,1\n",
            2 => "pending,1\n",
            3 => "<0.2,1\n",
            4 => "lost,1\n",
            5 => "-,1\n",
            _ => "1.5,1\n",
        });
    }
    let specs = [Kind::Smart, Kind::Smart].map(|k| {
        ColumnSpec::new(k)
            .missing(["-"])
            .limits(Limits::new(Some(0.5), None).unwrap())
    });
    let mut r = Csv::new(&t, Options::default())
        .unwrap()
        .read(&specs, &ReadOptions::default())
        .unwrap();
    let shown = inference_lines(&header(), &r, &Neutral).join("\n");
    assert!(shown.contains("\"<0.1\" (1 cell) as 0.05"), "{shown}");
    r.withhold(&specs, true);
    let of: Vec<_> = r
        .replaced
        .iter()
        .map(|x| (x.text.as_deref(), x.cells, x.first_row, x.why))
        .collect();
    assert_eq!(
        of,
        [
            (None, 2, 1, Replacement::Limit),
            (None, 2, 2, Replacement::Residue),
            (Some("-"), 1, 5, Replacement::Missing)
        ]
    );
    let kinds: Vec<Option<Shown>> = r.replaced.iter().map(|x| r.withheld_value(x)).collect();
    assert_eq!(kinds, [Some(Shown::Kind("a number".into())), None, None]);
    let lines = inference_lines(&header(), &r, &HIDDEN);
    assert!(
        lines.contains(
            &"Read `crp` texts (2 cells) as a number; `crp` texts (2 cells) as missing."
                .to_string()
        ),
        "{lines:?}"
    );
    let lines = lines.join("\n");
    for text in ["0.1", "0.2", "0.05", "pending", "lost"] {
        assert!(!lines.contains(text), "{text}: {lines}");
    }
}

/// The type of a withheld factor states the number of its levels, and every
/// other type is written in full.
#[test]
fn a_withheld_factor_type_counts_its_levels() {
    let factor: FieldType =
        serde_json::from_str(r#"{"kind": "factor", "levels": ["AIDS", "none"]}"#).unwrap();
    assert_eq!(withheld_type(&factor, false, &Neutral), None);
    let optional = FieldType::Option {
        inner: Box::new(factor.clone()),
    };
    for of in [factor, optional] {
        for (sensitive, s) in [(true, &Neutral as &dyn Syntax), (false, &HIDDEN)] {
            let text = withheld_type(&of, sensitive, s).unwrap();
            assert!(
                text.contains("2 levels") && !text.contains("AIDS"),
                "{text}"
            );
        }
    }
    let number: FieldType = serde_json::from_str(r#"{"kind": "double"}"#).unwrap();
    assert_eq!(withheld_type(&number, true, &HIDDEN), None);
}
