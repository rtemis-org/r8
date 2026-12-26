use super::super::test_support::every_kind;
use super::super::{ArcSlice, Settings, TextColumn};
use super::*;
use crate::metadata::ColumnKind;

fn is_set(bits: &[u8], i: usize) -> bool {
    bits[i / 8] & (1 << (i % 8)) != 0
}

/// Checks the buffers of `x` against its cells, each read by the column's own reader,
/// and the statements of [`ArrowBuffers`] on the validity bitmap and the offsets.
fn check(x: &OwnedColumn) {
    let made = x.arrow_buffers().unwrap();
    let n = x.len();
    // Of each cell, whether its value is that of the buffer; `None` for a missing one.
    let same: Vec<Option<bool>> = match (x, &made.values) {
        (OwnedColumn::Logical(x), ArrowValues::Logical(bits)) => {
            assert_eq!(bits.len(), n.div_ceil(8));
            assert!((n..bits.len() * 8).all(|i| !is_set(bits, i)));
            let cell = |(i, &c): (usize, &i32)| {
                assert!(
                    c != i32::MIN || !is_set(bits, i),
                    "the bit under a missing cell"
                );
                (c != i32::MIN).then(|| is_set(bits, i) == (c == 1))
            };
            x.cells().iter().enumerate().map(cell).collect()
        }
        (OwnedColumn::Integer(x), ArrowValues::Integer(y))
        | (OwnedColumn::Date(x), ArrowValues::Date(y)) => {
            assert_eq!(x.as_ptr(), y.as_ptr(), "borrowed");
            x.iter().map(|&c| (c != i32::MIN).then_some(true)).collect()
        }
        (OwnedColumn::Double(x), ArrowValues::Double(y)) => {
            assert_eq!(x.as_ptr(), y.as_ptr(), "borrowed");
            x.iter()
                .map(|&c| (!is_na_real(c)).then_some(true))
                .collect()
        }
        (OwnedColumn::DateTime(x), ArrowValues::DateTime { cells, zone }) => {
            assert_eq!((x.cells().as_ptr(), x.zone()), (cells.as_ptr(), *zone));
            let cell = |&c: &i64| (c != i64::MIN).then_some(true);
            x.cells().iter().map(cell).collect()
        }
        (OwnedColumn::CivilDatetime(x), ArrowValues::CivilDatetime(y)) => {
            assert_eq!(x.as_ptr(), y.as_ptr(), "borrowed");
            x.iter().map(|&c| (c != i64::MIN).then_some(true)).collect()
        }
        (
            OwnedColumn::Factor(x),
            ArrowValues::Factor {
                codes,
                levels,
                ordered,
            },
        ) => {
            assert_eq!((x.levels(), x.is_ordered()), (*levels, *ordered));
            assert_eq!(codes.len(), n);
            let cell = |(&c, &code): (&i32, &i32)| match c {
                i32::MIN => {
                    assert_eq!(code, 0, "the code of a missing cell");
                    None
                }
                c => Some(code == c - 1),
            };
            x.codes().iter().zip(codes).map(cell).collect()
        }
        (OwnedColumn::Character(x), ArrowValues::Character { offsets, bytes }) => {
            assert_eq!(offsets.len(), n + 1);
            let text = |i: usize| &bytes[offsets[i] as usize..offsets[i + 1] as usize];
            let cell = |(i, c): (usize, Option<&str>)| {
                assert!(c.is_some() || text(i).is_empty(), "a missing text");
                c.map(|c| c.as_bytes() == text(i))
            };
            x.iter().enumerate().map(cell).collect()
        }
        (x, y) => panic!("{:?} gives {y:?}", x.kind()),
    };
    assert_eq!(same.len(), n);
    assert!(same.iter().all(|same| *same != Some(false)), "{x:?}");
    let missing = same.iter().filter(|c| c.is_none()).count();
    assert_eq!(
        (made.missing, made.validity.is_none()),
        (missing, missing == 0)
    );
    if let Some(bitmap) = &made.validity {
        assert_eq!(bitmap.len(), n.div_ceil(8));
        let past = |i: usize| i < n && same[i].is_some();
        assert!((0..bitmap.len() * 8).all(|i| is_set(bitmap, i) == past(i)));
    }
}

fn texts(x: &OwnedColumn) -> &TextColumn {
    match x {
        OwnedColumn::Character(x) => x,
        x => panic!("{:?}", x.kind()),
    }
}

#[test]
fn the_buffers_of_each_kind_hold_its_cells() {
    // Lengths on both sides of a byte of the bitmap, with and without a missing cell.
    for n in [0, 1, 6, 7, 8, 9, 16, 50] {
        let x = every_kind(n);
        assert_eq!(x.columns().len(), 9);
        x.columns().iter().for_each(check);
        x.to_codes().unwrap().columns().iter().for_each(check);
    }
}

#[test]
fn the_buffers_of_a_slice_start_at_its_first_cell() {
    let x = every_kind(40);
    for x in [x.to_codes().unwrap(), x] {
        for range in [0..40, 3..29, 7..13, 8..24, 39..40, 5..5] {
            let x = x.slice(range);
            x.columns().iter().for_each(check);
        }
    }
}

#[test]
fn the_buffers_of_a_view_of_positions_hold_its_rows() {
    let x = every_kind(40);
    for x in [x.to_codes().unwrap(), x] {
        for rows in [&[39, 6, 0, 6, 13, 2][..], &[], &[6, 13]] {
            let (view, _) = x.take(rows, &Settings::default()).unwrap();
            assert_eq!(view.rows(), rows.len());
            view.columns().iter().for_each(check);
        }
    }
}

#[test]
fn a_nan_is_a_value_and_the_missing_double_is_not() {
    let na = f64::from_bits(0x7FF0_0000_0000_07A2);
    let x = OwnedColumn::Double(vec![1.0, f64::NAN, na, -f64::NAN].into());
    let made = x.arrow_buffers().unwrap();
    assert_eq!((made.validity, made.missing), (Some(vec![0b1011]), 1));
}

#[test]
fn a_column_of_offsets_lends_its_texts_and_a_column_of_codes_writes_them_out() {
    let x = OwnedColumn::Character(["a", "é", "a"].map(Some).into_iter().collect());
    let made = x.arrow_buffers().unwrap();
    let ArrowValues::Character { offsets, bytes } = &made.values else {
        panic!("texts")
    };
    assert!(matches!(
        (offsets, bytes),
        (Cow::Borrowed(_), Cow::Borrowed(_))
    ));
    let codes = OwnedColumn::Character(texts(&x).to_codes().unwrap());
    let written = codes.arrow_buffers().unwrap();
    assert_eq!(made, written, "one form for both storages");
    let ArrowValues::Character { offsets, bytes } = written.values else {
        panic!("texts")
    };
    assert!(matches!((offsets, bytes), (Cow::Owned(_), Cow::Owned(_))));
}

#[test]
fn a_date_time_without_a_zone_states_none() {
    let cells = ArcSlice::from(vec![0, i64::MIN]);
    let x = OwnedColumn::DateTime(super::super::DateTimeColumn::new(cells, None).unwrap());
    check(&x);
    assert_eq!(x.kind(), ColumnKind::DateTime);
}
