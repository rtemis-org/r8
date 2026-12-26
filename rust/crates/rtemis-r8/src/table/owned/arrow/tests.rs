use super::super::test_support::{assert_cells, every_kind};
use super::super::{ArcSlice, Settings, TextColumn};
use super::*;
use crate::abi::NA_DOUBLE_BITS;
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
    // Lengths on both sides of a byte of the bitmap; from 7 a cell is missing.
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

/// `x` made again of its buffers, in chunks that end at `ends`, whose cells stand after
/// `before` others in each buffer.
fn again(x: &OwnedColumn, ends: &[usize], before: usize) -> OwnedColumn {
    let at: Vec<usize> = (0..before).chain(0..x.len()).collect();
    let made = x.arrow_buffers().unwrap();
    // A bitmap states the cells before as missing.
    let bits = |of: &[u8], n: usize| -> Vec<u8> {
        let mut bits = vec![0; n.div_ceil(8)];
        let set = (before..n).filter(|&i| is_set(of, i - before));
        set.for_each(|i| bits[i / 8] |= 1 << (i % 8));
        bits
    };
    fn shifted<T: Copy>(of: &[T], at: &[usize]) -> Vec<T> {
        at.iter().map(|&i| of[i]).collect()
    }
    let validity = made.validity.as_ref().map(|v| bits(v, at.len()));
    let (four, doubles, levels): (Vec<i32>, Vec<f64>, Vec<&str>);
    let (eight, offsets): (Vec<i64>, Vec<i64>);
    let flags;
    let values = match &made.values {
        ArrowValues::Logical(x) => {
            flags = bits(x, at.len());
            GivenValues::Logical(&flags)
        }
        ArrowValues::Integer(x) => {
            four = shifted(x, &at);
            GivenValues::Integer(&four)
        }
        ArrowValues::Date(x) => {
            four = shifted(x, &at);
            GivenValues::Date(&four)
        }
        ArrowValues::Double(x) => {
            doubles = shifted(x, &at);
            GivenValues::Double(&doubles)
        }
        ArrowValues::DateTime { cells, zone } => {
            eight = shifted(cells, &at);
            let zone = *zone;
            GivenValues::DateTime {
                cells: &eight,
                zone,
            }
        }
        ArrowValues::CivilDatetime(x) => {
            eight = shifted(x, &at);
            GivenValues::CivilDatetime(&eight)
        }
        ArrowValues::Factor {
            codes,
            levels: held,
            ordered,
        } => {
            four = shifted(codes, &at);
            levels = held.iter().map(|l| &**l).collect::<Vec<_>>();
            GivenValues::Factor {
                codes: &four,
                levels: &levels,
                ordered: *ordered,
            }
        }
        ArrowValues::Character {
            offsets: held,
            bytes,
        } => {
            let first = std::iter::repeat_n(held[0], before);
            offsets = first
                .chain(held.iter().copied())
                .map(|o| o as i64)
                .collect::<Vec<_>>();
            GivenValues::LargeCharacter {
                offsets: &offsets,
                bytes,
            }
        }
    };
    let starts = std::iter::once(0).chain(ends.iter().copied());
    let chunk = |(from, &to): (usize, &usize)| GivenBuffers {
        rows: to - from,
        values: values.clone(),
        validity: validity.as_deref(),
        offset: before + from,
    };
    let chunks: Vec<GivenBuffers> = starts.zip(ends).map(chunk).collect();
    OwnedColumn::from_arrow_buffers("x", &chunks).unwrap()
}

#[test]
fn the_buffers_of_each_kind_make_the_column_again() {
    for n in [0, 1, 7, 8, 9, 50] {
        let rows: Vec<u32> = (0..n as u32).collect();
        for x in every_kind(n).columns() {
            for (ends, before) in [(vec![n], 0), (vec![n], 3), (vec![n / 3, n / 3, n], 11)] {
                // The cells before the first are among the column's own.
                let made = again(x, &ends, before.min(n));
                assert_eq!(made.kind(), x.kind());
                assert_cells(&made, x, &rows);
            }
        }
    }
}

fn buffers<'a>(
    rows: usize,
    values: GivenValues<'a>,
    validity: Option<&'a [u8]>,
) -> GivenBuffers<'a> {
    GivenBuffers {
        rows,
        values,
        validity,
        offset: 0,
    }
}

#[test]
fn a_nan_with_a_value_stays_and_what_stands_under_a_missing_cell_is_not_read() {
    let na = f64::from_bits(NA_DOUBLE_BITS);
    let doubles = [f64::NAN, na, 7.0];
    let made = buffers(3, GivenValues::Double(&doubles), Some(&[0b011]));
    let Ok(OwnedColumn::Double(x)) = OwnedColumn::from_arrow_buffers("x", &[made]) else {
        panic!("doubles")
    };
    let missing: Vec<bool> = x.iter().map(|&x| is_na_real(x)).collect();
    assert_eq!(missing, [false, false, true]);
    assert!(x[1].is_nan());

    let codes = GivenValues::Factor {
        codes: &[99, 0],
        levels: &["a"],
        ordered: false,
    };
    let texts = GivenValues::Character {
        offsets: &[5, 0, 1],
        bytes: b"a\xff",
    };
    let flags = GivenValues::LogicalBytes(&[9, 1]);
    let whole = GivenValues::Integer(&[i32::MIN, 1]);
    for values in [codes, texts, flags, whole] {
        let made = OwnedColumn::from_arrow_buffers("x", &[buffers(2, values, Some(&[0b10]))]);
        assert_eq!(made.unwrap().arrow_buffers().unwrap().missing, 1);
    }
    // A chunk without a row has no buffer to read.
    let none = GivenValues::Character {
        offsets: &[],
        bytes: &[],
    };
    let made = OwnedColumn::from_arrow_buffers("x", &[buffers(0, none, None)]);
    assert_eq!(made.unwrap().len(), 0);
}

#[test]
fn buffers_that_hold_no_column_are_refused_by_column_and_row() {
    let refused = |chunks: &[GivenBuffers]| {
        let e = OwnedColumn::from_arrow_buffers("arm", chunks).unwrap_err();
        assert_eq!(e.code(), "column_buffers");
        e.diagnostic(&crate::problem::R8Syntax).headline
    };
    let one = |rows, values| refused(&[buffers(rows, values, None)]);
    let factor = |codes, levels| GivenValues::Factor {
        codes,
        levels,
        ordered: false,
    };
    let texts = |offsets, bytes| GivenValues::Character { offsets, bytes };
    let at = |zone| GivenValues::DateTime { cells: &[0], zone };
    let both = |a, b| refused(&[buffers(1, a, None), buffers(1, b, None)]);
    let found = [
        refused(&[]),
        one(3, GivenValues::Integer(&[1, 2])),
        one(9, GivenValues::Logical(&[1])),
        refused(&[buffers(9, GivenValues::Integer(&[0; 9]), Some(&[1]))]),
        one(2, texts(&[0, 1], b"ab")),
        one(3, GivenValues::LogicalBytes(&[0, 1, 7])),
        one(2, factor(&[1, 2], &["low", "high"])),
        one(1, factor(&[-1], &[])),
        one(1, factor(&[0], &["low", "low"])),
        one(1, factor(&[0], &["l\0w"])),
        one(2, texts(&[0, 2, 1], b"ab")),
        one(2, texts(&[0, 1, 9], b"ab")),
        one(2, texts(&[0, 1, 2], b"a\xff")),
        one(2, GivenValues::Integer(&[1, i32::MIN])),
        one(1, GivenValues::CivilDatetime(&[i64::MIN])),
        one(1, at(Some("Mars/Base"))),
        one(usize::MAX, GivenValues::Integer(&[])),
        both(GivenValues::Integer(&[1]), GivenValues::Double(&[1.0])),
        both(at(Some("UTC")), at(None)),
        both(factor(&[0], &["a", "b"]), factor(&[0], &["b", "a"])),
        both(
            GivenValues::LogicalBytes(&[1]),
            GivenValues::LogicalBytes(&[3]),
        ),
    ];
    let expected = include_str!("refused.txt").replace("{database}", &crate::zone::database_text());
    assert_eq!(found.join("\n"), expected.trim_end());
}
