use super::super::ColumnBuilder;
use super::*;
use crate::access::is_na_real;
use crate::memory::{Budget, MemoryLimit};

fn levels(l: &[&str]) -> Arc<[Box<str>]> {
    l.iter().map(|&l| Box::from(l)).collect()
}

/// A column of each kind: two cells, then a missing one.
fn each_kind() -> Vec<OwnedColumn> {
    let kinds = [
        ColumnKind::Logical,
        ColumnKind::Integer,
        ColumnKind::Double,
        ColumnKind::Character,
        ColumnKind::Date,
        ColumnKind::DateTime,
        ColumnKind::CivilDatetime,
        ColumnKind::Factor { ordered: true },
    ];
    kinds
        .map(|kind| {
            let mut b = ColumnBuilder::with_capacity(kind, 3, "the columns").unwrap();
            assert!(b.is_empty());
            match &mut b {
                ColumnBuilder::Logical(x) => x.extend([0, 1]),
                ColumnBuilder::Integer(x) | ColumnBuilder::Date(x) => x.extend([-5, 7]),
                ColumnBuilder::Double(x) => x.extend([0.5, f64::NAN]),
                ColumnBuilder::Character(x) => {
                    x.push("");
                    x.push("é");
                }
                ColumnBuilder::DateTime { cells, zone } => {
                    cells.extend([-1, 1_000_000]);
                    *zone = Some("Europe/Athens".into());
                }
                ColumnBuilder::CivilDatetime(x) => x.extend([-1, 1_000_000]),
                ColumnBuilder::Factor {
                    codes, levels: l, ..
                } => {
                    codes.extend([2, 1]);
                    *l = levels(&["low", "high"]);
                }
            }
            b.push_missing();
            assert_eq!(b.len(), 3);
            b.finish().unwrap()
        })
        .into()
}

#[test]
fn a_builder_makes_a_column_of_each_kind_with_its_missing_cell() {
    for x in each_kind() {
        assert_eq!(x.len(), 3);
        let missing = match &x {
            OwnedColumn::Logical(x) => x.cells()[2] == i32::MIN,
            OwnedColumn::Integer(x) | OwnedColumn::Date(x) => x[2] == i32::MIN,
            OwnedColumn::Double(x) => is_na_real(x[2]) && !is_na_real(x[1]),
            OwnedColumn::Character(x) => x.get(2).is_none() && x.get(0) == Some(""),
            OwnedColumn::DateTime(x) => {
                assert_eq!(x.zone(), Some("Europe/Athens"));
                x.cells()[2] == i64::MIN
            }
            OwnedColumn::CivilDatetime(x) => x[2] == i64::MIN,
            OwnedColumn::Factor(x) => {
                assert_eq!(x.levels()[..], levels(&["low", "high"])[..]);
                assert!(x.is_ordered());
                x.codes()[2] == i32::MIN
            }
        };
        assert!(missing, "{x:?}");
    }
    let wide = ColumnBuilder::with_capacity(ColumnKind::Double, usize::MAX, "the columns");
    assert!(wide.is_err());
}

#[test]
fn columns_of_each_kind_are_equal_by_their_cells() {
    let (x, y) = (each_kind(), each_kind());
    for (i, a) in x.iter().enumerate() {
        for (j, b) in y.iter().enumerate() {
            assert_eq!(a == b, i == j, "{a:?} and {b:?}");
        }
        assert_eq!(a, &a.clone());
        assert_ne!(a, &a.slice(0..2), "another length");
        assert_ne!(a.slice(0..1), a.slice(1..2), "another value");
        assert_ne!(a.slice(1..2), a.slice(2..3), "a missing cell");
    }
}

#[test]
fn a_slice_keeps_the_levels_their_order_and_the_zone() {
    for x in each_kind() {
        assert_eq!(x.slice(1..3).slice(1..2), x.slice(2..3));
        assert_eq!(x.slice(1..3).kind(), x.kind());
        let none = x.slice(1..1);
        assert!(none.is_empty());
        assert_eq!(none.held_bytes(), 0);
        match none {
            OwnedColumn::Factor(x) => assert_eq!((x.levels().len(), x.is_ordered()), (2, true)),
            OwnedColumn::DateTime(x) => assert_eq!(x.zone(), Some("Europe/Athens")),
            _ => {}
        }
    }
    let bytes: Vec<u64> = each_kind().iter().map(OwnedColumn::held_bytes).collect();
    assert_eq!(bytes, [12, 12, 24, 27, 12, 24, 24, 12]);
}

#[test]
fn doubles_are_equal_as_values_are() {
    let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
    let double = |x: f64| OwnedColumn::Double(vec![x].into());
    assert_eq!(double(na), double(na));
    assert_eq!(double(f64::NAN), double(-f64::NAN));
    assert_eq!(double(0.0), double(-0.0));
    assert_ne!(double(na), double(f64::NAN));
    assert_ne!(double(f64::NAN), double(1.0));
}

#[test]
fn a_zone_takes_no_part_in_equality_and_the_levels_and_their_order_do() {
    let at = |zone: Option<&str>| {
        OwnedColumn::DateTime(DateTimeColumn::new(vec![0].into(), zone.map(Arc::from)).unwrap())
    };
    assert_eq!(at(None), at(Some("UTC")));
    let ordered = |code: i32, l: &[&str], ordered| {
        OwnedColumn::Factor(FactorColumn::new(vec![code].into(), levels(l), ordered).unwrap())
    };
    let factor = |code: i32, l: &[&str]| ordered(code, l, false);
    assert_ne!(factor(1, &["a", "b"]), ordered(1, &["a", "b"], true));
    assert_eq!(factor(1, &["a", "b"]), factor(1, &["a", "b"]));
    assert_ne!(factor(1, &["a", "b"]), factor(2, &["b", "a"]));
    assert_ne!(factor(1, &["a", "b"]), factor(1, &["a", "b", "c"]));
}

#[test]
fn a_logical_other_than_0_1_and_missing_is_refused() {
    assert!(LogicalColumn::new(vec![0, 1, i32::MIN].into()).is_ok());
    for cell in [-1, 2, i32::MAX, i32::MIN + 1] {
        let refused = ColumnBuilder::Logical(vec![1, cell]).finish();
        assert_eq!(
            refused.unwrap_err().parts(),
            format!(
                "the logical at index 1, from 0, is {cell}, which is neither 0, 1, nor missing"
            )
        );
    }
}

#[test]
fn a_zone_outside_the_database_is_refused() {
    let zoned = |zone: Option<&str>| {
        let zone = zone.map(Arc::from);
        ColumnBuilder::DateTime {
            cells: vec![0],
            zone,
        }
        .finish()
    };
    for known in [None, Some("UTC"), Some("Europe/Athens")] {
        assert!(zoned(known).is_ok(), "{known:?}");
    }
    for unknown in ["Mars/Base", "utc", "JST", ""] {
        let why = zoned(Some(unknown)).unwrap_err().parts();
        let start = format!("the column holds the zone \"{unknown}\", which the IANA");
        assert!(why.starts_with(&start), "{why}");
    }
}

#[test]
fn a_code_that_names_no_level_is_refused() {
    let factor = |codes: Vec<i32>, l| FactorColumn::new(codes.into(), levels(l), false);
    assert!(factor(vec![1, 2, i32::MIN], &["a", "b"]).is_ok());
    assert!(factor(vec![i32::MIN], &[]).is_ok());
    for code in [0, -1, 3] {
        assert_eq!(
            factor(vec![2, code], &["a", "b"]).unwrap_err(),
            format!("the code at index 1, from 0, is {code}, and the factor has 2 levels")
        );
    }
    assert!(factor(vec![1], &[]).is_err());
}

#[test]
fn a_level_that_repeats_is_refused() {
    let builder = ColumnBuilder::Factor {
        codes: vec![1],
        levels: levels(&["a", "b", "a"]),
        ordered: false,
    };
    assert_eq!(
        builder.finish().unwrap_err().parts(),
        "the level at index 2, from 0, repeats an earlier level"
    );
}

/// The size of a column's entry, of which a table of 500,000 columns holds
/// 500,000.
#[test]
#[cfg(target_pointer_width = "64")]
fn an_entry_takes_48_bytes() {
    assert_eq!(std::mem::size_of::<OwnedColumn>(), 48);
}

/// A window's copy has its cells, its levels, and its zone in a storage of their
/// bytes, and a column that holds its own cells alone is shared.
#[test]
fn a_compact_column_holds_its_own_cells_alone() {
    let budget = Budget::new("R8::filter", MemoryLimit::default());
    for x in each_kind() {
        let part = x.slice(1..3);
        assert!(part.allocated_bytes() > part.compact_bytes(), "{x:?}");
        let made = part.to_compact(&budget).unwrap();
        assert_eq!((&made, made.kind()), (&part, x.kind()));
        assert_eq!(made.allocated_bytes(), part.compact_bytes());
        if let (OwnedColumn::DateTime(a), OwnedColumn::DateTime(b)) = (&x, &made) {
            assert_eq!(a.zone(), b.zone());
        }
        // A copy admits its bytes, and the same column shared admits none.
        let none = Budget::new("R8::filter", MemoryLimit::of_number(1.0).unwrap());
        assert!(part.to_compact(&none).is_err());
        assert_eq!(made.to_compact(&none).unwrap(), made);
        let empty = x.slice(1..1).to_compact(&none).unwrap();
        assert_eq!((empty.len(), empty.kind()), (0, x.kind()));
    }
}

/// A column of numbers or logicals gives its cells to a host's array where none is
/// missing, a slice its own; `NaN` is a number. Another kind gives none.
#[test]
fn an_array_reads_the_cells_of_numbers_without_a_missing_one() {
    for x in each_kind() {
        let whole = x.array("list(x)").unwrap_err();
        let present = x.slice(0..2);
        match (present.array("list(x)"), &present) {
            (Ok(ArrayCells::Logical(a)), OwnedColumn::Logical(x)) => assert_eq!(a, &x.cells()[..]),
            (Ok(ArrayCells::Integer(a)), OwnedColumn::Integer(x)) => assert_eq!(a, &x[..]),
            (Ok(ArrayCells::Double(a)), OwnedColumn::Double(x)) => {
                assert_eq!((a[0], a.as_ptr()), (0.5, x.as_ptr()));
                assert!(a[1].is_nan());
            }
            (Err(why), x) => {
                assert_eq!(why, whole);
                let held = match x.kind() {
                    ColumnKind::Factor { .. } => "not an ordered factor. `list(x)`",
                    kind => kind.plural(),
                };
                assert!(why.contains(held), "{why}");
                continue;
            }
            other => panic!("{other:?}"),
        }
        assert!(whole.contains("no missing values"), "{whole}");
    }
}
