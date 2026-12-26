//! The positions that an index of a table asks for ([`positions`],
//! [`by_name`], [`position`]), and the fault of an index that asks for what
//! the table does not hold ([`IndexFault`]).
//!
//! An index of positions holds whole numbers from 1, all positive to keep the
//! parts they name, or all negative to drop them, or one logical value for
//! each part. An index of names holds names of the parts. Each part is asked
//! for once where `once` holds, as columns are.

use crate::name_index::{Found, NameIndex};

/// The elements of an index of positions, as a host holds them.
#[derive(Debug, Clone, Copy)]
pub enum Positions<'a> {
    /// Whole numbers; the element `missing` is a missing one.
    Integers {
        /// The elements.
        values: &'a [i32],
        /// The element that marks a missing one, such as R's `NA_integer_`.
        missing: i32,
    },
    /// Numbers; NaN is a missing element.
    Doubles(&'a [f64]),
    /// Logical values, 0 false and another value true; the element `missing`
    /// is a missing one.
    Logical {
        /// The elements.
        values: &'a [i32],
        /// The element that marks a missing one, such as R's `NA`.
        missing: i32,
    },
}

/// What an index asks for that the table does not hold. A place is the
/// element's position in the index, from 0.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum IndexFault {
    /// A missing position or name.
    Na {
        /// The element's place.
        at: u64,
    },
    /// A number that is not whole.
    NotWhole {
        /// The number.
        value: f64,
        /// The element's place.
        at: u64,
    },
    /// A position beyond the parts, or 0.
    OutOfRange {
        /// The position.
        value: f64,
        /// The element's place.
        at: u64,
    },
    /// A position beyond the parts in a call of the core, whose positions count
    /// from 0 in every host.
    Absent {
        /// The position, from 0.
        position: u64,
    },
    /// Positive and negative positions in one index.
    MixedSigns {
        /// The first positive position and its place.
        positive: (f64, u64),
        /// The first negative position and its place.
        negative: (f64, u64),
    },
    /// A logical index of another length than the number of parts.
    Length {
        /// The index's length.
        length: u64,
    },
    /// A part asked for twice.
    Repeated {
        /// The part's name.
        name: String,
        /// The second element that asks for it.
        at: u64,
    },
    /// A name that two parts have. The names of a table of R8 are distinct; a
    /// host's own code can write one of them over another.
    Ambiguous {
        /// The name.
        name: String,
        /// The element's place.
        at: u64,
    },
    /// A name that is no part of the table.
    Unknown {
        /// The name.
        name: String,
        /// The element's place.
        at: u64,
    },
    /// A logical index of rows with missing elements: a condition that is
    /// missing in rows.
    ConditionMissing {
        /// The missing elements.
        rows: u64,
    },
}

impl IndexFault {
    /// The fault's code.
    pub fn code(&self) -> &'static str {
        match self {
            IndexFault::Na { .. } => "index_na",
            IndexFault::NotWhole { .. } => "index_not_whole",
            IndexFault::OutOfRange { .. } | IndexFault::Absent { .. } => "index_out_of_range",
            IndexFault::MixedSigns { .. } => "index_mixed_signs",
            IndexFault::Length { .. } => "index_length",
            IndexFault::Repeated { .. } => "index_repeated",
            IndexFault::Ambiguous { .. } => "index_ambiguous",
            IndexFault::Unknown { .. } => "unknown_column",
            IndexFault::ConditionMissing { .. } => "condition_missing",
        }
    }
}

/// The 0-based positions of the parts that a logical index sets, where it holds
/// no missing element, and otherwise the count of its missing elements.
fn set_positions(given: &[i32], missing: i32) -> Result<Vec<u32>, u64> {
    let (mut set, mut absent) = (0usize, 0u64);
    for &v in given {
        set += usize::from(v != 0);
        absent += u64::from(v == missing);
    }
    if absent > 0 {
        return Err(absent);
    }
    // Each position is written, and kept where the value is set.
    let mut out = vec![0u32; set + 1];
    let mut at = 0usize;
    for (k, &v) in given.iter().enumerate() {
        out[at] = k as u32;
        at += usize::from(v != 0);
    }
    out.truncate(set);
    Ok(out)
}

/// The 0-based positions that `index` asks for among `n` parts. A logical
/// index with missing elements is a condition missing in rows
/// ([`IndexFault::ConditionMissing`]), with the count of those elements.
pub fn positions(index: Positions<'_>, n: usize) -> Result<Vec<u32>, IndexFault> {
    let len = match index {
        Positions::Logical { values, missing } => {
            if values.len() != n {
                return Err(IndexFault::Length {
                    length: values.len() as u64,
                });
            }
            return set_positions(values, missing)
                .map_err(|rows| IndexFault::ConditionMissing { rows });
        }
        Positions::Integers { values, .. } => {
            // The common case, positive positions, in one pass.
            let top = u32::try_from(n).unwrap_or(u32::MAX);
            if values.iter().all(|&v| (v as u32).wrapping_sub(1) < top) {
                return Ok(values.iter().map(|&v| v as u32 - 1).collect());
            }
            values.len()
        }
        Positions::Doubles(values) => values.len(),
    };
    // The element `k` as a whole number.
    let element = |k: usize| -> Result<f64, IndexFault> {
        let at = k as u64;
        match index {
            Positions::Integers { values, missing } if values[k] == missing => {
                Err(IndexFault::Na { at })
            }
            Positions::Integers { values, .. } => Ok(f64::from(values[k])),
            Positions::Doubles(d) if d[k].is_nan() => Err(IndexFault::Na { at }),
            Positions::Doubles(d) if d[k].is_infinite() || d[k].fract() != 0.0 => {
                Err(IndexFault::NotWhole { value: d[k], at })
            }
            Positions::Doubles(d) => Ok(d[k]),
            Positions::Logical { .. } => Ok(0.0),
        }
    };
    let mut out: Vec<u32> = Vec::with_capacity(len);
    let mut drop: Vec<bool> = Vec::new();
    let mut first_positive: Option<(f64, u64)> = None;
    let mut first_negative: Option<(f64, u64)> = None;
    for k in 0..len {
        let p = element(k)?;
        let at = k as u64;
        if p == 0.0 || p.abs() > n as f64 {
            return Err(IndexFault::OutOfRange { value: p, at });
        }
        if p < 0.0 {
            first_negative.get_or_insert((p, at));
            if let Some(positive) = first_positive {
                return Err(IndexFault::MixedSigns {
                    positive,
                    negative: (p, at),
                });
            }
            if drop.is_empty() {
                drop = vec![false; n];
            }
            drop[(-p) as usize - 1] = true;
        } else {
            first_positive.get_or_insert((p, at));
            if let Some(negative) = first_negative {
                return Err(IndexFault::MixedSigns {
                    positive: (p, at),
                    negative,
                });
            }
            out.push(p as u32 - 1);
        }
    }
    if !drop.is_empty() {
        out = (0..n as u32).filter(|&k| !drop[k as usize]).collect();
    }
    Ok(out)
}

/// The 0-based position of the one part that `value` asks for among `n`
/// parts, as `x[[i]]` reads one column: a whole number from `base` to
/// `n - 1 + base`, where `base` is the host's first position (1 in R). A
/// negative position is out of range: one part is kept, never dropped. NaN is
/// a missing position.
pub fn position(value: f64, n: usize, base: u64) -> Result<u32, IndexFault> {
    if value.is_nan() {
        return Err(IndexFault::Na { at: 0 });
    }
    if value.is_infinite() || value.fract() != 0.0 {
        return Err(IndexFault::NotWhole { value, at: 0 });
    }
    let first = base as f64;
    if value < first || value > n as f64 - 1.0 + first {
        return Err(IndexFault::OutOfRange { value, at: 0 });
    }
    Ok((value - first) as u32)
}

/// The positions of `index` among `parts` parts, as [`positions`] gives them,
/// each asked for once: a part asked for twice is named by `name_of(p)` of its
/// position, the only name read. A logical index with a missing element holds
/// NA at the first ([`IndexFault::Na`]), as an index of columns is no
/// condition.
pub fn positions_once(
    index: Positions<'_>,
    parts: usize,
    name_of: impl Fn(usize) -> String,
) -> Result<Vec<u32>, IndexFault> {
    let at = positions(index, parts).map_err(|e| match (e, index) {
        (IndexFault::ConditionMissing { .. }, Positions::Logical { values, missing }) => {
            let at = values.iter().position(|&v| v == missing).unwrap_or(0);
            IndexFault::Na { at: at as u64 }
        }
        (e, _) => e,
    })?;
    let mut seen = vec![false; parts];
    if let Some(k) = at
        .iter()
        .position(|&p| std::mem::replace(&mut seen[p as usize], true))
    {
        return Err(IndexFault::Repeated {
            name: name_of(at[k] as usize),
            at: k as u64,
        });
    }
    Ok(at)
}

/// The 0-based positions of the parts named by `asked` among `names`, each
/// asked for once, and a name that two parts hold refused; `None` is a
/// missing name ([`positions_found()`]).
pub fn by_name<S: AsRef<str>>(asked: &[Option<&str>], names: &[S]) -> Result<Vec<u32>, IndexFault> {
    // The index scans the parts for a few names and hashes them for more.
    let index = NameIndex::new(names.len());
    let found: Vec<Option<Found>> = asked
        .iter()
        .map(|a| a.map(|name| index.find(name, |i| names[i].as_ref())))
        .collect();
    positions_found(&found, names.len(), |k| {
        asked[k].unwrap_or_default().to_string()
    })
}

/// The 0-based positions of `parts` parts that names asked for take, in the
/// order asked, from where the host found each: `found[k]` is `None` for a
/// missing name and otherwise where the parts hold the name. The first fault
/// in that order is the refusal: [`IndexFault::Na`], [`IndexFault::Unknown`]
/// for a name of no part, named by `name_of(k)`, [`IndexFault::Ambiguous`] for
/// a name that two parts hold, and [`IndexFault::Repeated`] for a part asked
/// for twice. [`by_name()`] finds the names by their text, and R's
/// binding by the addresses of their strings; both decide here.
pub fn positions_found(
    found: &[Option<Found>],
    parts: usize,
    name_of: impl Fn(usize) -> String,
) -> Result<Vec<u32>, IndexFault> {
    let mut seen = vec![false; parts];
    found
        .iter()
        .enumerate()
        .map(|(k, f)| {
            let at = k as u64;
            let name = || name_of(k);
            let p = match f.ok_or(IndexFault::Na { at })? {
                Found::One(p) => p,
                Found::Absent => return Err(IndexFault::Unknown { name: name(), at }),
                Found::Repeated(_) => return Err(IndexFault::Ambiguous { name: name(), at }),
            };
            if std::mem::replace(&mut seen[p], true) {
                return Err(IndexFault::Repeated { name: name(), at });
            }
            Ok(p as u32)
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    const NA: i32 = i32::MIN;

    fn ints(v: &[i32]) -> Positions<'_> {
        Positions::Integers {
            values: v,
            missing: NA,
        }
    }

    #[test]
    fn one_position_is_a_whole_number_among_the_parts() {
        assert_eq!(position(1.0, 5, 1), Ok(0));
        assert_eq!(position(5.0, 5, 1), Ok(4));
        assert_eq!(position(0.0, 5, 0), Ok(0));
        assert_eq!(
            position(6.0, 5, 1),
            Err(IndexFault::OutOfRange { value: 6.0, at: 0 })
        );
        assert_eq!(
            position(0.0, 5, 1),
            Err(IndexFault::OutOfRange { value: 0.0, at: 0 })
        );
        assert_eq!(
            position(-1.0, 5, 1),
            Err(IndexFault::OutOfRange { value: -1.0, at: 0 })
        );
        assert_eq!(
            position(1.5, 5, 1),
            Err(IndexFault::NotWhole { value: 1.5, at: 0 })
        );
        assert_eq!(position(f64::NAN, 5, 1), Err(IndexFault::Na { at: 0 }));
        assert!(matches!(
            position(f64::INFINITY, 5, 1),
            Err(IndexFault::NotWhole { .. })
        ));
        assert!(matches!(
            position(1.0, 0, 1),
            Err(IndexFault::OutOfRange { .. })
        ));
    }

    #[test]
    fn positive_and_negative_positions() {
        assert_eq!(positions(ints(&[3, 1]), 5), Ok(vec![2, 0]));
        assert_eq!(positions(ints(&[-1, -3]), 4), Ok(vec![1, 3]));
        assert_eq!(
            positions(Positions::Doubles(&[2.0, 4.0]), 4),
            Ok(vec![1, 3])
        );
    }

    #[test]
    fn faults_name_the_element_and_its_place() {
        assert_eq!(
            positions(ints(&[1, 151]), 150),
            Err(IndexFault::OutOfRange {
                value: 151.0,
                at: 1
            })
        );
        assert_eq!(
            positions(ints(&[0]), 3),
            Err(IndexFault::OutOfRange { value: 0.0, at: 0 })
        );
        assert_eq!(positions(ints(&[1, NA]), 3), Err(IndexFault::Na { at: 1 }));
        assert_eq!(
            positions(Positions::Doubles(&[1.5]), 3),
            Err(IndexFault::NotWhole { value: 1.5, at: 0 })
        );
        assert_eq!(
            positions(ints(&[3, 1, -2]), 5),
            Err(IndexFault::MixedSigns {
                positive: (3.0, 0),
                negative: (-2.0, 2)
            })
        );
        assert_eq!(
            positions(
                Positions::Logical {
                    values: &[1, 0],
                    missing: NA
                },
                3
            ),
            Err(IndexFault::Length { length: 2 })
        );
    }

    #[test]
    fn a_logical_index_with_missing_elements_counts_them() {
        let logical = |values| Positions::Logical {
            values,
            missing: NA,
        };
        assert_eq!(
            positions(logical(&[1, NA, 0, NA]), 4),
            Err(IndexFault::ConditionMissing { rows: 2 })
        );
        assert_eq!(
            IndexFault::ConditionMissing { rows: 2 }.code(),
            "condition_missing"
        );
        // The length is read first.
        assert_eq!(
            positions(logical(&[NA]), 2),
            Err(IndexFault::Length { length: 1 })
        );
        assert_eq!(positions(logical(&[1, 0, 1]), 3), Ok(vec![0, 2]));
        // An index of columns holds NA at its first missing element.
        assert_eq!(
            positions_once(logical(&[1, NA, NA]), 3, |p| ["a", "b", "c"][p].to_string()),
            Err(IndexFault::Na { at: 1 })
        );
    }

    #[test]
    fn a_part_asked_for_twice() {
        assert_eq!(
            by_name(&[Some("age"), Some("sex"), Some("age")], &["age", "sex"]),
            Err(IndexFault::Repeated {
                name: "age".into(),
                at: 2
            })
        );
        assert_eq!(
            positions_once(ints(&[2, 2]), 2, |p| ["a", "b"][p].to_string()),
            Err(IndexFault::Repeated {
                name: "b".into(),
                at: 1
            })
        );
        assert_eq!(
            by_name(&[Some("agee")], &["age"]),
            Err(IndexFault::Unknown {
                name: "agee".into(),
                at: 0
            })
        );
    }

    /// A name that two parts hold is refused, by the scan of a few names and by
    /// the hash of many, and the other names are found.
    #[test]
    fn a_name_of_two_parts_is_refused() {
        let parts: Vec<String> = ["a", "b", "a"]
            .into_iter()
            .map(String::from)
            .chain((0..20).map(|i| format!("c{i}")))
            .collect();
        let ambiguous = |at| IndexFault::Ambiguous {
            name: "a".to_string(),
            at,
        };
        assert_eq!(by_name(&[Some("a")], &parts), Err(ambiguous(0)));
        assert_eq!(by_name(&[Some("b")], &parts), Ok(vec![1]));
        let many: Vec<Option<&str>> = (parts[3..].iter().map(|p| Some(p.as_str())))
            .chain([Some("a")])
            .collect();
        assert_eq!(by_name(&many, &parts), Err(ambiguous(20)));
        let at: Vec<u32> = (3..23).collect();
        assert_eq!(by_name(&many[..20], &parts), Ok(at));
    }
}
