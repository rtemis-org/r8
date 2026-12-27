//! What a sample of rows holds: the rows of the smallest scores, the least number of
//! rows of each group, and the same rows for one seed.

use super::SampleGroups;
use crate::memory::MemoryLimit;
use crate::table::owned::chart_tests::{NONE, integers, table};
use crate::table::owned::{Settings, Table};
use crate::table::row_scores::RowScores;

/// A table of the groups `g`.
fn of_groups(g: &[i32]) -> Table {
    table(vec![("g", integers(g))], Vec::new())
}

fn sample(x: &Table, n: usize, among: Option<&[u32]>, at_least: Option<usize>) -> Vec<u32> {
    let groups = at_least.map(|at_least| SampleGroups {
        by: &["g"],
        at_least,
    });
    let made = x.rows_sampled(n, 6, among, groups, &Settings::default());
    made.unwrap_or_else(|e| panic!("{e:#}"))
}

/// The rows `rows` in the order of their scores.
fn by_score(rows: impl Iterator<Item = u32>) -> Vec<u32> {
    let mut scores = RowScores::new(6);
    let mut rows: Vec<u32> = rows.collect();
    rows.sort_by_cached_key(|&r| scores.of(r.into()));
    rows
}

fn in_order(mut rows: Vec<u32>) -> Vec<u32> {
    rows.sort_unstable();
    rows
}

/// The rows of each group of `g` in the sample `rows`.
fn counts(g: &[i32], rows: &[u32]) -> std::collections::BTreeMap<i32, usize> {
    let mut counts = std::collections::BTreeMap::new();
    rows.iter()
        .for_each(|&r| *counts.entry(g[r as usize]).or_insert(0) += 1);
    counts
}

#[test]
fn a_sample_is_the_rows_of_the_smallest_scores_in_order() {
    let x = of_groups(&vec![0; 1_000]);
    let every = by_score(0..1_000);
    for n in [0, 1, 7, 100, 999] {
        assert_eq!(
            sample(&x, n, None, None),
            in_order(every[..n].to_vec()),
            "{n}"
        );
    }
    let whole: Vec<u32> = (0..1_000).collect();
    assert_eq!(sample(&x, 1_000, None, None), whole);
    assert_eq!(sample(&x, usize::MAX, None, Some(3)), whole);
    let other = x.rows_sampled(100, 7, None, None, &Settings::default());
    assert_ne!(other.unwrap(), sample(&x, 100, None, None));
}

#[test]
fn a_filter_keeps_the_rows_of_a_sample_that_it_selects() {
    let x = of_groups(&vec![0; 5_000]);
    let kept: Vec<u32> = (0..5_000).filter(|r| r % 3 != 0).collect();
    let before = sample(&x, 400, None, None);
    let after = sample(&x, 400, Some(&kept), None);
    assert_eq!(after.len(), 400);
    let stay = before.iter().filter(|r| *r % 3 != 0);
    assert!(stay.clone().count() > 200);
    assert!(stay.clone().all(|r| after.binary_search(r).is_ok()));
    assert!(after.iter().all(|r| r % 3 != 0));
    // The order of the rows to choose from and a repeat change nothing.
    let turned: Vec<u32> = kept.iter().rev().chain(&kept[..9]).copied().collect();
    assert_eq!(sample(&x, 400, Some(&turned), None), after);
    assert_eq!(sample(&x, 5_000, Some(&turned), None), kept);
    assert!(sample(&x, 5, Some(&[]), None).is_empty());
}

#[test]
fn each_group_has_its_least_number_where_there_is_room() {
    // Of 10,000 rows, 9,950 of the group 0, 40 of 1, 7 of 2, and 3 without a key.
    let g: Vec<i32> = (0..10_000)
        .map(|i| match i % 1_000 {
            5 | 105 | 205 | 305 => 1,
            7 if i < 7_000 => 2,
            9 if i < 3_000 => NONE,
            _ => 0,
        })
        .collect();
    let x = of_groups(&g);
    let made = sample(&x, 500, None, Some(20));
    let of = counts(&g, &made);
    assert_eq!(made.len(), 500);
    assert!(of[&1] >= 20 && of[&2] == 7 && of[&NONE] == 3 && of[&0] > 400);
    // The rows of a group are those of its smallest scores.
    let ones = by_score((0..10_000).filter(|&r| g[r as usize] == 1));
    let chosen: Vec<u32> = made
        .iter()
        .copied()
        .filter(|&r| g[r as usize] == 1)
        .collect();
    assert_eq!(chosen, in_order(ones[..chosen.len()].to_vec()));
    // Beside the least number, the rows are those of the smallest scores of every row.
    let least: Vec<u32> = [0, 1, 2, NONE]
        .iter()
        .flat_map(|&k| {
            let rows = by_score((0..10_000).filter(|&r| g[r as usize] == k));
            rows.into_iter().take(20)
        })
        .collect();
    let others = by_score((0..10_000).filter(|r| !least.contains(r)));
    let want = [&least[..], &others[..500 - least.len()]].concat();
    assert_eq!(made, in_order(want));
}

#[test]
fn groups_without_room_share_the_sample_evenly() {
    // Eight groups of 100 rows, and one of 2.
    let g: Vec<i32> = (0..802).map(|i| if i < 2 { 8 } else { i % 8 }).collect();
    let x = of_groups(&g);
    // 2 rows of the small group, and 60 for eight groups: 7 each, and 4 of them 8.
    let made = sample(&x, 62, None, Some(50));
    let of = counts(&g, &made);
    assert_eq!((made.len(), of.len(), of[&8]), (62, 9, 2));
    let mut of_large: Vec<usize> = (0..8).map(|k| of[&k]).collect();
    // The rows left over go to the groups whose eighth row has the smallest score.
    let eighth = |k: i32| by_score((0..802).filter(|&r| g[r as usize] == k))[7];
    let next = by_score((0..8).map(eighth));
    for r in &next[..4] {
        assert_eq!(of[&g[*r as usize]], 8);
    }
    of_large.sort_unstable();
    assert_eq!(of_large, [7, 7, 7, 7, 8, 8, 8, 8]);
    // Fewer rows than groups: one row each of the groups whose first has the least score.
    assert!(
        counts(&g, &sample(&x, 5, None, Some(50)))
            .values()
            .all(|&n| n == 1)
    );
}

#[test]
fn a_larger_sample_holds_the_smaller_and_threads_change_none() {
    let n = 300_000;
    let g: Vec<i32> = (0..n).map(|i: i32| i.wrapping_mul(7_919) % 211).collect();
    let x = of_groups(&g);
    let groups = SampleGroups {
        by: &["g"],
        at_least: 30,
    };
    let by = |n, threads| {
        let settings = Settings::default().with_threads(threads);
        let made = x.rows_sampled(n, 6, None, Some(groups), &settings);
        made.unwrap()
    };
    let mut smaller = Vec::new();
    for n in [100, 5_000, 6_330, 20_000] {
        let made = by(n, 1);
        assert_eq!(made.len(), n);
        assert_eq!(made, by(n, 4), "{n}");
        assert!(smaller.iter().all(|r| made.binary_search(r).is_ok()));
        smaller = made;
    }
}

#[test]
fn a_sample_refuses_what_the_table_lacks() {
    let x = of_groups(&[1, 1, 2]);
    let settings = Settings::default();
    let code = |among: Option<&[u32]>, by: &[&str]| {
        let groups = Some(SampleGroups { by, at_least: 1 });
        let made = x.rows_sampled(1, 6, among, groups, &settings);
        made.expect_err("a refusal").code().to_string()
    };
    assert_eq!(code(None, &["h"]), "unknown_column");
    assert_eq!(code(None, &["g", "g"]), "index_repeated");
    assert_eq!(code(Some(&[0, 3]), &["g"]), "index_out_of_range");
    let small = settings.with_memory_limit(MemoryLimit::Bytes(8));
    assert!(x.rows_sampled(1, 6, None, None, &small).is_err());
}
