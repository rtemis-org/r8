//! The tests of the memory of a grouping of rows: the arrays that the rows
//! bound, the index of the groups of each path, and the refusal of each
//! function.
//!
//! And the fault of the argument `aggregates`.

use serde_json::{Value, json};

use super::*;
use crate::access::Json;
use crate::diagnostic::Diagnostic;
use crate::problem::r::RSyntax;

/// A lookup that holds no type.
struct NoTypes;

impl TypeLookup for NoTypes {
    fn find(&self, _: &QualifiedName) -> Option<&crate::ir::TypeDef> {
        None
    }
}

/// A budget of `function` under a stated limit of `limit` bytes, which reads
/// nothing.
fn stated(function: &'static str, limit: u64) -> Budget<'static> {
    Budget::with_reader(function, MemoryLimit::Bytes(limit), || {
        panic!("a stated limit reads nothing")
    })
}

/// The parts of the need of the refusal `r`.
fn parts_of(r: &MemoryRefusal) -> Vec<(&'static str, u64)> {
    match r {
        MemoryRefusal::Over { need, .. } => need.fixed_parts(),
        other => panic!("{other:?}"),
    }
}

/// The needs of `f` under a stated limit that rises from one byte to the
/// need of each refusal until `f` runs, each by part, and the result of `f`
/// at the last limit, with that limit.
fn needs_until_it_runs<T>(
    f: impl Fn(&Budget<'static>) -> Result<T, MemoryRefusal>,
) -> (Vec<Vec<(&'static str, u64)>>, T, u64) {
    let mut limit = 1;
    let mut needs = Vec::new();
    loop {
        match f(&stated("R8::summarize", limit)) {
            Ok(t) => return (needs, t, limit),
            Err(r) => {
                let parts = parts_of(&r);
                let total: u64 = parts.iter().map(|(_, b)| b).sum();
                assert!(total > limit, "{parts:?} under {limit} B");
                limit = total;
                needs.push(parts);
            }
        }
    }
}

/// A table of five rows: an id, a test, and a value.
fn labs() -> (TableDef, Value) {
    let def: TableDef = crate::ir::json::test_support::from_value(
        json!({
            "name": "Labs", "version": 1, "open": false,
            "columns": [
                {"name": "id", "type": {"kind": "integer"}},
                {"name": "test", "type": {"kind": "character"}},
                {"name": "value", "type": {"kind": "double"}},
            ],
        }),
        &crate::rules::NoLookup,
    )
    .unwrap();
    let v = json!({
        "$length": 5,
        "id": [2, 1, 2, 1, 3],
        "test": ["ldl", "hba1c", "hba1c", "ldl", "ldl"],
        "value": [1.0, 6.1, 7.0, 2.4, 3.1],
    });
    (def, v)
}

#[test]
fn the_grouping_counts_the_arrays_that_the_rows_of_x_bound() {
    use ColumnKind::*;
    let n = 1_000_000;
    // One column of integers: the groups, their copy, and the facts of each
    // group.
    assert_eq!(grouping_bytes(n, &[Some(Integer)]), n * 20);
    // One column of texts: the host's keys and their ranks besides.
    assert_eq!(grouping_bytes(n, &[Some(Character)]), n * 32);
    // Several columns: a key of each, and a double's numbers.
    assert_eq!(
        grouping_bytes(n, &[Some(Integer), Some(Double)]),
        n * (8 + 16 + 20)
    );
    // One factor: its codes are read as the integers are.
    assert_eq!(
        grouping_bytes(n, &[Some(Factor { ordered: false })]),
        n * 20
    );
}

#[test]
fn a_direct_index_of_one_key_of_integers_is_admitted_at_its_width() {
    // The keys 0 to 1000 and a missing key: 1002 places, each a count and a
    // first row of 4 bytes.
    let x = [0, 1000, 5, 0, i32::MIN];
    let (needs, groups, _) =
        needs_until_it_runs(|b| integer_groups(&x, None, 1, &Index::new(b)).map(Option::unwrap));
    assert_eq!(needs, [vec![(GROUP_INDEX, 1002 * 8)]]);
    assert_eq!(groups.ids, [0, 2, 1, 0, 3]);
    assert_eq!(groups.count, 4);
    // Beside the need that the budget holds, the index is one part more.
    let budget = stated("R8::summarize", 100 + 8015).holding(GROUPING, 100);
    let refused = integer_groups(&x, None, 1, &Index::new(&budget)).unwrap_err();
    assert_eq!(parts_of(&refused), [(GROUPING, 100), (GROUP_INDEX, 8016)]);
}

#[test]
fn a_factor_key_is_grouped_by_its_codes_in_the_order_of_its_levels() {
    // Levels out of alphabetical order, a missing cell, and a level without
    // a cell: the groups follow the levels, the missing last, as the keys of
    // each column order them.
    let def: TableDef = crate::ir::json::test_support::from_value(
        json!({
            "name": "Visits", "version": 1, "open": false,
            "columns": [{"name": "site", "type": {"kind": "factor_open"}}],
        }),
        &crate::rules::NoLookup,
    )
    .unwrap();
    let v = json!({
        "$length": 7,
        "site": {"levels": ["z", "a", "m", "b"], "codes": [3, 1, null, 2, 1, 3, 2]},
    });
    let groups = groups_of(Json::new(&v), &def, &["site"], 1, None)
        .unwrap()
        .unwrap();
    assert_eq!(groups.ids, [2, 0, 3, 1, 0, 2, 1]);
    assert_eq!(groups.first, [1, 3, 0, 2]);
    // The direct index of the codes equals the keys of each column, over
    // pseudorandom codes of 5 levels on 1 and 4 threads.
    let mut s = 99u64;
    let codes: Vec<i32> = (0..(4 << 16))
        .map(|_| {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            match s % 6 {
                0 => i32::MIN,
                c => c as i32,
            }
        })
        .collect();
    let keys = [codes
        .iter()
        .map(|&c| keys::level_key(c, 5))
        .collect::<Vec<u64>>()];
    let budget = Budget::new("R8::summarize", MemoryLimit::Unlimited);
    let general = group_ids(&keys, codes.len(), &Index::new(&budget)).unwrap();
    for threads in [1, 4] {
        let direct = integer_groups(&codes, Some(5), threads, &Index::new(&budget))
            .unwrap()
            .unwrap();
        assert_eq!(direct.ids, general.ids, "{threads} threads");
        assert_eq!(direct.first, general.first, "{threads} threads");
        assert_eq!(direct.count, general.count, "{threads} threads");
    }
    // A code outside the levels leaves the grouping to the keys of each
    // column, which group it as a missing cell.
    let budget = Budget::new("R8::summarize", MemoryLimit::Unlimited);
    assert!(
        integer_groups(&[1, 0, 2], Some(2), 1, &Index::new(&budget))
            .unwrap()
            .is_none()
    );
    assert!(
        integer_groups(&[1, 3, 2], Some(2), 1, &Index::new(&budget))
            .unwrap()
            .is_none()
    );
}

#[test]
fn the_table_of_host_keys_places_each_key_at_its_first_row_and_admits_each_growth() {
    // 2^17 keys of up to 2^15 addresses 16 bytes apart, as R's objects lie,
    // and 0, a missing cell, in every ninth row: each key takes the place of
    // its first row, and the table doubles from 4 slots to 2^16.
    let n = 1 << 17;
    let mut s = 0x2545_f491_4f6c_dd1du64;
    let keys: Vec<usize> = (0..n)
        .map(|r| {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            if r % 9 == 0 {
                0
            } else {
                0x1000 + 16 * (s % (1 << 15)) as usize
            }
        })
        .collect();
    let mut seen: HashMap<usize, u32> = HashMap::new();
    let want: Vec<u32> = keys
        .iter()
        .map(|&h| {
            let next = seen.len() as u32;
            if h == 0 {
                u32::MAX
            } else {
                *seen.entry(h).or_insert(next)
            }
        })
        .collect();
    // Places by number of first appearance, in two calls, as a grouping
    // reads its keys by blocks.
    let run = |index: &Index<'_>| {
        let mut table = HostKeys::new(4, index)?;
        let mut out = vec![0u32; n];
        let mut next = 0u32;
        for (lo, hi) in [(0, n / 3), (n / 3, n)] {
            table.places(
                |i| keys[lo + i],
                &mut out[lo..hi],
                index,
                |_| {
                    next += 1;
                    Ok(next - 1)
                },
            )?;
        }
        Ok((table, out))
    };
    let budget = Budget::new("R8::summarize", MemoryLimit::Unlimited);
    let index = Index::new(&budget);
    let (table, out) = run(&index).unwrap();
    assert_eq!(out, want);
    assert_eq!(table.len, seen.len());
    assert_eq!(table.slots.len(), 1 << 16);
    // The index holds the slots and 4 bytes for each key that they can hold,
    // and after the release the 4 bytes alone.
    assert_eq!(index.held(), HostKeys::bytes_of(1 << 16, 4));
    table.release(&index);
    assert_eq!(index.held(), (1 << 16) / 4 * 3 * 4);
    // Under a limit: the first table, then each doubling beside the table
    // before it.
    let (needs, _, _) = needs_until_it_runs(|b| run(&Index::new(b)).map(|_| ()));
    let table = |slots: usize| HostKeys::bytes_of(slots, 4);
    let mut want = vec![vec![(GROUP_INDEX, table(4))]];
    want.extend((2..16).map(|k| vec![(GROUP_INDEX, table(1 << k) + table(2 << k))]));
    assert_eq!(needs, want);
}

#[test]
fn the_threads_of_a_direct_index_admit_the_counts_of_each_thread() {
    // 4 threads, each with a count of each of the 1001 places, beside the
    // count of the whole.
    let rows: usize = 4 << 16;
    let x: Vec<i32> = (0..rows).map(|r| (r % 1000) as i32).collect();
    let (needs, groups, _) =
        needs_until_it_runs(|b| integer_groups(&x, None, 4, &Index::new(b)).map(Option::unwrap));
    assert_eq!(needs, [vec![(GROUP_INDEX, 1001 * 4 * (1 + 4))]]);
    assert_eq!(groups.count, 1000);
    assert!(
        groups
            .ids
            .iter()
            .enumerate()
            .all(|(r, &g)| g as usize == r % 1000)
    );
}

#[test]
fn the_direct_index_of_several_keys_is_admitted_at_the_groups_times_the_places() {
    // The first key: one group so far times 4 places, 2 values, `NaN`, and a
    // missing key; the second: its 2 groups times 503 places.
    let keys = [vec![10u64, 11, 10, 11], vec![0, 500, 500, 0]];
    let (needs, groups, _) = needs_until_it_runs(|b| group_ids(&keys, 4, &Index::new(b)));
    assert_eq!(
        needs,
        [vec![(GROUP_INDEX, 4 * 4)], vec![(GROUP_INDEX, 2 * 503 * 4)]]
    );
    assert_eq!(groups.ids, [0, 3, 1, 2]);
}

#[test]
fn a_hash_of_the_keys_is_admitted_before_each_growth() {
    // 100 keys too far apart for a direct index: each growth of the hash, an
    // entry of 24 bytes and a byte of control a bucket, admits its table after
    // the growth beside the table before it, which it holds while it moves
    // the entries.
    let keys = [(0..100u64).map(|k| k << 40).collect::<Vec<_>>()];
    let (needs, groups, _) = needs_until_it_runs(|b| group_ids(&keys, 100, &Index::new(b)));
    let table = |buckets: u64| buckets * 25 + 16;
    let growths: Vec<u64> = [(0, 4), (4, 8), (8, 16), (16, 32), (32, 64), (64, 128)]
        .iter()
        .map(|&(before, after)| if before == 0 { 0 } else { table(before) } + table(after))
        .collect();
    assert_eq!(
        needs,
        growths
            .iter()
            .map(|&b| vec![(GROUP_INDEX, b)])
            .collect::<Vec<_>>()
    );
    assert_eq!(groups.count, 100);
    assert!(groups.ids.iter().enumerate().all(|(r, &g)| g as usize == r));
}

#[test]
fn a_failed_reservation_of_the_index_is_the_refusal_of_the_index_of_the_groups() {
    // 2^59 places of 4 bytes, under no limit: the budget admits them, and the
    // allocator refuses them.
    let budget = Budget::with_reader("R8::summarize", MemoryLimit::Unlimited, || {
        panic!("no limit reads nothing")
    });
    let r = places_numbered(&[], 1 << 59, |_| 0, &Index::new(&budget)).unwrap_err();
    assert_eq!(
        r,
        MemoryRefusal::Failed {
            part: GROUP_INDEX,
            bytes: 1 << 61
        }
    );
    let m = GroupingMemory {
        function: "R8::summarize".into(),
        memory: r,
        rows: 5,
        keys: vec!["id".into()],
    };
    let d = Diagnostic::refusal(&m, &RSyntax);
    assert_eq!(d.code, "summarize_memory");
    assert!(
        d.headline
            .starts_with("`r8summarize()` ran out of memory: it needed at least "),
        "{}",
        d.headline
    );
    assert_eq!(d.detail.as_deref(), Some("  `x` has 5 rows."));
    assert_eq!((d.expected, d.received), (None, None));
    assert_eq!(d.suggestions.len(), 1);
    assert!(
        d.suggestions[0]
            .gloss
            .starts_with("use fewer rows or columns")
    );
}

#[test]
fn a_grouping_of_texts_admits_their_hash_and_ranks_and_its_refusal_names_the_call() {
    let (def, v) = labs();
    let by = ["test"];
    let refusal = |function: &'static str, limit: u64| match groups_of(
        Json::new(&v),
        &def,
        &by,
        1,
        Some(&stated(function, limit)),
    ) {
        Err(NotGrouped::Memory(m)) => *m,
        other => panic!("{:?}", other.map(|g| g.map(|g| g.count))),
    };
    let m = refusal("R8::summarize", 1);
    assert_eq!(m.rows, 5);
    assert_eq!(m.keys, ["test"]);
    let parts = parts_of(&m.memory);
    assert_eq!(parts.len(), 1);
    assert_eq!(parts[0].0, GROUP_INDEX);
    let d = Diagnostic::refusal(&m, &RSyntax);
    assert_eq!(d.code, "summarize_memory");
    assert_eq!(d.function.as_deref(), Some("R8::summarize"));
    assert!(
        d.headline.starts_with("The summary needs about ")
            && d.headline.ends_with(
                " of memory, more than the 1 B that the setting \"memory_limit\" admits."
            ),
        "{}",
        d.headline
    );
    let received = d.received.and_then(|r| r.text).unwrap();
    assert!(
        received.ends_with(" for the index of the groups; the 5 rows of `x` by `test`"),
        "{received}"
    );
    // One key: the setting is the only suggestion.
    assert_eq!(d.suggestions.len(), 1);
    // The map and `r8set()` refuse with codes of their own.
    let map = Diagnostic::refusal(&refusal("R8::map", 1), &RSyntax);
    assert_eq!(map.code, "map_memory");
    assert!(map.headline.starts_with("The map needs about "));
    let set = Diagnostic::refusal(&refusal("R8::set", 1), &RSyntax);
    assert_eq!(set.code, "set_memory");
    assert!(set.headline.starts_with("The computation needs about "));
    // The hash grows, and the ranks of the two texts follow it.
    let (needs, groups, _) = needs_until_it_runs(|b| {
        groups_of(Json::new(&v), &def, &by, 1, Some(b)).map_err(|e| match e {
            NotGrouped::Memory(m) => m.memory,
            other => panic!("{other:?}"),
        })
    });
    assert!(needs.len() > 1, "{needs:?}");
    assert!(needs.iter().all(|n| n.len() == 1 && n[0].0 == GROUP_INDEX));
    assert_eq!(groups.unwrap().ids, [1, 0, 0, 1, 1]);
}

#[test]
fn a_computation_by_keys_admits_the_arrays_of_the_rows_then_the_index_and_keeps_the_largest_share()
{
    let (def, v) = labs();
    let by = ["id", "test"];
    let expr = Logic::from_value(&json!({"val": ["value"]})).unwrap();
    let run = |budget: &Budget<'_>| {
        compute_grouped_into(
            Json::new(&v),
            &def,
            Grouping::By(&by, Some(budget)),
            &[&expr],
            &[],
            &NoTypes,
            &NoFunctions,
            false,
            1,
            &mut OwnColumns,
            None,
        )
        .map_err(|e| match e {
            NotComputed::Memory(m) => {
                assert_eq!(m.keys, by);
                m.memory
            }
            other => panic!("{other:?}"),
        })
    };
    let (needs, out, limit) = needs_until_it_runs(|b| run(b).map(|o| o.columns.len()));
    // 5 rows by a key of integers and a key of texts: 8 + 8 + 20 bytes a row
    // for the arrays, which the grouping holds as it admits the index.
    let arrays = grouping_bytes(5, &[Some(ColumnKind::Integer), Some(ColumnKind::Character)]);
    assert_eq!(arrays, 5 * 36);
    assert_eq!(needs[0], [(GROUPING, arrays)]);
    assert!(needs.len() > 1);
    assert!(
        needs[1..]
            .iter()
            .all(|n| n.len() == 2 && n[0] == (GROUPING, arrays) && n[1].0 == GROUP_INDEX)
    );
    assert_eq!(out, 1);
    // At the need of the last refusal, the call runs with the facts of the
    // message of its largest need.
    let budget = stated("R8::summarize", limit);
    run(&budget).unwrap();
    assert_eq!(budget.share().unwrap().need.total(), limit);
    // A budget that holds the arrays in its need does not count them again.
    assert!(
        groups_of(
            Json::new(&v),
            &def,
            &by,
            1,
            Some(&stated("R8::summarize", limit - arrays))
        )
        .is_ok()
    );
}

#[test]
fn a_computation_by_a_factor_admits_its_rows_at_the_width_of_a_key_of_integers() {
    let def: TableDef = crate::ir::json::test_support::from_value(
        json!({
            "name": "Visits", "version": 1, "open": false,
            "columns": [
                {"name": "site", "type": {"kind": "factor_open"}},
                {"name": "value", "type": {"kind": "double"}},
            ],
        }),
        &crate::rules::NoLookup,
    )
    .unwrap();
    let v = json!({
        "$length": 7,
        "site": {"levels": ["z", "a", "m"], "codes": [3, 1, null, 2, 1, 3, 2]},
        "value": [1.0, 6.1, 7.0, 2.4, 3.1, 0.5, 4.2],
    });
    let expr = Logic::from_value(&json!({"val": ["value"]})).unwrap();
    let run = |budget: &Budget<'_>| {
        compute_grouped_into(
            Json::new(&v),
            &def,
            Grouping::By(&["site"], Some(budget)),
            &[&expr],
            &[],
            &NoTypes,
            &NoFunctions,
            false,
            1,
            &mut OwnColumns,
            None,
        )
        .map_err(|e| match e {
            NotComputed::Memory(m) => m.memory,
            other => panic!("{other:?}"),
        })
    };
    // 7 rows by a factor: 20 bytes a row for the arrays, as for a key of
    // integers, then the index of the groups.
    let (needs, _, limit) = needs_until_it_runs(|b| run(b).map(|o| o.columns.len()));
    let arrays = grouping_bytes(7, &[Some(ColumnKind::Factor { ordered: false })]);
    assert_eq!(arrays, 7 * 20);
    assert_eq!(needs[0], [(GROUPING, arrays)]);
    // The call runs at its need and is refused one byte below it.
    assert!(run(&stated("R8::summarize", limit)).is_ok());
    let refused = run(&stated("R8::summarize", limit - 1)).unwrap_err();
    assert_eq!(
        parts_of(&refused).iter().map(|(_, b)| b).sum::<u64>(),
        limit
    );
}

#[test]
fn a_grouping_without_a_budget_is_bounded_by_the_address_space_alone() {
    let (def, v) = labs();
    let groups = groups_of(Json::new(&v), &def, &["id", "test"], 1, None)
        .unwrap()
        .unwrap();
    assert_eq!(groups.ids, [3, 0, 2, 1, 4]);
}

#[test]
fn few_groups_and_many_have_the_sizes_and_first_rows_of_one_count_a_group() {
    use crate::rules::rows::Groups;
    // Each count of groups numbers its rows by a sequence of pseudorandom
    // numbers, with rows outside a multiple of four.
    for count in [1usize, 5, 4096, 4097] {
        let mut s = 12345u64;
        let ids: Vec<u32> = (0..3 * count + 3)
            .map(|_| {
                s ^= s << 13;
                s ^= s >> 7;
                s ^= s << 17;
                (s % count as u64) as u32
            })
            .chain(0..count as u32)
            .collect();
        let mut sizes = vec![0usize; count];
        let mut first = vec![u32::MAX; count];
        for (r, &k) in ids.iter().enumerate() {
            if sizes[k as usize] == 0 {
                first[k as usize] = r as u32;
            }
            sizes[k as usize] += 1;
        }
        let groups = Groups::new(ids, count, GROUPING).unwrap();
        assert_eq!(groups.sizes().collect::<Vec<_>>(), sizes, "{count} groups");
        assert_eq!(groups.first, first, "{count} groups");
        assert_eq!(groups.shown, first, "{count} groups");
        assert_eq!(groups.largest(), *sizes.iter().max().unwrap());
    }
}

/// An expression without a summary at its top gives a value for each row, one of summaries
/// alone one value, and a refused one neither.
#[test]
fn an_expression_gives_one_value_or_one_for_every_row() {
    let def: TableDef = crate::ir::json::test_support::from_value(
        json!({"name": "T", "version": 1, "columns": [
            {"name": "x", "type": {"kind": "double"}},
            {"name": "s", "type": {"kind": "character"}},
        ]}),
        &crate::rules::NoLookup,
    )
    .unwrap();
    let table = json!({"$length": 2, "x": [1.0, 2.0], "s": ["a", "b"]});
    let gives = |e: serde_json::Value| {
        let e = Logic::from_value(&e).unwrap();
        gives_every_row(Json::new(&table), &def, &e, &NoTypes)
    };
    let x = || json!({"val": ["x"]});
    let max = || json!({"max": [x()]});
    assert!(gives(x()));
    assert!(gives(json!({"/": [x(), max()]})));
    assert!(!gives(max()));
    assert!(!gives(json!({"/": [max(), {"min": [x()]}]})));
    // A refused expression, and a name of no column.
    assert!(!gives(json!({"*": [{"val": ["s"]}, 2]})));
    assert!(!gives(json!({"val": ["y"]})));
}

/// The argument `aggregates` is refused at its first fault: one `calc()`
/// value, no list, an entry that is no `calc()` value, which is the argument
/// `by` where it is named `by`, and the first entry `by` of text.
#[test]
fn aggregates_are_refused_at_their_first_fault() {
    let entry = |name, calc, text| AggregateEntry { name, calc, text };
    let fault = |e: &[AggregateEntry<'_>]| aggregates_fault(Aggregates::Entries(e));
    assert_eq!(
        aggregates_fault(Aggregates::OneCalc),
        Some(AggregatesFault::OneCalc)
    );
    assert_eq!(
        aggregates_fault(Aggregates::Other),
        Some(AggregatesFault::NotCalcs)
    );
    assert_eq!(
        fault(&[entry("m", true, false), entry("", true, false)]),
        None
    );
    assert_eq!(
        fault(&[entry("m", true, false), entry("k", false, false)]),
        Some(AggregatesFault::NotCalc { at: 1 })
    );
    assert_eq!(
        fault(&[entry("by", false, false), entry("k", false, false)]),
        Some(AggregatesFault::By { at: 0 })
    );
    assert_eq!(
        fault(&[entry("m", true, false), entry("by", true, true)]),
        Some(AggregatesFault::By { at: 1 })
    );
    // An entry `by` of an expression is a computed column of that name, and
    // only the first entry `by` is read for text.
    assert_eq!(fault(&[entry("by", true, false)]), None);
    assert_eq!(
        fault(&[entry("by", true, false), entry("by", true, true)]),
        None
    );
}

/// `selection()` gives each selected column by its position in the value, in
/// selection order.
#[test]
fn a_selection_gives_each_column_by_its_position_in_selection_order() {
    let (def, v) = labs();
    let each = |e: Value| {
        let call = Logic::from_value(&e).unwrap();
        selection(Json::new(&v), &def, &call).map(|(at, _)| at)
    };
    assert_eq!(
        each(json!({"each": ["names", ["value", "id"]]})).unwrap(),
        [2, 0]
    );
    assert_eq!(
        each(json!({"each": ["base_type", ["character", "double"]]})).unwrap(),
        [1, 2]
    );
    assert_eq!(each(json!({"each": []})).unwrap(), [0, 1, 2]);
    // A selection of no column is refused.
    assert!(matches!(
        each(json!({"each": ["starts_with", ["z"]]})),
        Err(NotComputed::Entry { at: 0, .. })
    ));
}

/// An expansion whose `each()` calls select by `names` reads its named columns
/// alone ([`crate::rules::each::named_columns()`]), and gives what the expansion over
/// every column of the table gives, its refusals included, for declared
/// columns and for a column outside the type.
#[test]
fn an_expansion_by_names_gives_what_an_expansion_over_every_column_gives() {
    let (mut def, mut v) = labs();
    def.open = true;
    v["ratio"] = json!([0.5, 0.1, 0.2, 0.3, 0.4]);
    v["$columns"] = json!({"ratio": {"kind": "double"}});
    let cases = [
        (
            json!({"mean": [{"each": ["names", ["value", "ratio"]]}]}),
            true,
        ),
        (
            json!({"mean": [{"each": ["names", ["value", "ratio"], "exclude", ["ratio"]]}]}),
            true,
        ),
        (
            json!({"mean": [{"each": ["names", ["value", "ratio"], "base_type", ["double"]]}]}),
            true,
        ),
        // Refused: a key, an unknown name, a base type, and no column.
        (json!({"mean": [{"each": ["names", ["id"]]}]}), true),
        (json!({"mean": [{"each": ["names", ["valeu"]]}]}), true),
        (
            json!({"mean": [{"each": ["names", ["test"], "base_type", ["double"]]}]}),
            true,
        ),
        (json!({"mean": [{"each": ["names", []]}]}), true),
        (
            json!({"mean": [{"each": ["base_type", ["double"]]}]}),
            false,
        ),
    ];
    let named = |n: &[&str]| {
        let n: Vec<String> = n.iter().map(|s| s.to_string()).collect();
        named_selectable(Json::new(&v), &def, &n).unwrap()
    };
    assert_eq!(named(&["ratio", "value"]).map(|c| c.len()), Some(2));
    assert!(named(&["ratio", "valeu"]).is_none());
    for (e, named) in cases {
        let e = Logic::from_value(&e).unwrap();
        let entries = [Entry {
            name: None,
            expr: &e,
            names: None,
        }];
        assert_eq!(
            crate::rules::each::named_columns(&entries).is_some(),
            named,
            "{e:?}"
        );
        let every = selectable(Json::new(&v), &def).unwrap();
        for naming in [Naming::Entries, Naming::Columns] {
            let got = expand(Json::new(&v), &def, &["id"], &entries, naming);
            let want = crate::rules::each::expand(&entries, &every, &["id"], naming);
            match (got, want) {
                (Ok(g), Ok(w)) => assert_eq!(g, w, "{e:?}"),
                (Err(NotComputed::Entry { at, errors }), Err((w_at, w_errors))) => {
                    assert_eq!((at, errors), (w_at, w_errors), "{e:?}")
                }
                (g, w) => panic!("{e:?}: {g:?} against {w:?}"),
            }
        }
    }
}

/// What a call gives in place of one value, as the call's message states it.
#[test]
fn a_result_that_is_no_value_of_a_call_is_worded() {
    for (given, text) in [
        (
            NotCallValue::Count(1_500),
            "the function gives 1,500 values, and a call gives one",
        ),
        (
            NotCallValue::CivilFraction(1.5),
            "the function gives a civil date-time of 1.5 microseconds, which is not a whole number of microseconds",
        ),
        (
            NotCallValue::Kind,
            "the function gives a value that is not a logical, a number, a string, a date, or a date-time",
        ),
    ] {
        assert_eq!(given.to_string(), text);
    }
}

/// The refusal of a column outside an aggregate shows an aggregate that takes
/// the column, for a column of each base type, and none where neither the mean
/// nor the first cell is one.
#[test]
fn the_refusal_of_a_column_outside_an_aggregate_shows_one_that_takes_it() {
    let types = [
        (json!({"kind": "logical"}), Some("first(x)")),
        (json!({"kind": "integer"}), Some("mean(x)")),
        (json!({"kind": "position"}), None),
        (json!({"kind": "double"}), Some("mean(x)")),
        (json!({"kind": "character"}), Some("first(x)")),
        (json!({"kind": "raw"}), None),
        (json!({"kind": "date"}), Some("first(x)")),
        (json!({"kind": "posixct", "zone": "UTC"}), Some("first(x)")),
        (json!({"kind": "posixct_open"}), Some("first(x)")),
        (json!({"kind": "civil_datetime"}), Some("first(x)")),
        (
            json!({"kind": "factor", "levels": ["a", "b"]}),
            Some("first(x)"),
        ),
        (json!({"kind": "factor_open"}), Some("first(x)")),
        (json!({"kind": "semi_structured"}), None),
        (json!({"kind": "vec", "element": {"kind": "double"}}), None),
    ];
    let x = Logic::from_value(&json!({"val": ["x"]})).unwrap();
    let mut wrong = Vec::new();
    for (ty, example) in types {
        for ty in [ty.clone(), crate::ir::json::test_support::nullable(ty)] {
            let def: Result<TableDef, _> = crate::ir::json::test_support::from_value(
                json!({"name": "T", "version": 1, "columns": [{"name": "x", "type": ty}]}),
                &crate::rules::NoLookup,
            );
            let def = match def {
                Ok(def) => def,
                Err(e) => {
                    wrong.push(format!("{ty}: {e:?}"));
                    continue;
                }
            };
            let columns = &def.columns[..];
            let errors = compile_calc(&x, &columns, &NoTypes, true, None, None)
                .err()
                .unwrap();
            let refusal = errors.iter().find(|e| e.code == "calc_summary").unwrap();
            let want = match example {
                Some(e) => format!("`x` must be inside an aggregate, such as `{e}`"),
                None => "`x` must be inside an aggregate".to_string(),
            };
            let got = refusal.fault.first_sentence(&RSyntax);
            if got != want {
                wrong.push(format!("{ty}: {got}"));
            }
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}
