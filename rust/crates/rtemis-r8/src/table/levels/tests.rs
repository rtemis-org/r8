use super::*;
use crate::problem::R8Syntax;
use crate::problem::{Neutral, ValuesHidden};

const NA: i32 = i32::MIN;

fn codes<'a>(levels: &'a [&'a str], codes: &'a [i32]) -> HeldColumn<'a> {
    HeldColumn {
        name: "arm",
        cells: HeldCells::Codes { levels, codes },
        sensitive: false,
        declared_by: None,
    }
}

fn labels(made: &Releveled) -> Vec<&str> {
    made.levels.iter().map(|l| &**l).collect()
}

fn refusal(x: &HeldColumn<'_>, call: LevelsCall<'_>) -> LevelsRefusal {
    match relevel(x, &call) {
        Err(NotReleveled::Refused(r)) => *r,
        other => panic!("{other:?}"),
    }
}

fn text(x: &HeldColumn<'_>, call: LevelsCall<'_>) -> String {
    refusal(x, call).record(&R8Syntax).render(&R8Syntax)
}

#[test]
fn a_rename_merges_at_the_earliest_place_and_exchanges_names() {
    let x = codes(&["H", "P", "low", "pbo"], &[1, 2, NA, 4, 3]);
    let made = relevel(
        &x,
        &LevelsCall::Rename {
            from: &["pbo", "P", "H"],
            to: &["placebo", "placebo", "high"],
        },
    )
    .unwrap();
    assert_eq!(labels(&made), ["high", "placebo", "low"]);
    assert_eq!(made.codes, Some(vec![1, 2, NA, 2, 3]));
    let swap = LevelsCall::Rename {
        from: &["H", "P"],
        to: &["P", "H"],
    };
    let made = relevel(&x, &swap).unwrap();
    assert_eq!(labels(&made), ["P", "H", "low", "pbo"]);
    assert_eq!(made.codes, None);
    let merge = LevelsCall::Rename {
        from: &["H"],
        to: &["low"],
    };
    assert_eq!(refusal(&x, merge).code(), "levels_taken");
}

#[test]
fn a_list_of_levels_orders_adds_and_removes_the_unused() {
    let x = codes(&["a", "b", "c"], &[2, NA, 1]);
    let made = relevel(&x, &LevelsCall::Set(Some(&["d", "b", "a"]))).unwrap();
    assert_eq!(labels(&made), ["d", "b", "a"]);
    assert_eq!(made.codes, Some(vec![2, NA, 3]));
    let removed = made.removed.unwrap();
    assert_eq!(
        removed.record(&R8Syntax).render(&R8Syntax),
        "Level \"c\" of column `arm` was removed, since no cell holds it. [levels_removed]"
    );
    let removed = LevelsRemoved {
        levels: vec!["c".into(), "d".into()],
        sensitive: true,
        ..removed
    };
    assert_eq!(
        removed.record(&R8Syntax).headline,
        "2 levels of column `arm` were removed, since no cell holds them."
    );
    let made = relevel(&x, &LevelsCall::Set(Some(&["a", "b", "c", "d"]))).unwrap();
    assert_eq!((made.codes, made.removed), (None, None));
}

#[test]
fn texts_take_the_levels_of_the_call() {
    let cells = [Some("b"), None, Some("a"), Some("b")];
    let read = |i: usize| cells[i];
    let x = HeldColumn {
        cells: HeldCells::Texts(4, &read),
        ..codes(&[], &[])
    };
    let made = relevel(&x, &LevelsCall::Set(Some(&["b", "a", "z"]))).unwrap();
    assert_eq!(made.codes, Some(vec![1, NA, 2, 1]));
    assert_eq!(
        text(&x, LevelsCall::Set(None)),
        "`levels` must list the levels of column `arm`, in their order. [levels_not_stated]\n  \
         Suggestion: set_levels(x, column = arm, levels = [\"a\", \"b\"]) makes each string a level, in the order that you write"
    );
    assert_eq!(
        text(&x, LevelsCall::Set(Some(&["a"]))),
        "`levels` must hold every text in the cells of column `arm`, but it lacks \"b\" (2 cells). [levels_held]\n  \
         Suggestion: set_levels(x, column = arm, levels = [\"a\", \"b\"]) keeps every text"
    );
}

#[test]
fn a_refusal_names_the_mistake_and_the_call() {
    let x = codes(&["H", "P", "low"], &[1, 2, 2]);
    let rename = |from, to| LevelsCall::Rename { from, to };
    for (call, said) in [
        (
            LevelsCall::Set(Some(&["low", "H"])),
            "`levels` must hold every level in the cells of column `arm`, but it lacks \"P\" (2 cells). [levels_held]",
        ),
        (
            LevelsCall::Set(Some(&["H", "H"])),
            "`levels` must name each level once, but it names \"H\" twice. [levels_repeated]",
        ),
        (
            LevelsCall::Set(Some(&[])),
            "`levels` must hold at least one level. [levels_none]",
        ),
        (
            rename(&["Low"], &["l"]),
            "`from` must name levels of column `arm`, which has no level \"Low\". [levels_unknown]",
        ),
        (
            rename(&["H", "P"], &["l"]),
            "`to` must hold 2 names, one for each level in `from`, not 1. [levels_count]",
        ),
        (
            rename(&["H"], &["P"]),
            "`to` must give a new name, but column `arm` already has the level \"P\". [levels_taken]",
        ),
    ] {
        assert_eq!(text(&x, call).lines().next(), Some(said));
    }
    let doubles = HeldColumn {
        cells: HeldCells::Other(ColumnKind::Double),
        ..x
    };
    assert_eq!(
        text(&doubles, LevelsCall::Set(Some(&["a"]))),
        "Column `arm` must hold strings or be categorical, but it holds doubles. [levels_column_type]"
    );
    let declared = HeldColumn {
        declared_by: Some("t::Trial"),
        ..x
    };
    assert_eq!(
        refusal(&declared, LevelsCall::Set(None)).code(),
        "levels_declared"
    );
}

/// No message shows a level or a text of a sensitive column, or in a host that shows no
/// values, but for a name that the call gives.
#[test]
fn the_levels_of_a_sensitive_column_are_withheld() {
    let hidden = ValuesHidden {
        syntax: &Neutral,
        hidden: true,
    };
    for sensitive in [true, false] {
        let x = HeldColumn {
            sensitive,
            ..codes(&["secret", "b"], &[1, 1, 2])
        };
        let calls = [
            LevelsCall::Set(None),
            LevelsCall::Set(Some(&["b"])),
            LevelsCall::Rename {
                from: &["c"],
                to: &["d"],
            },
        ];
        for call in calls {
            let r = refusal(&x, call);
            let said = match sensitive {
                true => r.record(&R8Syntax).render(&R8Syntax),
                false => r.record(&hidden).render(&hidden),
            };
            assert!(!said.contains("secret"), "{said}");
        }
    }
}
