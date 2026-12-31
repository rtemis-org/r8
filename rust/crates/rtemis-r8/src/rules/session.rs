//! The values that a session holds, which r8's text reads as `@name`:
//! [`SessionValues`] is the host's side, and [`enter`] gives the expression
//! that stands in the place of an `@name`.
//!
//! A constant enters with its kind, a list of constants as an array, and a
//! rule as its expression. The IR has no member for a session's value, so a
//! declaration, a hash, a document, and a print hold the value that the
//! session held when the text was read. A value of a workflow, which only a
//! run gives, enters as its path ([`Logic::Source`]).

use crate::diagnostic::{Object, Received};
use crate::ir::build::call;
use crate::ir::type_text::base_type_of;
use crate::ir::{FieldPath, Logic, Operator, RuleDef};
use crate::rules::fault::{ExprPlace, Fault, Part, Phrase, Shape, phrase};
use crate::rules::parse_fault::{ParseFault, skip_missing_fault, word_kind};
use crate::rules::{INTEGER_MIN, is_within_depth, too_deep_fault};
use rtemis_r8_parser::{ParseErrorKind, ParsedExpr, ParsedExprKind, SourceSpan};

/// A value that a session holds, as an expression reads it.
#[derive(Debug, Clone, PartialEq)]
pub enum SessionValue {
    /// A constant, or an array of constants.
    Constant(Logic),
    /// A saved rule. An expression takes a rule without `when`.
    Rule(Box<RuleDef>),
    /// A value that only a run gives, that of a workflow's parameter or of a step, by its path.
    Source(FieldPath),
    /// A value of another kind, such as a table, by its description, which the
    /// refusal states.
    Other(Received),
    /// A list with an item of another kind, such as a missing one, by the description of
    /// that item.
    OtherItem(Received),
    /// An integer, or a list with one, outside `-2_147_483_647..=2_147_483_647`, of a
    /// host whose integers are longer.
    IntegerOutOfRange,
}

/// The values that a host's session holds.
pub trait SessionValues {
    /// `path -> value`: the value of the name `path[0]`, or of its member at
    /// the names after it, as `@limits.upper` reads it; `None` where the
    /// session holds none.
    fn value(&self, path: &[&str]) -> Option<SessionValue>;

    /// The names that the session holds, of which a refusal suggests the
    /// nearest.
    fn names(&self) -> Vec<&str>;
}

/// The session of a text that stands without one, such as a rule of a
/// declaration: it holds no value.
#[derive(Debug, Clone, Copy)]
pub struct NoSession;

impl SessionValues for NoSession {
    fn value(&self, _: &[&str]) -> Option<SessionValue> {
        None
    }

    fn names(&self) -> Vec<&str> {
        Vec::new()
    }
}

/// `@name.member`, as a message writes it.
fn mark(names: &[&str]) -> Part {
    let path = FieldPath::session(names.iter().copied());
    Part::Expr(Box::new(Logic::Path(path)))
}

/// The refusal `fault` with the code `code` at `at`.
fn refusal(code: &'static str, at: SourceSpan, fault: Fault) -> Box<ParseFault> {
    Box::new(ParseFault {
        code,
        at,
        fault: Box::new(fault),
    })
}

/// The expression that stands in the place of the session's value `names` at
/// `at`, of at most `levels` levels, or the refusal of a name that the session
/// lacks, of a value that is no constant and no rule, of a rule with `when`,
/// and of a rule that nests too deep in its place.
pub(crate) fn enter(
    names: &[&str],
    at: SourceSpan,
    values: &dyn SessionValues,
    levels: u32,
) -> Result<Logic, Box<ParseFault>> {
    let entered = match values.value(names) {
        None => return Err(refusal("session_value_unknown", at, unknown(names, values))),
        Some(SessionValue::Constant(l)) if is_constant(&l) => l,
        Some(SessionValue::Constant(l)) => {
            let is_nan = matches!(&l, Logic::Double(x) if x.get().is_nan());
            let found = match &l {
                Logic::Double(x) => Part::Double(x.get()),
                Logic::Array(items) if !items.iter().any(is_nested) => {
                    Part::Words("a list with a number that is not finite")
                }
                _ => Part::Expr(Box::new(l)),
            };
            let fault = not_constant(names, found);
            let fault = match is_nan {
                true => fault.hint(phrase![
                    "give a number; ",
                    Part::Op(Operator::IsNan),
                    " finds the rows where a column is NaN"
                ]),
                false => fault,
            };
            return Err(refusal(NOT_CONSTANT, at, fault));
        }
        Some(SessionValue::Other(r)) => {
            // A null of a class is the missing value of a host, such as `r8.missing`.
            let is_missing = matches!(r.object, Object::Null) && r.class.is_some();
            let fault = not_constant(names, Part::Received(Box::new(r)));
            let fault = if is_missing {
                test_missing(fault)
            } else {
                fault
            };
            return Err(refusal(NOT_CONSTANT, at, fault));
        }
        Some(SessionValue::OtherItem(r)) => {
            let found = phrase!["a list that holds ", Part::Received(Box::new(r))];
            return Err(refusal(NOT_CONSTANT, at, not_constant(names, found)));
        }
        Some(SessionValue::IntegerOutOfRange) => {
            let kind = ParseErrorKind::IntegerOutOfRange;
            return Err(word_kind(&kind, at, ExprPlace::Rule));
        }
        Some(SessionValue::Source(path)) => Logic::Source(path),
        Some(SessionValue::Rule(rule)) => {
            let RuleDef {
                invariant, when, ..
            } = *rule;
            if let Some(when) = when {
                let fault = conditional_rule(Some(names), when, invariant);
                return Err(refusal("session_rule_conditional", at, fault));
            }
            invariant
        }
    };
    if !is_within_depth(&entered, levels) {
        return Err(refusal("too_deep", at, too_deep_fault()));
    }
    Ok(entered)
}

const NOT_CONSTANT: &str = "session_value_not_constant";

/// Whether `l` is a constant of an expression or an array of constants, each
/// integer in R8's domain.
fn is_constant(l: &Logic) -> bool {
    match l {
        Logic::Array(items) => items.iter().all(is_constant),
        Logic::Integer(i) => *i >= INTEGER_MIN,
        Logic::Double(x) => x.get().is_finite(),
        Logic::Null | Logic::Bool(_) | Logic::String(_) => true,
        Logic::Path(_)
        | Logic::Call { .. }
        | Logic::Closure(_)
        | Logic::Element(_)
        | Logic::Source(_) => false,
    }
}

/// Whether `l` is an expression or an array, and no single constant.
fn is_nested(l: &Logic) -> bool {
    matches!(l, Logic::Array(_)) || !is_constant(l)
}

/// The `skip_missing` of `op`, given as the session's value `names` at `at`: `true`, `false`,
/// or a value that only a run gives, whose type its workflow states; or the refusal of a name that the session lacks and of
/// a value that is neither `true` nor `false`.
pub(crate) fn skips_missing(
    op: Operator,
    names: &[&str],
    at: SourceSpan,
    values: &dyn SessionValues,
) -> Result<Logic, Box<ParseFault>> {
    let found: Phrase = match values.value(names) {
        None => return Err(refusal("session_value_unknown", at, unknown(names, values))),
        Some(SessionValue::Constant(b @ Logic::Bool(_))) => return Ok(b),
        Some(SessionValue::Source(path)) => return Ok(Logic::Source(path)),
        Some(SessionValue::Constant(l)) => Part::Expr(Box::new(l)).into(),
        Some(SessionValue::Rule(_)) => "a rule".into(),
        Some(SessionValue::Other(r)) => Part::Received(Box::new(r)).into(),
        Some(SessionValue::OtherItem(_)) => "a list".into(),
        Some(SessionValue::IntegerOutOfRange) => "an integer".into(),
    };
    Err(refusal("rule_na_rm", at, skip_missing_fault(op, found)))
}

/// The fault of a name, or of a member of a value, that the session lacks.
fn unknown(names: &[&str], values: &dyn SessionValues) -> Fault {
    let (first, members) = names.split_at(1);
    let wrong = |expected: Phrase| {
        Fault::required(Shape::Form, phrase![mark(names)], "must name", expected)
    };
    if !members.is_empty()
        && let Some(held) = values.value(first)
    {
        let held = match held {
            SessionValue::Constant(l) => Part::Expr(Box::new(l)),
            SessionValue::Source(_) => Part::Words("a value that the run gives"),
            SessionValue::Rule(_) => Part::Words("a rule"),
            SessionValue::IntegerOutOfRange => Part::Words("an integer"),
            SessionValue::Other(r) | SessionValue::OtherItem(r) => Part::Received(Box::new(r)),
        };
        return wrong(phrase!["a value that ", mark(first), " holds"]).hint(phrase![
            mark(first),
            " holds ",
            held
        ]);
    }
    let nearest = crate::name::nearest(first[0], values.names());
    let fault = wrong("a value that the session holds".into());
    match nearest {
        Some(n) => {
            let near: Vec<&str> = std::iter::once(n).chain(members.iter().copied()).collect();
            fault.hint(phrase!["write ", mark(&near)])
        }
        None => fault.hint("give the session a value of that name first, or write the value"),
    }
}

/// The fault of a value that an expression does not take.
fn not_constant(names: &[&str], found: impl Into<Phrase>) -> Fault {
    Fault::required(
        Shape::Form,
        phrase![mark(names)],
        "must hold",
        "one value, a list of values, or a rule",
    )
    .found(found)
}

/// `fault`, of a missing value, with the test that a comparison with one stands for.
fn test_missing(fault: Fault) -> Fault {
    fault.hint(phrase![
        "test for a missing value with ",
        Part::Token("is_missing()")
    ])
}

/// The fault of a rule with a condition where a call takes one condition, with the
/// expression that states both: the rule of the session's name `names`, or, without one, a
/// rule that the call writes.
pub fn conditional_rule(names: Option<&[&str]>, when: Logic, invariant: Logic) -> Fault {
    let (subject, verb): (Phrase, _) = match names {
        Some(names) => (mark(names).into(), "must hold"),
        None => ("the condition".into(), "must be"),
    };
    let condition = Part::Expr(Box::new(when.clone()));
    let either = call(
        Operator::Or,
        vec![call(Operator::Not, vec![when]), invariant],
    );
    Fault::required(
        Shape::Form,
        subject,
        verb,
        phrase!["a rule without ", Part::Token("when")],
    )
    .found(phrase!["a rule that applies only where ", condition])
    .hint(phrase!["write ", Part::Expr(Box::new(either))])
}

/// The keys and the lists of `each()` in the IR, from `args` of the text and
/// `read`, the same converted: a session's value among the names gives its
/// string, or the strings of its list in its place, and one after a key does the
/// same in the list of the key. An empty list among the names gives none, so that
/// `each(@columns)` of an empty list selects no column. Refuses another value.
pub(crate) fn each_arguments(
    args: &[ParsedExpr],
    read: Box<[Logic]>,
) -> Result<Box<[Logic]>, Box<ParseFault>> {
    let mut out: Vec<Logic> = Vec::with_capacity(read.len());
    for (e, l) in args.iter().zip(read) {
        out.push(match (e.kind(), l) {
            (ParsedExprKind::Array(items), Logic::Array(names)) => {
                let mut all = Vec::with_capacity(names.len());
                for (e, l) in items.iter().zip(names) {
                    match l {
                        l if !matches!(e.kind(), ParsedExprKind::SessionValue(_)) => all.push(l),
                        Logic::Array(more) if more.iter().all(is_string) => all.extend(more),
                        l if is_string(&l) => all.push(l),
                        l => return Err(not_strings(e, l)),
                    }
                }
                if out.last().and_then(Logic::as_str) == Some("base_type") {
                    for t in &mut all {
                        *t = base_type(t, e)?;
                    }
                }
                Logic::Array(all.into())
            }
            (_, l) => l,
        });
    }
    Ok(out.into())
}

/// The base type that the string `t` of the list `of` names in r8's text: the type of
/// `"string"` is `character` in the IR.
fn base_type(t: &Logic, of: &ParsedExpr) -> Result<Logic, Box<ParseFault>> {
    let word = t.as_str().unwrap_or_default();
    base_type_of(word)
        .map(|b| Logic::String(b.into()))
        .map_err(|right| {
            let what = phrase![super::fault::name("base_type"), " of ", Operator::Each];
            let right = Part::Str(right.to_string());
            let fault = Fault::required(Shape::Form, what, "must be", right)
                .found(Part::Str(word.to_string()));
            refusal("rule_each", of.span(), fault)
        })
}

fn is_string(l: &Logic) -> bool {
    matches!(l, Logic::String(_))
}

/// The refusal of `held`, the value of the session that `e` reads in
/// `each()`.
fn not_strings(e: &ParsedExpr, held: Logic) -> Box<ParseFault> {
    let names: Vec<&str> = match e.kind() {
        ParsedExprKind::SessionValue(names) => names.iter().map(|(n, _)| &**n).collect(),
        _ => Vec::new(),
    };
    let fault = Fault::required(
        Shape::Form,
        phrase![mark(&names), " in ", Operator::Each],
        "must hold",
        "a string or a list of strings",
    )
    .found(Part::Expr(Box::new(held)));
    refusal("rule_each", e.span(), fault)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::Object;
    use crate::ir::Double;
    use crate::name::Name;
    use crate::problem::Neutral;
    use crate::rules::{ExprPlace, parse};
    use std::collections::BTreeMap;

    /// A session of values by their paths, `limits.upper`.
    struct Session(BTreeMap<&'static str, SessionValue>);

    impl SessionValues for Session {
        fn value(&self, path: &[&str]) -> Option<SessionValue> {
            self.0.get(path.join(".").as_str()).cloned()
        }

        fn names(&self) -> Vec<&str> {
            self.0
                .keys()
                .copied()
                .filter(|n| !n.contains('.'))
                .collect()
        }
    }

    fn plain(text: &str) -> Logic {
        parse(text, ExprPlace::Rule, &NoSession).expect(text)
    }

    fn rule(when: Option<&str>, invariant: &str) -> SessionValue {
        SessionValue::Rule(Box::new(RuleDef {
            id: Some(Name::new("saved").expect("a name")),
            invariant: plain(invariant),
            when: when.map(plain),
            description: None,
            inherited_from: None,
        }))
    }

    fn session() -> Session {
        let constant = |text: &str| SessionValue::Constant(plain(text));
        let table = Received {
            class: Some("demo::Labs".into()),
            rows: Some(3),
            columns: Some(2),
            ..Received::of(Object::Table)
        };
        let limits = Received {
            class: Some("demo::Limits".into()),
            ..Received::of(Object::Value)
        };
        let nan = Logic::Double(Double::value(f64::NAN));
        Session(BTreeMap::from([
            ("cutoff", constant("10.0")),
            ("count", constant("18")),
            ("unknown", constant("missing")),
            ("sites", constant(r#"["north", "south"]"#)),
            ("site", constant(r#""north""#)),
            ("none_chosen", constant("[]")),
            ("numbers", constant("[1, 2]")),
            ("flag", constant("true")),
            ("keeps", constant("false")),
            (
                "asked",
                SessionValue::Source(FieldPath::new(&["asked"]).expect("a path")),
            ),
            ("limits", SessionValue::Other(limits)),
            ("limits.upper", constant("2.5")),
            ("labs", SessionValue::Other(table)),
            ("not_a_number", SessionValue::Constant(nan)),
            ("path", constant("crp")),
            ("adult", rule(None, "age >= 18 || consent")),
            ("diluted", rule(Some("crp > 200.0"), "dilution > 1.0")),
        ]))
    }

    fn reads(text: &str, same: &str) {
        let got = parse(text, ExprPlace::Rule, &session());
        assert_eq!(got, Ok(plain(same)), "{text}");
    }

    fn refuses(text: &str, code: &str, at: (u32, u32), sentence: &str) {
        let e = parse(text, ExprPlace::Rule, &session()).expect_err(text);
        assert_eq!(e.fault.sentence(&Neutral), sentence, "{text}");
        assert_eq!((e.code, (e.at.start, e.at.end)), (code, at), "{text}");
    }

    /// `@name` gives the tree of the text with the value in its place: the
    /// kind of a number, a list, a member, and a rule with its grouping.
    #[test]
    fn a_session_s_value_stands_in_the_place_of_its_name() {
        reads("crp >= @cutoff", "crp >= 10.0");
        reads("age >= @count", "age >= 18");
        reads("crp <= @limits.upper", "crp <= 2.5");
        reads("site in @sites", r#"site in ["north", "south"]"#);
        reads("x in [@count, 3]", "x in [18, 3]");
        reads(
            "if a { b } else { @unknown }",
            "if a { b } else { missing }",
        );
        reads("-@count ^ 2", "-(18 ^ 2)");
        reads("@adult && crp > 1.0", "(age >= 18 || consent) && crp > 1.0");
        reads("!@adult", "!(age >= 18 || consent)");
        reads("stats::f(p = @cutoff)", "stats::f(p = 10.0)");
    }

    /// `skip_missing` takes a session's `true` or `false`, whose expression is that of the
    /// text with the value, and `skip_missing = false` is the call without the argument.
    /// Every other value is refused, and so is a bare name, which is a column's.
    #[test]
    fn skip_missing_takes_a_value_of_the_session() {
        reads(
            "mean(x, skip_missing = @flag) > 1",
            "mean(x, skip_missing = true) > 1",
        );
        reads("mean(x, skip_missing = @keeps) > 1", "mean(x) > 1");
        reads("mean(x, skip_missing = false) > 1", "mean(x) > 1");
        let ranks = |rest: &str| format!(r#"cor(x, y, coefficient = "spearman"{rest})"#);
        reads(
            &ranks(", skip_missing = @flag"),
            &ranks(", skip_missing = true"),
        );
        reads(&ranks(", skip_missing = @keeps"), &ranks(""));
        // The value that a run gives stays in the expression.
        let asked = "quantile(x, 0.5, skip_missing = @asked) > 1";
        let e = parse(asked, ExprPlace::Rule, &session()).expect("a rule");
        assert_eq!(crate::rules::text::text(&e), asked);
        for (value, found) in [
            ("@count", "`18`"),
            ("@unknown", "`missing`"),
            ("@site", "`\"north\"`"),
            ("@adult", "a rule"),
        ] {
            refuses(
                &format!("mean(x, skip_missing = {value})"),
                "rule_na_rm",
                (23, 23 + value.len() as u32),
                &format!("`skip_missing` of `mean()` must be `true` or `false`, not {found}"),
            );
        }
        refuses(
            "mean(x, skip_missing = flag)",
            "rule_na_rm",
            (23, 27),
            "`skip_missing` of `mean()` must be `true` or `false`, not the name `flag`; \
             write `mean(x, skip_missing = @flag)`",
        );
        refuses(
            "mean(x, skip_missing = flg)",
            "rule_na_rm",
            (23, 26),
            "`skip_missing` of `mean()` must be `true` or `false`, not the name `flg`",
        );
        refuses(
            "mean(x, skip_missing = @flg)",
            "session_value_unknown",
            (23, 27),
            "`@flg` must name a value that the session holds; write `@flag`",
        );
        // A suggestion writes the name as the text does.
        let e = parse(
            "0 < mean(x, skip_missing = @flag) < 2",
            ExprPlace::Rule,
            &session(),
        );
        let hint = e.expect_err("a chain").fault.hint_text(&Neutral);
        let hint = hint.expect("a hint");
        assert_eq!(
            hint.matches("mean(x, skip_missing = @flag)").count(),
            2,
            "{hint}"
        );
    }

    /// `each()` takes a session's names by position, one string or a list, and
    /// a list after a key. An empty list gives the empty selection, which is
    /// not `each()`, the selection of every column.
    #[test]
    fn each_takes_the_names_that_a_session_holds() {
        reads("each(@sites)", r#"each("north", "south")"#);
        reads("each(@site)", r#"each("north")"#);
        reads(
            r#"each("a", @sites, "b", @site)"#,
            r#"each("a", "north", "south", "b", "north")"#,
        );
        reads(
            "each(@site, exclude = @sites)",
            r#"each("north", exclude = ["north", "south"])"#,
        );
        reads("each(@none_chosen)", "each(names = [])");
        assert_ne!(plain("each(names = [])"), plain("each()"));
        reads("each(exclude = @site)", r#"each(exclude = ["north"])"#);
        refuses(
            "each(exclude = @cutoff)",
            "rule_each",
            (15, 22),
            "`@cutoff` in `each()` must hold a string or a list of strings, not `10.0`",
        );
        refuses(
            "each(@cutoff)",
            "rule_each",
            (5, 12),
            "`@cutoff` in `each()` must hold a string or a list of strings, not `10.0`",
        );
        refuses(
            "each(names = @sites)",
            "rule_syntax",
            (5, 19),
            "the names of `each()` must be given by position, without `names =`; write `each(@sites)`",
        );
    }

    /// A refusal names `@name` as written, says what the session holds, and
    /// covers the bytes of the name.
    #[test]
    fn a_value_that_an_expression_does_not_take_is_refused_at_its_name() {
        refuses(
            "crp >= @cutof",
            "session_value_unknown",
            (7, 13),
            "`@cutof` must name a value that the session holds; write `@cutoff`",
        );
        refuses(
            "crp >= @zzzzzzzz",
            "session_value_unknown",
            (7, 16),
            "`@zzzzzzzz` must name a value that the session holds; give the session a value of that name first, or write the value",
        );
        refuses(
            "crp >= @limits.lower",
            "session_value_unknown",
            (7, 20),
            "`@limits.lower` must name a value that `@limits` holds; `@limits` holds a value of `demo::Limits`",
        );
        refuses(
            "crp >= @cutoff.upper",
            "session_value_unknown",
            (7, 20),
            "`@cutoff.upper` must name a value that `@cutoff` holds; `@cutoff` holds `10.0`",
        );
        refuses(
            "crp >= @labs",
            "session_value_not_constant",
            (7, 12),
            "`@labs` must hold one value, a list of values, or a rule, not a `demo::Labs` of 3 rows and 2 columns",
        );
        refuses(
            "crp >= @path",
            "session_value_not_constant",
            (7, 12),
            "`@path` must hold one value, a list of values, or a rule, not `crp`",
        );
        let e = parse("crp >= @not_a_number", ExprPlace::Rule, &session());
        let e = e.expect_err("NaN");
        assert_eq!(e.code, "session_value_not_constant");
        assert!(format!("{:?}", e.fault).contains("finds the rows where"));
        refuses(
            "@diluted && a",
            "session_rule_conditional",
            (0, 8),
            "`@diluted` must hold a rule without `when`, not a rule that applies only where `crp > 200.0`; write `!(crp > 200.0) || dilution > 1.0`",
        );
        refuses(
            "@cutoff < crp < 20.0",
            "rule_comparison_chained",
            (14, 15),
            "a comparison of a comparison must have parentheses; write `@cutoff < crp && crp < 20.0`",
        );
        refuses(
            "is_na(@cutoff)",
            "unknown_rule_function",
            (0, 14),
            "`is_na()` must be written `is_missing()`; write `is_missing(@cutoff)`",
        );
    }

    /// A rule enters within the levels that its place leaves, and is refused
    /// at its name beyond them.
    #[test]
    fn a_rule_that_nests_too_deep_in_its_place_is_refused_at_its_name() {
        let deep = |levels: usize| format!("{}a{}", "abs(".repeat(levels), ")".repeat(levels));
        let held = Session(BTreeMap::from([("deep", rule(None, &deep(40)))]));
        let text = |levels: usize| deep(levels).replace('a', "@").replace("@bs", "abs");
        let text = |levels: usize| text(levels).replace('@', "@deep");
        assert!(parse(&text(17), ExprPlace::Rule, &held).is_ok());
        let e = parse(&text(18), ExprPlace::Rule, &held).expect_err("59 levels");
        assert_eq!((e.code, e.at.start, e.at.end), ("too_deep", 72, 77));
    }

    /// The text is read with the value of its moment: the rule keeps it, and
    /// its hash, after the name is bound again, and equals the rule of the
    /// literal.
    #[test]
    fn a_rule_keeps_the_value_that_its_session_held() {
        use std::hash::{BuildHasher, BuildHasherDefault, DefaultHasher};
        let hash = |l: &Logic| BuildHasherDefault::<DefaultHasher>::default().hash_one(l);
        let mut session = session();
        let read = |s: &Session| {
            let read = parse("age >= @count", ExprPlace::Rule, s);
            read.expect("a rule")
        };
        let first = read(&session);
        let before = hash(&first);
        session
            .0
            .insert("count", SessionValue::Constant(plain("18.0")));
        let second = read(&session);
        assert_eq!((&first, before), (&plain("age >= 18"), hash(&first)));
        assert_eq!(second, plain("age >= 18.0"));
        assert_ne!(first, second);
    }
}
