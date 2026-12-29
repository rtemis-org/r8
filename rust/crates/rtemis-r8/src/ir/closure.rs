//! The function inside a call, such as the condition of `all()` and `any()`: a
//! [`Closure`] of one element, which its body reads as an [`Element`].
//!
//! An element holds the count of the closures between it and its own, 0 for the
//! nearest, so that `all(x, .x > 0)`, `all(x, |v| v > 0)`, and
//! `all(x, |dose| dose > 0)` hold one tree: equal, with one hash. The name that the
//! user wrote is a [`Spelling`], which `==` and the hash leave out, and which a
//! print and a document take. A field or a column named `.x` is a path
//! ([`crate::ir::FieldPath`]) and no element.

use super::logic::{FieldPath, Logic, Operator};
use crate::rules::read::ReadFault;

/// The name of the element of a closure without a name of its own.
pub(crate) const ELEMENT: &str = ".x";

/// The name of the element that a print gives a closure that needs one.
const GIVEN: &str = "v";

/// How the user wrote a closure. Two spellings are always `==`, and a hash reads
/// neither, so that a closure compares by its body.
#[derive(Debug, Clone)]
pub enum Spelling {
    /// An expression of `.x`.
    Dot,
    /// A name for the element: `|v| v > 0`, `\(v) v > 0` in R.
    Named(Box<str>),
    /// The name of a function alone, `is_missing` for `is_missing(.x)`.
    Bare,
}

impl PartialEq for Spelling {
    fn eq(&self, _: &Spelling) -> bool {
        true
    }
}

impl Eq for Spelling {}

impl std::hash::Hash for Spelling {
    fn hash<H: std::hash::Hasher>(&self, _: &mut H) {}
}

impl Spelling {
    /// The spelling of the element's name `name`, [`Spelling::Dot`] for `.x`.
    pub fn of(name: &str) -> Spelling {
        match name {
            ELEMENT => Spelling::Dot,
            name => Spelling::Named(name.into()),
        }
    }

    /// The element's name, `.x` where the user gave none.
    pub fn name(&self) -> &str {
        match self {
            Spelling::Named(name) => name,
            Spelling::Dot | Spelling::Bare => ELEMENT,
        }
    }
}

/// A function of one element, which stands as an operand of `all()`, `any()`, `map()`, and
/// `filter()`.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Closure {
    written: Spelling,
    body: Logic,
}

/// The element of an enclosing closure, or a member of it: `.x.dose`.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Element {
    depth: u8,
    members: Box<[Box<str>]>,
    written: Spelling,
}

impl Closure {
    /// The closure of `body`, whose elements take the name that `written` gives.
    pub fn new(written: Spelling, mut body: Logic) -> Closure {
        fn spell(e: &mut Logic, depth: u8, written: &Spelling) {
            match e {
                Logic::Element(x) if x.depth == depth => x.written = written.clone(),
                Logic::Closure(c) => spell(&mut c.body, depth + 1, written),
                e => (e.operands_mut().iter_mut()).for_each(|x| spell(x, depth, written)),
            }
        }
        spell(&mut body, 0, &written);
        Closure { written, body }
    }

    /// How the user wrote the closure.
    pub fn written(&self) -> &Spelling {
        &self.written
    }

    /// The expression that the closure gives for its element.
    pub fn body(&self) -> &Logic {
        &self.body
    }

    /// Whether the body reads the closure's element.
    pub fn reads_element(&self) -> bool {
        self.body.reads_element(0)
    }
}

impl Element {
    /// The element of the closure `depth` closures out from the nearest, or the
    /// member of it that `members` name, which `written` names; the reader's
    /// `rule_path` for a member that is no column name.
    pub fn new<S: AsRef<str>>(
        depth: u8,
        members: &[S],
        written: Spelling,
    ) -> Result<Element, ReadFault> {
        if !members.is_empty() {
            FieldPath::new(members)?;
        }
        Ok(Element {
            depth,
            members: members.iter().map(|m| m.as_ref().into()).collect(),
            written,
        })
    }

    /// The count of the closures between the element and its own.
    pub fn depth(&self) -> u8 {
        self.depth
    }

    /// The names after the element's: `dose` of `.x.dose`.
    pub fn members(&self) -> &[Box<str>] {
        &self.members
    }

    /// The name that the user gave the element, `.x` where there is none.
    pub fn name(&self) -> &str {
        self.written.name()
    }
}

/// Whether the operand `i` of `op` is a closure.
pub(crate) fn takes_closure(op: Operator, i: usize) -> bool {
    use Operator as O;
    i == 1 && matches!(op, O::All | O::Any | O::Map | O::Filter)
}

/// The first of `base`, `base_2`, and so on that is not `taken`.
pub(crate) fn fresh_name(base: &str, taken: impl Fn(&str) -> bool) -> String {
    let numbered = (2..).map(|i| format!("{base}_{i}"));
    let mut names = std::iter::once(base.to_string()).chain(numbered);
    names.find(|n| !taken(n)).expect("a free name")
}

/// The name of the element of `c` in a document, where `around` are the names of the
/// elements of the closures around it: a chain of closures repeats none.
pub(crate) fn document_name(c: &Closure, around: &[String]) -> String {
    let taken = |n: &str| around.iter().any(|a| a == n);
    match c.written.name() {
        ELEMENT if taken(ELEMENT) => fresh_name(GIVEN, taken),
        name => fresh_name(name, taken),
    }
}

/// The name of the element of `c` in a text, where `around` are the names of the
/// elements of the closures around it, the nearest last: the one that the user gave,
/// or `.x`, which stays where the text reads back to the same tree. A name that hides
/// a column or the element of another closure that the body reads takes a number,
/// `v_2`. `.x` gives way to a name in a closure around another of `.x`, in one that
/// reads another's `.x` or no element, and, where `hides_column`, in one that reads a
/// column of that name.
pub(crate) fn text_name(c: &Closure, around: &[String], hides_column: bool) -> String {
    let reads_outer = |n: &str| {
        c.body.any_element(0, &|depth, x| {
            let farther = usize::from(depth).checked_sub(1);
            farther.is_some_and(|d| match around.iter().rev().nth(d) {
                Some(name) => name == n,
                None => x.name() == n,
            })
        })
    };
    let hides = |n: &str| c.body.reads_column(n) || reads_outer(n);
    match c.written.name() {
        ELEMENT => {
            let gives_way = !c.reads_element()
                || holds_unnamed(&c.body)
                || reads_outer(ELEMENT)
                || (hides_column && c.body.reads_column(ELEMENT));
            match gives_way {
                true => fresh_name(GIVEN, |n| hides(n) || around.iter().any(|a| a == n)),
                false => ELEMENT.to_string(),
            }
        }
        name => fresh_name(name, hides),
    }
}

/// Whether `e` holds a closure without a name for its element.
fn holds_unnamed(e: &Logic) -> bool {
    match e {
        Logic::Closure(c) => c.written.name() == ELEMENT || holds_unnamed(&c.body),
        e => e.operands().iter().any(holds_unnamed),
    }
}

impl Logic {
    /// The element of the nearest closure, `.x`.
    pub fn element() -> Logic {
        Logic::Element(Box::new(Element {
            depth: 0,
            members: Box::new([]),
            written: Spelling::Dot,
        }))
    }

    /// `op`, `all()` or `any()`, of the collection `of` and the condition `test` of
    /// its element ([`Logic::element`]).
    pub(crate) fn quantifier(op: Operator, of: Logic, test: Logic) -> Logic {
        let test = Logic::Closure(Box::new(Closure::new(Spelling::Dot, test)));
        super::build::call(op, vec![of, test])
    }

    /// The expression as it stands in a further closure: each element that it reads of
    /// a closure around it is one closure farther away. Every move of an expression
    /// into a closure goes through it, so that no element changes its closure.
    pub(crate) fn into_closure(mut self) -> Logic {
        fn shift(e: &mut Logic, within: u8) {
            match e {
                Logic::Element(x) if x.depth >= within => x.depth += 1,
                Logic::Closure(c) => shift(&mut c.body, within + 1),
                e => (e.operands_mut().iter_mut()).for_each(|x| shift(x, within)),
            }
        }
        shift(&mut self, 0);
        self
    }

    /// The operands of the expression: those of a call, and the items of an array; none
    /// for a closure, whose body has one element more.
    pub(crate) fn operands(&self) -> &[Logic] {
        match self {
            Logic::Array(items) | Logic::Call { args: items, .. } => items,
            _ => &[],
        }
    }

    fn operands_mut(&mut self) -> &mut [Logic] {
        match self {
            Logic::Array(items) | Logic::Call { args: items, .. } => items,
            _ => &mut [],
        }
    }

    /// The expression with `f` of each operand and of the body of a closure.
    pub fn map_operands(&self, f: &mut dyn FnMut(&Logic) -> Logic) -> Logic {
        match self {
            Logic::Array(items) => Logic::Array(items.iter().map(f).collect()),
            Logic::Call { op, args } => Logic::Call {
                op: *op,
                args: args.iter().map(f).collect(),
            },
            Logic::Closure(c) => {
                Logic::Closure(Box::new(Closure::new(c.written.clone(), f(&c.body))))
            }
            e => e.clone(),
        }
    }

    /// The values of a workflow that the expression reads, each once, in the order in which
    /// it names them.
    pub fn sources(&self) -> Vec<&FieldPath> {
        fn walk<'l>(e: &'l Logic, out: &mut Vec<&'l FieldPath>) {
            match e {
                Logic::Source(p) if !out.contains(&p) => out.push(p),
                Logic::Closure(c) => walk(&c.body, out),
                e => e.operands().iter().for_each(|x| walk(x, out)),
            }
        }
        let mut out = Vec::new();
        walk(self, &mut out);
        out
    }

    /// The first aggregate of the expression whose `skip_missing` is the value `path` of a
    /// workflow, `mean(crp, skip_missing = @flag)`.
    pub(crate) fn skipping_by(&self, path: &FieldPath) -> Option<&Logic> {
        match self {
            Logic::Closure(c) => c.body.skipping_by(path),
            Logic::Call { args, .. }
                if super::build::skip_missing_of(args)
                    .is_some_and(|(flag, _)| matches!(flag, Logic::Source(p) if p == path)) =>
            {
                Some(self)
            }
            e => e.operands().iter().find_map(|x| x.skipping_by(path)),
        }
    }

    /// The expression with the constant that `value` gives in the place of each value of a
    /// workflow. It is the expression that the text with those constants gives.
    pub fn with_sources<E>(
        &self,
        value: &mut dyn FnMut(&FieldPath) -> Result<Logic, E>,
    ) -> Result<Logic, E> {
        fn all<E>(
            items: &[Logic],
            value: &mut dyn FnMut(&FieldPath) -> Result<Logic, E>,
        ) -> Result<Vec<Logic>, E> {
            items.iter().map(|x| x.with_sources(value)).collect()
        }
        Ok(match self {
            Logic::Source(p) => value(p)?,
            Logic::Array(items) => Logic::array(all(items, value)?.into()),
            Logic::Call { op, args } => match super::build::skip_missing_of(args) {
                Some((flag, operands)) => {
                    let operands = all(operands, value)?;
                    super::build::call_skipping(*op, operands, flag.with_sources(value)?)
                }
                None => super::build::call(*op, all(args, value)?),
            },
            Logic::Closure(c) => {
                let body = c.body.with_sources(value)?;
                Logic::Closure(Box::new(Closure::new(c.written.clone(), body)))
            }
            e => e.clone(),
        })
    }

    /// The expression with `with` in the place of each `part`, outside the closures that
    /// it holds.
    pub(crate) fn replaced(&self, part: &Logic, with: &Logic) -> Logic {
        match self {
            e if e == part => with.clone(),
            Logic::Closure(_) => self.clone(),
            e => e.map_operands(&mut |x| x.replaced(part, with)),
        }
    }

    /// The expression, the body of a closure, with `of` in the place of its element;
    /// `None` where it reads a member of the element.
    pub(crate) fn with_element(&self, of: &Logic) -> Option<Logic> {
        fn put(e: &Logic, depth: u8, of: &Logic) -> Logic {
            match e {
                Logic::Element(x) if x.depth == depth => of.clone(),
                Logic::Closure(c) => {
                    let body = put(&c.body, depth + 1, &of.clone().into_closure());
                    Logic::Closure(Box::new(Closure::new(c.written.clone(), body)))
                }
                e => e.map_operands(&mut |x| put(x, depth, of)),
            }
        }
        let reads_member = self.any_element(0, &|d, x| d == 0 && !x.members.is_empty());
        (!reads_member).then(|| put(self, 0, of))
    }

    /// The body of a closure, and another expression itself.
    pub(crate) fn body(&self) -> &Logic {
        match self {
            Logic::Closure(c) => &c.body,
            e => e,
        }
    }

    /// Whether `test` holds of an element that the expression reads, with the count of
    /// the closures between it and its own, less the `within` that the caller entered.
    fn any_element(&self, within: u8, test: &dyn Fn(u8, &Element) -> bool) -> bool {
        match self {
            Logic::Element(x) => x.depth >= within && test(x.depth - within, x),
            Logic::Closure(c) => c.body.any_element(within + 1, test),
            e => e.operands().iter().any(|x| x.any_element(within, test)),
        }
    }

    /// Whether the expression reads the element of the closure `depth` closures out.
    pub(crate) fn reads_element(&self, depth: u8) -> bool {
        self.any_element(0, &|d, _| d == depth)
    }

    /// Whether the expression reads the element of a closure around it.
    pub(crate) fn is_open(&self) -> bool {
        self.any_element(0, &|_, _| true)
    }

    /// Whether the expression reads the field or the column `name`.
    fn reads_column(&self, name: &str) -> bool {
        match self {
            Logic::Path(p) => p.first() == name,
            Logic::Closure(c) => c.body.reads_column(name),
            e => e.operands().iter().any(|x| x.reads_column(name)),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::identity::{Form, Strip};
    use crate::ir::build::call;
    use std::hash::{BuildHasher, RandomState};

    fn column(name: &str) -> Logic {
        Logic::Path(FieldPath::new(&[name]).expect("a name"))
    }

    fn outer(depth: u8, name: &str) -> Logic {
        let x = Element::new::<&str>(depth, &[], Spelling::of(name)).expect("an element");
        Logic::Element(Box::new(x))
    }

    fn all(of: Logic, name: &str, test: Logic) -> Logic {
        let c = Closure::new(Spelling::of(name), test);
        call(Operator::All, vec![of, Logic::Closure(Box::new(c))])
    }

    fn text(e: &Logic) -> String {
        crate::rules::text::text(e)
    }

    /// A value of a workflow stays one in a document, in a record, and in the text, and the
    /// constant in its place gives the expression that the text with the constant gives.
    #[test]
    fn a_value_of_a_workflow_is_a_leaf_that_a_constant_replaces() {
        use crate::rules::{ExprPlace, NoSession, parse};
        let given = serde_json::json!({"and": [
            {"and": [
                {">=": [{"val": ["age"]}, {"source": ["min_age"]}]},
                {"in": [{"val": ["site"]}, {"source": ["limits", "sites"]}]},
            ]},
            {"<": [{"val": ["age"]}, {"source": ["min_age"]}]},
        ]});
        let e: Logic = serde_json::from_value(given.clone()).expect("an expression");
        assert_eq!(serde_json::to_value(&e).expect("a document"), given);
        assert!(!e.is_constant());
        let sources: Vec<String> = e.sources().iter().map(|p| p.names().join(".")).collect();
        assert_eq!(sources, ["min_age", "limits.sites"]);
        assert_eq!(crate::rules::reads(&e), ["age", "site"]);
        assert_eq!(
            text(&e),
            "age >= @min_age && site in @limits.sites && age < @min_age"
        );
        let r = crate::rules::text::text_in(&e, &crate::problem::RSyntax);
        assert!(r.starts_with("age >= val(min_age) && "), "{r}");
        let digest = |e: &Logic| {
            let mut w = Form::new(b"TEST", Strip::Declaration);
            w.logic(e);
            w.digest()
        };
        let of = |key: &str| {
            let e = serde_json::json!({">": [{"val": ["age"]}, {key: ["min_age"]}]});
            serde_json::from_value::<Logic>(e).expect("an expression")
        };
        assert_ne!(digest(&of("source")), digest(&of("val")));

        let mut value = |p: &FieldPath| match p.first() {
            "min_age" => Ok(Logic::Integer(40)),
            "limits" => Ok(Logic::Array(
                ["a", "b"].map(|s| Logic::String(s.into())).into(),
            )),
            _ => Err(()),
        };
        let written = "age >= 40 && site in [\"a\", \"b\"] && age < 40";
        let written = parse(written, ExprPlace::Filter, &NoSession).expect("a condition");
        assert_eq!(e.with_sources(&mut value), Ok(written));
        // The `skip_missing` of an aggregate, whose `false` is the call without it.
        let skipping: Logic = serde_json::from_value(serde_json::json!({"quantile": [
            {"na_rm_if": [{"source": ["flag"]}, {"val": ["age"]}, 0.5]},
        ]}))
        .expect("an expression");
        assert_eq!(text(&skipping), "quantile(age, 0.5, skip_missing = @flag)");
        assert_eq!(
            crate::rules::text::text_in(&skipping, &crate::problem::RSyntax),
            "quantile(age, 0.5, na.rm = val(flag))"
        );
        for flag in [true, false] {
            let written = format!("quantile(age, 0.5, skip_missing = {flag})");
            let written = parse(&written, ExprPlace::Calculation, &NoSession).expect("a call");
            let mut value = |_: &FieldPath| Ok::<_, ()>(Logic::Bool(flag));
            assert_eq!(skipping.with_sources(&mut value), Ok(written));
        }
        let other = Logic::Source(FieldPath::new(&["other"]).expect("a path"));
        assert_eq!(
            all(other, "v", outer(0, "v")).with_sources(&mut value),
            Err(())
        );
    }

    /// Closures that differ in the name of the element alone are equal, with one hash,
    /// and a column named `.x` is another expression.
    #[test]
    fn a_name_is_no_part_of_a_closure() {
        let positive = |x: Logic| call(Operator::Gt, vec![x, Logic::Integer(0)]);
        let dot = all(column("doses"), ".x", positive(Logic::element()));
        let named = all(column("doses"), "dose", positive(Logic::element()));
        let hasher = RandomState::new();
        assert_eq!(dot, named);
        assert_eq!(hasher.hash_one(&dot), hasher.hash_one(&named));
        assert_ne!(dot, all(column("doses"), "v", positive(column(".x"))));
        assert_eq!(text(&named), "all(doses, |dose| dose > 0)");
        assert_eq!(text(&dot), "all(doses, .x > 0)");
    }

    /// A text names an element anew where its name would hide what the body reads.
    #[test]
    fn a_name_that_would_hide_another_takes_a_number() {
        let below = |a: Logic, b: Logic| call(Operator::Lt, vec![a, b]);
        let x = Logic::element;
        assert_eq!(
            text(&all(column("a"), "v", below(x(), column("v")))),
            "all(a, |v_2| v_2 < v)"
        );
        let inner = all(column("b"), "v", below(x(), outer(1, "v")));
        assert_eq!(
            text(&all(column("a"), "v", inner)),
            "all(a, |v| all(b, |v_2| v_2 < v))"
        );
        // An element that its closure hides from no reader keeps its name.
        let inner = all(x(), "v", below(x(), column("n")));
        assert_eq!(
            text(&all(column("a"), "v", inner)),
            "all(a, |v| all(v, |v| v < n))"
        );
        // Of nested closures, the innermost alone is written over `.x`.
        let inner = all(x(), ".x", below(x(), column("n")));
        assert_eq!(
            text(&all(column("a"), ".x", inner)),
            "all(a, |v| all(v, .x < n))"
        );
        assert_eq!(
            text(&all(column("a"), ".x", below(x(), column(".x")))),
            "all(a, .x < `.x`)"
        );
        assert_eq!(text(&all(column("a"), ".x", column("b"))), "all(a, |v| b)");
    }

    /// An expression that moves into a closure reads the elements that it read.
    #[test]
    fn an_expression_keeps_its_elements_in_a_further_closure() {
        let e = all(outer(0, "a"), "b", outer(1, "a"));
        assert_eq!(e.into_closure(), all(outer(1, "a"), "b", outer(2, "a")));
    }
}
