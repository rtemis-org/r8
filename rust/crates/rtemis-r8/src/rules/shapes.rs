//! The shape of a calculation outside a table: one value, or an array.
//!
//! An operation that gives a number, a text, or a date takes an array item by item, with
//! arrays of one length and single values beside it. One that gives true or false takes
//! single values alone, so that a condition is one answer: `any()` and `all()` test the
//! items. `==` compares two arrays whole, and a summary takes an array and gives one value.
//! `map()` gives a value for each item, and `filter()` the items of which a condition is
//! true; inside a function of an item, the item is one value.

use super::RuleError;
use super::fault::{Example, Fault, Part, Phrase, Shape, expr, phrase};
use super::read::{ClosureFault, ReadFault};
use crate::ir::{CLOSURE_BODY, Closure, Element, Logic, Operator, Spelling};
use crate::message::pluralize;
use crate::problem::pointer_token;

/// The shape of a value outside a table.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArrayShape {
    /// One value.
    Single,
    /// An array, with the number of its items where it is known.
    Array(Option<usize>),
}

impl ArrayShape {
    /// Whether the shape is that of an array, of one item too.
    pub fn is_array(self) -> bool {
        self != ArrayShape::Single
    }
}

/// How an operation reads its operands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Reading {
    /// Item by item.
    Items,
    /// Single values alone, of which the first `n` operands are tested.
    Test(usize),
    /// Its operands as they are.
    Whole,
    /// Its first `n` operands as arrays, and each of them as it is where `n` is 0, of
    /// which it gives one value, `range()` two, and `omit_missing()` the items that are not
    /// missing.
    Summary(usize),
    /// The first operand item by item, each given to the function that is the second.
    Each,
    /// The rows of a table.
    Rows,
}

/// `(operation, shapes of its operands) -> reading`.
pub(crate) fn reading(op: Operator, operands: &[ArrayShape]) -> Reading {
    use Operator as O;
    match op {
        O::Lt | O::Le | O::Gt | O::Ge | O::And | O::Or | O::Not => Reading::Test(usize::MAX),
        O::IsNa | O::IsNan | O::IsFinite => Reading::Test(1),
        O::Contains | O::StartsWith | O::EndsWith | O::Matches => Reading::Test(1),
        O::In if operands.get(1).is_some_and(|x| x.is_array()) => match operands[0].is_array() {
            true => Reading::Test(1),
            false => Reading::Whole,
        },
        O::StrictEq | O::StrictNe => match operands.iter().filter(|x| x.is_array()).count() {
            2 => Reading::Whole,
            _ => Reading::Test(2),
        },
        O::Length | O::Subset | O::Disjoint | O::IsSubsequence | O::InBounds => Reading::Whole,
        O::NonIncreasing | O::NonDecreasing => Reading::Whole,
        O::All | O::Any | O::Map | O::Filter => Reading::Each,
        O::Sum | O::Mean | O::Median | O::Sd | O::Variance | O::Quantile => Reading::Summary(1),
        O::NDistinct | O::NaCount | O::NNonmissing => Reading::Summary(1),
        O::First | O::Last | O::Range | O::OmitMissing => Reading::Summary(1),
        O::Min | O::Max if operands.len() == 1 => Reading::Summary(1),
        // `max(x, 2)` is the largest of every item and 2, as it is of the cells of a table.
        O::Min | O::Max if operands.iter().any(|x| x.is_array()) => Reading::Summary(0),
        O::Cor => Reading::Summary(2),
        O::N | O::Count | O::RowNumber | O::Each | O::Nrow | O::Ncol | O::Dim => Reading::Rows,
        O::Levels | O::Colnames | O::Rownames | O::ColumnTypes => Reading::Rows,
        _ => Reading::Items,
    }
}

/// `(expression, the names it can read with their shapes) -> shape`: the shape of the
/// value of `e`, found before anything is computed. The refusals: a name of none of
/// `names`; an array for an operation that gives true or false, and for the condition of an
/// `if`; one value for a summary; arrays of two lengths; a function of an item that gives
/// an array; and a function that reads the rows of a table.
pub fn shape_of(e: &Logic, names: &[(&str, ArrayShape)]) -> Result<ArrayShape, RuleError> {
    shape_at(e, names, "")
}

fn shape_at(e: &Logic, names: &[(&str, ArrayShape)], at: &str) -> Result<ArrayShape, RuleError> {
    let (op, args) = match e {
        Logic::Path(p) => {
            let name = p.names().join(".");
            let found = names.iter().find(|(n, _)| *n == name);
            return found.map(|(_, shape)| *shape).ok_or_else(|| {
                let among = super::Among::Fields;
                let fault = Fault::unknown(&name, among, names.iter().map(|(n, _)| *n));
                RuleError::new("rule_field", format!("{at}/val"), fault)
            });
        }
        Logic::Array(items) => return Ok(ArrayShape::Array(Some(items.len()))),
        Logic::Element(x) if !x.members().is_empty() => {
            let of = Element::new::<&str>(x.depth(), &[], Spelling::of(x.name()));
            let of = of.map_or(Logic::Null, |of| Logic::Element(Box::new(of)));
            let (of, held) = (phrase![expr(&of)], phrase!["one value"]);
            let name = x.members()[0].to_string();
            let fault = Fault::NoFields { of, held, name };
            return Err(RuleError::new("rule_field", format!("{at}/element"), fault));
        }
        Logic::Call { op, args } => (*op, args),
        _ => return Ok(ArrayShape::Single),
    };
    let below = |i: usize| operand_path(at, op, i);
    if reading(op, &[]) == Reading::Each {
        return shape_of_each(op, args, names, at);
    }
    let mut shapes = Vec::with_capacity(args.len());
    for (i, x) in args.iter().enumerate() {
        shapes.push(shape_at(x, names, &below(i))?);
    }
    let refused = |i: usize, verb, expected: Phrase, found: &'static str| {
        let of = without_missing(&args[i]);
        Fault::wrong(Shape::Operand, expr(of), verb, expected).found(found)
    };
    if matches!(op, Operator::Range | Operator::OmitMissing) && args.len() != 1 {
        let given = pluralize(args.len() as u64, "argument", "arguments");
        let fault = Fault::wrong(Shape::Arity, op, "must take", "one array");
        return Err(RuleError::new(
            "rule_arity",
            at,
            fault.found(Part::Cause(given)),
        ));
    }
    if of_single_values(op, args, &shapes).is_some() {
        if args.len() > 1 {
            return Ok(ArrayShape::Single);
        }
        // `pmax()` leaves out no missing value.
        let expected = "an array to leave out missing values";
        let fault = Fault::wrong(Shape::Operand, op, "must take", expected);
        let fault = fault.found("single values alone");
        let fault = fault.hint_of(leaving_out_missing(op, args));
        return Err(RuleError::new("rule_na_rm", at, fault));
    }
    let array_among = |n: usize| shapes.iter().take(n).position(|x| x.is_array());
    match reading(op, &shapes) {
        Reading::Rows => {
            let fault = Fault::wrong(Shape::Place, op, "must read", "the rows of a table");
            let counts = matches!(op, Operator::N | Operator::Count);
            let hint = phrase![
                "count the rows of a table with ",
                op,
                " in ",
                Part::Function("R8::summarize"),
                ", and the items of an array with ",
                Operator::Length
            ];
            let numbers = phrase![
                "number the rows of a table with ",
                op,
                ", as in ",
                Example::RowNumber
            ];
            let fault = fault.hint_of(match op {
                Operator::RowNumber => Some(numbers),
                _ => counts.then_some(hint),
            });
            Err(RuleError::new("rule_aggregate", at, fault))
        }
        Reading::Whole | Reading::Each => Ok(ArrayShape::Single),
        Reading::Test(n) => match array_among(n) {
            Some(i) => {
                let fault = refused(i, "must be", phrase!["one value for ", op], "an array");
                let fault = fault.hint_of(test_of_items(op, args, i, &shapes));
                Err(RuleError::new("rule_type", below(i), fault))
            }
            None => Ok(ArrayShape::Single),
        },
        Reading::Summary(n) => {
            if let Some(i) = shapes.iter().take(n).position(|x| !x.is_array()) {
                let fault = refused(i, "must be", phrase!["an array for ", op], "one value");
                return Err(RuleError::new("rule_type", below(i), fault));
            }
            if let (1.., Some(i)) = (n, shapes.iter().skip(n).position(|x| x.is_array())) {
                let fault = refused(n + i, "must be", phrase!["one value for ", op], "an array");
                return Err(RuleError::new("rule_type", below(n + i), fault));
            }
            one_length(e, &shapes, at).map(|_| match op {
                Operator::Range => ArrayShape::Array(Some(2)),
                Operator::OmitMissing => ArrayShape::Array(None),
                _ => ArrayShape::Single,
            })
        }
        Reading::Items => {
            // The conditions of an `if` stand before each value but the last.
            let conditions = shapes.iter().take(args.len() - args.len() % 2).step_by(2);
            if let (Operator::If, Some(k)) = (op, conditions.clone().position(|x| x.is_array())) {
                let expected = phrase!["one value as the condition of ", op];
                let fault = refused(2 * k, "must be", expected, "an array");
                let fault = fault.hint_of(test_of_items(op, &args[2 * k..=2 * k], 0, &shapes));
                return Err(RuleError::new("rule_type", below(2 * k), fault));
            }
            one_length(e, &shapes, at)
        }
    }
}

/// The shape of `op`, one of `map()`, `filter()`, `any()`, and `all()`, of `args` at `at`.
fn shape_of_each(
    op: Operator,
    args: &[Logic],
    names: &[(&str, ArrayShape)],
    at: &str,
) -> Result<ArrayShape, RuleError> {
    let [of, function] = args else {
        let fault = Fault::wrong(Shape::Arity, op, "must take", "an array and a function");
        let given = pluralize(args.len() as u64, "argument", "arguments");
        let fault = fault.found(Part::Cause(given));
        let fault = fault.hint_of(test_in_one(op, args, names));
        return Err(RuleError::new("rule_arity", at, fault));
    };
    let below = |i: usize| operand_path(at, op, i);
    let shape = shape_at(of, names, &below(0))?;
    let ArrayShape::Array(length) = shape else {
        let fault = Fault::wrong(
            Shape::Operand,
            expr(of),
            "must be",
            phrase!["an array for ", op],
        );
        return Err(RuleError::new(
            "rule_type",
            below(0),
            fault.found("one value"),
        ));
    };
    let Logic::Closure(f) = function else {
        let fault = ReadFault::Closure(ClosureFault::Expected { op });
        return Err(RuleError::new(fault.code(), below(1), fault.fault()));
    };
    let place = format!("{}{CLOSURE_BODY}", below(1));
    // `x - mean(x)` of `map(x, .x - mean(.x))`, which reads the array and not one item.
    let over_array = || {
        let e = (op == Operator::Map)
            .then(|| f.body().with_element(of))
            .flatten()?;
        let found = shape_at(&e, names, "").is_ok_and(ArrayShape::is_array);
        found.then(|| phrase!["to calculate with the whole array, write ", expr(&e)])
    };
    let refused = |mut why: RuleError| {
        if let Some(hint) = over_array() {
            why.fault = Box::new(why.fault.hint(hint));
        }
        why
    };
    if shape_at(f.body(), names, &place)
        .map_err(refused)?
        .is_array()
    {
        let expected = match op {
            Operator::Map => phrase!["one value for each item of ", op],
            _ => phrase!["true or false for each item of ", op],
        };
        let fault = Fault::wrong(Shape::Operand, expr(f.body()), "must be", expected);
        return Err(RuleError::new("rule_type", place, fault.found("an array")));
    }
    Ok(match op {
        Operator::Map => ArrayShape::Array(length),
        Operator::Filter => ArrayShape::Array(None),
        _ => ArrayShape::Single,
    })
}

/// The path of the operand `i` of an operation `op` at `at`.
pub(crate) fn operand_path(at: &str, op: Operator, i: usize) -> String {
    format!("{at}/{}/{i}", pointer_token(op.as_str()))
}

/// The operand of a summary without the mark that leaves out its missing items.
pub(crate) fn without_missing(e: &Logic) -> &Logic {
    match e {
        Logic::Call { op, args } if *op == Operator::NaRm && !args.is_empty() => &args[0],
        e => e,
    }
}

/// The shape of the items of `e` over operands of `shapes`, whose arrays have one length.
/// The length of some arrays, such as that of `filter()`, is known after they are computed.
pub(crate) fn one_length(
    e: &Logic,
    shapes: &[ArrayShape],
    at: &str,
) -> Result<ArrayShape, RuleError> {
    let items = |n: usize| Part::Cause(pluralize(n as u64, "item", "items"));
    let mut length = None;
    let mut found = ArrayShape::Single;
    for shape in shapes.iter().filter(|x| x.is_array()) {
        let ArrayShape::Array(n) = *shape else {
            continue;
        };
        if let (Some(a), Some(b)) = (length, n)
            && a != b
        {
            let lengths = phrase![items(a), " and ", items(b)];
            let subject = phrase!["the arrays of ", expr(e)];
            let fault = Fault::wrong(Shape::Operand, subject, "must have", "the same length");
            return Err(RuleError::new("rule_type", at, fault.found(lengths)));
        }
        length = length.or(n);
        found = ArrayShape::Array(length);
    }
    Ok(found)
}

/// The tests of each item of the operand `i` of `op`, the one array among `args`, by
/// `any()` and `all()`, or the items alone where `op` is an `if`; `None` where a function
/// without a name stands in the others, inside which the element would have no name of its
/// own.
fn test_of_items(op: Operator, args: &[Logic], i: usize, shapes: &[ArrayShape]) -> Option<Phrase> {
    let closure = closure_of(op, args, i, shapes)?;
    let test = |of| {
        let call = crate::ir::build::call(of, vec![args[i].clone(), closure.clone()]);
        Part::Expr(Box::new(call))
    };
    let (any, all) = (test(Operator::Any), test(Operator::All));
    Some(match op {
        Operator::StrictEq => phrase!["to test every item, write ", all],
        Operator::StrictNe => phrase!["to test whether an item differs, write ", any],
        _ => phrase!["to test the items, write ", any, " or ", all],
    })
}

/// `min()` and `max()` of two or more single values as the operation that goes item by
/// item, `pmin()` or `pmax()`; `None` for any other. Over the items of an array at once,
/// `max(.x, 2)` is then the larger of each item and 2, and never the largest item.
pub(crate) fn of_single_values(
    op: Operator,
    args: &[Logic],
    shapes: &[ArrayShape],
) -> Option<Operator> {
    let of = match op {
        Operator::Min => Operator::Pmin,
        Operator::Max => Operator::Pmax,
        _ => return None,
    };
    let count = match args {
        [Logic::Call { op, args }] if *op == Operator::NaRm => args.len(),
        args => args.len(),
    };
    (count > 1 && !shapes.iter().any(|x| x.is_array())).then_some(of)
}

/// The call that gives what `op` of the single values of `args`, a call with
/// `skip_missing`, means: `max([missing, 9], skip_missing = true)` for constants, which an
/// array literal holds, `max(.x ?? 2, 2)` for one value and a constant, and
/// `max(a, b) ?? a ?? b` for two values. `None` for more values.
fn leaving_out_missing(op: Operator, args: &[Logic]) -> Option<Phrase> {
    let [Logic::Call { args, .. }] = args else {
        return None;
    };
    let call = crate::ir::build::call;
    let is_single = |x: &Logic| x.is_constant() && !matches!(x, Logic::Call { .. });
    if !args.iter().all(is_single) {
        let [a, b] = &**args else { return None };
        let known = |x: &Logic, or: &Logic| call(Operator::Coalesce, vec![x.clone(), or.clone()]);
        let made = match (is_single(a), is_single(b)) {
            (_, true) if *b != Logic::Null => call(op, vec![known(a, b), b.clone()]),
            (true, _) if *a != Logic::Null => call(op, vec![a.clone(), known(b, a)]),
            (false, false) => {
                let either = call(op, args.to_vec());
                known(&either, &known(a, b))
            }
            _ => return None,
        };
        return Some(phrase!["write ", expr(&made)]);
    }
    if args.iter().all(|x| *x == Logic::Null) {
        return None;
    }
    let array = call(Operator::NaRm, vec![Logic::array(args.clone())]);
    Some(phrase!["write ", expr(&call(op, vec![array]))])
}

/// `any(x > 1)` or `all(x > 1)`, `op` of the one operand `args`, as `op` takes it:
/// `any(x, .x > 1)`; `None` where the operand is no test of one array.
fn test_in_one(op: Operator, args: &[Logic], names: &[(&str, ArrayShape)]) -> Option<Phrase> {
    let (Operator::Any | Operator::All, [Logic::Call { op: of, args }]) = (op, args) else {
        return None;
    };
    let shapes: Result<Vec<_>, _> = args.iter().map(|x| shape_of(x, names)).collect();
    let shapes = shapes.ok()?;
    let Reading::Test(n) = reading(*of, &shapes) else {
        return None;
    };
    let i = shapes.iter().take(n).position(|x| x.is_array())?;
    let closure = closure_of(*of, args, i, &shapes)?;
    let call = crate::ir::build::call(op, vec![args[i].clone(), closure]);
    Some(phrase!["write ", expr(&call)])
}

/// The function of an item that does what `op` does with the operand `i` of `args`, as
/// [`test_of_items()`] states it.
fn closure_of(op: Operator, args: &[Logic], i: usize, shapes: &[ArrayShape]) -> Option<Logic> {
    fn holds_closure(e: &Logic) -> bool {
        matches!(e, Logic::Closure(_)) || e.operands().iter().any(holds_closure)
    }
    let others = || (0..args.len()).filter(|k| *k != i);
    let is_searched = |k: usize| k == 1 && op == Operator::In;
    if others().any(|k| holds_closure(&args[k]) || (shapes[k].is_array() && !is_searched(k))) {
        return None;
    }
    let mut operands: Vec<Logic> = args.iter().map(|x| x.clone().into_closure()).collect();
    operands[i] = Logic::element();
    let body = match op {
        // The condition of an `if` is itself the item.
        Operator::If => Logic::element(),
        op => crate::ir::build::call(op, operands),
    };
    let closure = Closure::new(Spelling::Dot, body);
    Some(Logic::Closure(Box::new(closure)))
}
