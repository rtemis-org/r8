//! Whether a cell can meet the conditions of a statement, by the constants with which
//! they compare one column.

use rtemis_r8::ir::Operator;
use rtemis_r8_lang::ParsedExpr;
use rtemis_r8_parser::ParsedExprKind;

use crate::lint::{is_comparison, is_same_name, number};

/// `(condition, wanted) -> possible`: whether a row can give each of `conditions` the
/// truth beside it. `false` is certain: for one column, no number and no text does. A part
/// that is no comparison of that column with a constant counts as true and as false.
pub(crate) fn is_possible(conditions: &[(&ParsedExpr, bool)]) -> bool {
    let mut compared = Vec::new();
    conditions
        .iter()
        .for_each(|(e, _)| comparisons(e, &mut compared));
    compared.iter().all(|(column, _)| {
        let of = compared.iter().filter(|(c, _)| is_same_name(c, column));
        let constants: Vec<&ParsedExpr> = of.map(|(_, constant)| *constant).collect();
        let can_be = |cell: Cell| conditions.iter().all(|(e, w)| can_be(e, *w, column, cell));
        cells(&constants).is_none_or(|cells| cells.into_iter().any(can_be))
    })
}

/// A cell that stands for every cell that the constants of a condition do not tell apart.
#[derive(Clone, Copy)]
enum Cell<'a> {
    Number(f64),
    /// A text; `None` for one that is no constant.
    Text(Option<&'a str>),
}

/// The cells that `constants` tell apart: each constant, and for numbers one between
/// each two, one on either side of them, and NaN. `None` for texts beside numbers.
fn cells<'a>(constants: &[&'a ParsedExpr]) -> Option<Vec<Cell<'a>>> {
    let numbers: Option<Vec<f64>> = constants.iter().map(|e| number(e)).collect();
    if let Some(mut numbers) = numbers {
        numbers.extend([f64::NEG_INFINITY, f64::INFINITY]);
        numbers.sort_by(f64::total_cmp);
        let between = numbers.windows(2).map(|w| w[0] / 2.0 + w[1] / 2.0);
        let between: Vec<f64> = between.collect();
        let all = numbers.into_iter().chain(between).chain([f64::NAN]);
        return Some(all.map(Cell::Number).collect());
    }
    let text = |e: &&'a ParsedExpr| match e.kind() {
        ParsedExprKind::String(s) => Some(Cell::Text(Some(s))),
        _ => None,
    };
    let texts: Option<Vec<Cell>> = constants.iter().map(text).collect();
    texts.map(|t| t.into_iter().chain([Cell::Text(None)]).collect())
}

/// The column and the constant of each comparison in `e` that [`can_be()`] reads.
fn comparisons<'a>(e: &'a ParsedExpr, out: &mut Vec<(&'a ParsedExpr, &'a ParsedExpr)>) {
    match compared(e) {
        Some((column, _, constants)) => out.extend(constants.iter().map(|c| (column, c))),
        None => e.operands().iter().for_each(|x| comparisons(x, out)),
    }
}

/// The column or the item, the operator, and the constants of `age > 65`, `65 < age`, and
/// `site in ["A", "B"]`. Texts are compared by `==`, `!=`, and `in` alone, since the
/// order of the texts of a column depends on its type. A text that begins with a digit can
/// be a date, which two texts can write.
fn compared(e: &ParsedExpr) -> Option<(&ParsedExpr, Operator, &[ParsedExpr])> {
    use Operator as O;
    let ParsedExprKind::Call { op, args } = e.kind() else {
        return None;
    };
    let [a, b] = &**args else {
        return None;
    };
    let is_column = |e: &ParsedExpr| {
        matches!(
            e.kind(),
            ParsedExprKind::Path(_) | ParsedExprKind::Element(_)
        )
    };
    let (column, op, constants) = match op {
        O::In if is_column(a) => (a, O::In, b.operands()),
        op if is_comparison(*op) && is_column(a) => (a, *op, std::slice::from_ref(b)),
        op if is_comparison(*op) && is_column(b) => {
            let turned = match op {
                O::Lt => O::Gt,
                O::Le => O::Ge,
                O::Gt => O::Lt,
                O::Ge => O::Le,
                op => *op,
            };
            (b, turned, std::slice::from_ref(a))
        }
        _ => return None,
    };
    let takes_text = matches!(op, O::In | O::StrictEq | O::StrictNe);
    let is_text = |e: &ParsedExpr| matches!(e.kind(), ParsedExprKind::String(s) if !s.starts_with(|c: char| c.is_ascii_digit()));
    let is_read = |e: &ParsedExpr| number(e).is_some() || takes_text && is_text(e);
    (!constants.is_empty() && constants.iter().all(is_read)).then_some((column, op, constants))
}

/// Whether `e` can be `wanted` in a row whose cell of `column` is `cell`.
fn can_be(e: &ParsedExpr, wanted: bool, column: &ParsedExpr, cell: Cell) -> bool {
    use Operator as O;
    if let Some((of, op, constants)) = compared(e) {
        let is_met = || constants.iter().any(|c| is_met(cell, op, c));
        return !is_same_name(of, column) || is_met() == wanted;
    }
    let mut each = e.operands().iter().map(|x| can_be(x, wanted, column, cell));
    match e.kind() {
        ParsedExprKind::Bool(b) => *b == wanted,
        ParsedExprKind::Call { op: O::Not, args } => can_be(&args[0], !wanted, column, cell),
        ParsedExprKind::Call { op: O::And, .. } if wanted => each.all(|b| b),
        ParsedExprKind::Call { op: O::And, .. } => each.any(|b| b),
        ParsedExprKind::Call { op: O::Or, .. } if wanted => each.any(|b| b),
        ParsedExprKind::Call { op: O::Or, .. } => each.all(|b| b),
        _ => true,
    }
}

/// Whether `cell` meets the comparison `op` with `constant`.
fn is_met(cell: Cell, op: Operator, constant: &ParsedExpr) -> bool {
    use Operator as O;
    let order = match (cell, constant.kind()) {
        (Cell::Text(t), ParsedExprKind::String(s)) => {
            return (t == Some(&**s)) != (op == O::StrictNe);
        }
        (Cell::Number(x), _) => number(constant).and_then(|c| x.partial_cmp(&c)),
        _ => None,
    };
    match op {
        O::StrictNe => order.is_none_or(|o| o.is_ne()),
        O::Lt => order.is_some_and(|o| o.is_lt()),
        O::Le => order.is_some_and(|o| o.is_le()),
        O::Gt => order.is_some_and(|o| o.is_gt()),
        O::Ge => order.is_some_and(|o| o.is_ge()),
        _ => order.is_some_and(|o| o.is_eq()),
    }
}
