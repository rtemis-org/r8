//! The comparisons of `weekday_name()` and `month_name()`, whose names have an order.

use super::*;

/// The part whose names the expression `x` gives, and the names.
fn part_of(x: &Expr) -> Option<(TimePart, &'static [&'static str])> {
    match x {
        Expr::Op(Op::Part(part), _) => Some((*part, part.names()?)),
        _ => None,
    }
}

impl Compiler<'_> {
    /// Refuses a constant text compared by equality with the names of a part of a date, or
    /// searched by `%in%`, that is none of them: the comparison would be false in every row.
    pub(super) fn names_of_part(&mut self, parts: &[(Expr, Ty)], path: &str) {
        let found = parts.iter().position(|(x, _)| part_of(x).is_some());
        let Some(at) = found.filter(|_| parts.len() == 2) else {
            return;
        };
        let (part, names) = part_of(&parts[at].0).expect("a part of names");
        let given = match &parts[1 - at].0 {
            Expr::Lit(Scalar::Array(xs)) => &xs[..],
            Expr::Lit(x) => std::slice::from_ref(x),
            _ => return,
        };
        let is_unknown = |x: &&Scalar| matches!(x, Scalar::Str(t) if !names.contains(&&**t));
        if let Some(Scalar::Str(text)) = given.iter().find(is_unknown) {
            let fault = Fault::unknown_name(text, part.operator(), names);
            self.error("rule_level", &format!("{path}/{}", 1 - at), fault);
        }
    }

    /// The operands of an ordering of names of a part of a date, as the numbers of the names:
    /// `weekday_name(x) < "Wednesday"` is `weekday(x) < 3`. `None` where neither operand
    /// gives names. The other operand is one of the names or gives names of the same part;
    /// another one is refused.
    pub(super) fn by_names(
        &mut self,
        parts: &[(Expr, Ty)],
        path: &str,
        args: &[&Logic],
    ) -> Option<Vec<Expr>> {
        let at = parts.iter().position(|(x, _)| part_of(x).is_some())?;
        let (part, names) = part_of(&parts[at].0)?;
        let (other, x) = (1 - at, &parts[1 - at].0);
        let number = |x: &Expr| match x {
            Expr::Op(Op::Part(p), operands) if *p == part => {
                Some(Expr::Op(Op::Part(part.numbered()), operands.clone()))
            }
            Expr::Lit(Scalar::Str(text)) => {
                let place = names.iter().position(|name| *name == &**text)?;
                Some(Expr::Lit(Scalar::Num(place as f64 + 1.0)))
            }
            _ => None,
        };
        let operands: Option<Vec<Expr>> = parts.iter().map(|(x, _)| number(x)).collect();
        if let Some(operands) = operands {
            return Some(operands);
        }
        let (code, fault) = match x {
            Expr::Lit(Scalar::Str(text)) => (
                "rule_level",
                Fault::unknown_name(text, part.operator(), names),
            ),
            _ => {
                let expected = phrase![
                    "one of its names, such as ",
                    Part::Str(names[0].into()),
                    ", or with another ",
                    part.operator()
                ];
                let subject = expr(args[at]);
                let fault =
                    Fault::required(Shape::Operand, subject, "must be compared with", expected);
                ("rule_type", fault.found(expr(args[other])))
            }
        };
        self.error(code, &format!("{path}/{other}"), fault);
        Some(vec![Expr::Lit(Scalar::Null), Expr::Lit(Scalar::Null)])
    }
}
