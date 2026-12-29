//! `minutes_between()`, `hours_between()`, and `days_between()`, and the call that the
//! difference of two times is written as.

use super::*;
use crate::ir::build::call;
use crate::rules::date_parts::TimeUnit;

impl Compiler<'_> {
    /// The time from the first operand of `op` to the second, a double, negative where the
    /// second is earlier. `minutes_between()` and `hours_between()` take two instants, and
    /// `days_between()` two instants or two dates, of which a constant text can be one. The
    /// time between two instants needs no zone. Two civil date-times are refused: a change of
    /// the clock between them is unknown.
    pub(super) fn time_between(
        &mut self,
        unit: TimeUnit,
        op: Operator,
        args: &[&Logic],
        path: &str,
    ) -> (Expr, Ty) {
        let refused = || (Expr::Lit(Scalar::Null), between(false));
        if !self.arity(op, args, path) {
            return refused();
        }
        let before = self.errors.len();
        let mut parts = self.operands(args, path);
        if self.errors.len() > before {
            return refused();
        }
        for (i, (x, t)) in parts.iter_mut().enumerate() {
            let at = format!("{path}/{i}");
            if unit != TimeUnit::Day || self.reads_date(op, (&mut *x, &mut *t), &at) {
                self.is_time((x, t), op, args[i], &at);
            }
        }
        if self.errors.len() > before {
            return refused();
        }
        let of_dates = match (&parts[0].1, &parts[1].1) {
            (Ty::Date, Ty::Date) => true,
            (Ty::Date, Ty::Posixct) | (Ty::Posixct, Ty::Date) => {
                let days = self.days_between(&parts, args);
                let fault = Fault::wrong(Shape::Operand, op, "must take", TWO_OF_A_KIND)
                    .found(phrase![&parts[0].1, " and ", &parts[1].1])
                    .hint(phrase!["to count calendar days, write ", expr(&days)]);
                self.error("rule_type", path, fault);
                return refused();
            }
            _ => false,
        };
        let operands = parts.into_iter().map(|(x, _)| x).collect();
        (Expr::Op(Op::Between(unit), operands), between(of_dates))
    }

    /// Whether `x`, an operand of `op`, written as `written`, is a time that it takes; a
    /// refusal where it is none.
    fn is_time(&mut self, (x, t): (&Expr, &Ty), op: Operator, written: &Logic, at: &str) -> bool {
        let of_days = op == Operator::DaysBetween;
        let is_missing = missing_constant(x);
        let is_taken = matches!(t, Ty::Posixct | Ty::Any) || (of_days && *t == Ty::Date);
        if is_taken && !is_missing {
            return true;
        }
        let read = |read: Operator, x: Logic| call(read, vec![x]);
        let hint = match t {
            _ if is_missing => None,
            Ty::Date => Some(phrase![
                "a date holds no time of day; ",
                Operator::DaysBetween,
                " takes two dates"
            ]),
            // A rule of a type reads no text.
            Ty::Civil if self.place != ExprPlace::Rule => {
                let text = read(Operator::Cat, written.clone());
                let zone = Logic::String("Europe/Oslo".into());
                let instant = call(Operator::ParseInstant, vec![text, zone]);
                Some(phrase![
                    "state the time zone of the clock, as in ",
                    expr(&instant)
                ])
            }
            Ty::String if self.place != ExprPlace::Rule => {
                let by = match of_days {
                    true => Operator::ParseDate,
                    false => Operator::ParseInstant,
                };
                let read = read(by, written.clone());
                Some(phrase!["to read a text, write ", expr(&read)])
            }
            _ => None,
        };
        let expected = match of_days {
            true => TWO_OF_A_KIND,
            false => "two date-times",
        };
        let fault = Fault::wrong(Shape::Operand, op, "must take", expected);
        let fault = match is_missing {
            true => fault.found(expr(written)),
            false => fault.found(t),
        };
        self.error("rule_type", at, fault.hint_of(hint));
        false
    }

    /// Whether the constant text `x`, where it is one, is a date, as which it is then read; a
    /// refusal where it is none.
    pub(super) fn reads_date(
        &mut self,
        op: Operator,
        (x, t): (&mut Expr, &mut Ty),
        at: &str,
    ) -> bool {
        let Expr::Lit(Scalar::Str(text)) = &*x else {
            return true;
        };
        if valid_date(text) {
            (*x, *t) = (Expr::Lit(Scalar::Date(date_days(text))), Ty::Date);
            return true;
        }
        let subject = phrase!["the text of ", op];
        let fault = Fault::wrong(Shape::Operand, subject, "must be", "a date, YYYY-MM-DD");
        self.error("rule_date", at, fault.found(Part::Str(text.clone())));
        false
    }

    /// The call that gives the date of the date-time `x`, written as `written`, which states
    /// a zone where `x` has none.
    pub(super) fn date_call(&self, (x, t): (&Expr, &Ty), written: &Logic) -> Logic {
        match *t == Ty::Civil || self.stated_zone(x).is_ok() {
            true => call(Operator::Date, vec![written.clone()]),
            false => read_in_zone(Operator::Date, written),
        }
    }

    /// The calendar days between two operands, of which one is an instant.
    fn days_between(&self, parts: &[(Expr, Ty)], args: &[&Logic]) -> Logic {
        let date = |i: usize| match &parts[i] {
            (x, t @ Ty::Posixct) => self.date_call((x, t), args[i]),
            _ => args[i].clone(),
        };
        call(Operator::DaysBetween, vec![date(0), date(1)])
    }

    /// The refusal of `a - b` of two times, with the call that gives the time between them.
    /// Whether it is one.
    pub(super) fn is_difference_of_times(
        &mut self,
        parts: &[(Expr, Ty)],
        args: &[&Logic],
        path: &str,
    ) -> bool {
        let [(a, at), (b, bt)] = parts else {
            return false;
        };
        let is_text = |x: &Expr| matches!(x, Expr::Lit(Scalar::Str(text)) if valid_date(text));
        let is_time = |x: &Expr, t: &Ty| matches!(t, Ty::Date | Ty::Posixct) || is_text(x);
        if !is_time(a, at) || !is_time(b, bt) || (is_text(a) && is_text(b)) {
            return false;
        }
        let (parts, args) = ([parts[1].clone(), parts[0].clone()], [args[1], args[0]]);
        let hint = match (at, bt) {
            (Ty::Posixct, Ty::Posixct) => {
                let hours = call(Operator::HoursBetween, args.map(Logic::clone).to_vec());
                phrase![
                    "write ",
                    expr(&hours),
                    ", or ",
                    Operator::MinutesBetween,
                    " or ",
                    Operator::DaysBetween
                ]
            }
            _ => phrase!["write ", expr(&self.days_between(&parts, &args))],
        };
        let fault = Fault::wrong(Shape::Operand, Operator::Sub, "must take", "numbers")
            .found(match (at, bt) {
                (Ty::Posixct, Ty::Posixct) => phrase!["two date-times"],
                (Ty::Date, Ty::Date) => phrase!["two dates"],
                _ => phrase![at, " and ", bt],
            })
            .hint(hint);
        self.error("rule_type", path, fault);
        true
    }
}

const TWO_OF_A_KIND: &str = "two dates or two date-times";

/// The type of a time between two others, whole where they are dates.
fn between(of_dates: bool) -> Ty {
    Ty::Number {
        unit: None,
        exact: of_dates,
        int: false,
    }
}
