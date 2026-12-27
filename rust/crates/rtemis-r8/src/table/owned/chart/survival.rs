//! The survival curves of a column of times and a column of events.

use std::sync::Arc;

use super::{Call, complete, is_negative, text_of, written};
use crate::ir::Literal;
use crate::table::chart::refusal::Why;
use crate::table::chart::{Chart, Curve, Data, MOST_POINTS, Parts, Risk, grouped};
use crate::table::distribution::drawn_edges;
use crate::table::owned::extract::taken;
use crate::table::owned::{Notes, OwnedColumn, Table, TableError};

/// The 97.5% quantile of the standard normal distribution.
const Z: f64 = 1.959_963_984_540_054;
/// The most steps between the times of a risk table.
const RISK_STEPS: usize = 6;

impl Table {
    /// The survival curves that `call` states, one for each group of rows: the Kaplan–Meier
    /// estimate of the time to the event, of which a row holds the time of the event where
    /// `event` is true, and else the last time without it.
    pub(super) fn survival(&self, call: &Call) -> Result<(Chart, Notes), TableError> {
        let (time, event) = (call.bound("time")?, call.bound("event")?);
        let group = call.bound("group")?;
        let (&[time], &[event]) = (&time[..], &event[..]) else {
            let why = format!(
                "`{}()` needs a column for `time` and one for `event`",
                call.kind.function()
            );
            return Err(TableError::Parts(why));
        };
        call.numbers("time", &[time], false)?;
        if is_negative(&self.columns()[time]) {
            let column = call.name(time);
            return Err(call.refused("time", Why::Negative { column }));
        }
        let OwnedColumn::Logical(events) = &self.columns()[event] else {
            let (column, held) = (call.name(event), self.columns()[event].kind());
            return Err(call.refused("event", Why::NoEvent { column, held }));
        };
        let landmarks = match call.given("landmarks") {
            Some(l) => Some(times_of(l).ok_or_else(|| {
                let given = written(l);
                call.refused("landmarks", Why::Landmarks { given })
            })?),
            None => None,
        };

        let mut is_complete = vec![true; self.rows()];
        let mut is_infinite = false;
        let mut lacking = Vec::new();
        for &i in [time, event].iter().chain(&group) {
            let is_lacking = complete(&self.columns()[i], &mut is_complete, &mut is_infinite);
            if is_lacking && !lacking.contains(&call.name(i)) {
                lacking.push(call.name(i));
            }
        }
        let rows = (0..).zip(&is_complete).filter(|(_, is)| **is);
        let rows: Vec<u32> = rows.map(|(i, _)| i).collect();
        if rows.is_empty() {
            return Err(call.without_points([time, event].iter().chain(&group)));
        }
        call.check_groups("group", &group, &is_complete)?;

        let (names, of_row) = match group.first() {
            Some(&i) => {
                let kept = taken([&self.columns()[i]].into_iter(), &rows, 1)?;
                let (names, of_row) = grouped(&kept[0]);
                (names.into_iter().map(Some).collect(), of_row)
            }
            None => (vec![None], vec![0; rows.len()]),
        };
        let mut samples: Vec<Vec<(f64, bool)>> = vec![Vec::new(); names.len()];
        for (&row, at) in rows.iter().zip(of_row) {
            let row = row as usize;
            let of = match &self.columns()[time] {
                OwnedColumn::Integer(x) => f64::from(x[row]),
                // Zero and negative zero are one time.
                OwnedColumn::Double(x) => x[row] + 0.0,
                _ => unreachable!("a column of numbers"),
            };
            samples[at].push((of, events.cells()[row] == 1));
        }
        for of in &mut samples {
            of.sort_unstable_by(|a, b| a.0.total_cmp(&b.0));
        }

        let is_true = |l: &Literal| *l == Literal::Logical(true);
        let risk = call.given("risk_table").is_some_and(is_true).then(|| {
            let last = samples.iter().filter_map(|of| of.last()).map(|x| x.0);
            let last = last.fold(0.0, f64::max);
            let is_whole = matches!(self.columns()[time], OwnedColumn::Integer(_));
            let mut times = drawn_edges(&[0.0, last], is_whole, Some(RISK_STEPS));
            times.retain(|t| *t <= last);
            let at_risk = |of: &Vec<(f64, bool)>| {
                let count = |t: &f64| (of.len() - of.partition_point(|x| x.0 < *t)) as u64;
                times.iter().map(count).collect()
            };
            let counts = samples.iter().map(at_risk).collect();
            Risk { times, counts }
        });
        let curves: Vec<Curve> = names
            .into_iter()
            .zip(&samples)
            .map(|(name, of)| estimated(name, of))
            .collect();
        let points = curves.iter().map(|c| c.time.len() as u64).sum();
        if points > MOST_POINTS {
            let of_rows = false;
            return Err(call.refused("data", Why::Points { points, of_rows }));
        }

        let by: Vec<String> = group.iter().map(|&i| call.name(i)).collect();
        let mut config = Vec::new();
        if call.given("xlab").is_none() {
            config.push(("xlab", text_of(self.label(time))));
        }
        config.extend(landmarks.map(|l| ("landmarks", l)));
        // The curves hold what these three name.
        call.add_options(&mut config, &["time", "event", "group", "show_caption"]);
        let is_shown = |name| call.given(name).is_none_or(is_true);
        if is_shown("show_ci") && is_shown("show_caption") {
            config.push(("caption", text_of("Pointwise 95% confidence band")));
        }
        let drawn = rows.len() as u64;
        let of = self.rows() as u64;
        let chart = Chart(Arc::new(Parts {
            kind: call.kind,
            of: vec![call.name(time)],
            by,
            data: Data::Curves { curves, risk },
            config,
            points: drawn,
        }));
        Ok((chart, call.left_out(of - drawn, of, lacking, is_infinite)))
    }
}

/// `value -> list`: the numbers of `l`, one or a list of them; `None` for another value, or for
/// one that is negative or infinite.
fn times_of(l: &Literal) -> Option<Literal> {
    let items = match l {
        Literal::List(items) => &items[..],
        one => std::slice::from_ref(one),
    };
    let is_time = |l: &Literal| match l {
        Literal::Integer(i) => *i >= 0,
        Literal::Double(x) => x.get() >= 0.0 && x.get().is_finite(),
        _ => false,
    };
    let is_taken = !items.is_empty() && items.iter().all(is_time);
    is_taken.then(|| Literal::List(items.into()))
}

/// `(name, sample) -> curve`: the Kaplan–Meier estimate of `sample`, the times in ascending
/// order, each with whether the event happened then. The curve starts at time 0 and holds each
/// distinct time once. A row whose time ends without the event counts as at risk at that time.
///
/// The band is the pointwise 95% confidence interval by Greenwood's variance on the scale of
/// the logarithm, `exp(log(S) ± 1.96 se)`, cut at 1, which is the default of `survfit()` of R's
/// package survival. It has no value where the curve is 0.
fn estimated(name: Option<String>, sample: &[(f64, bool)]) -> Curve {
    let mut curve = Curve {
        name,
        time: Vec::new(),
        survival: Vec::new(),
        band: Vec::new(),
        n_censor: Vec::new(),
        n_risk: Vec::new(),
    };
    let mut add = |time, survival: f64, variance: f64, censored, at_risk| {
        let (log, half) = (survival.ln(), Z * variance.sqrt());
        curve.time.push(time);
        curve.survival.push(survival);
        curve
            .band
            .push((survival > 0.0).then(|| ((log - half).exp(), (log + half).min(0.0).exp())));
        curve.n_censor.push(censored);
        curve.n_risk.push(at_risk);
    };
    let mut at_risk = sample.len() as u64;
    if sample.first().is_some_and(|x| x.0 > 0.0) {
        add(0.0, 1.0, 0.0, 0, at_risk);
    }
    let (mut survival, mut variance) = (1.0, 0.0);
    for of_time in sample.chunk_by(|a, b| a.0 == b.0) {
        let events = of_time.iter().filter(|x| x.1).count() as u64;
        let (n, left) = (at_risk as f64, (at_risk - events) as f64);
        if events > 0 {
            survival *= left / n;
            variance += events as f64 / (n * left);
        }
        let count = of_time.len() as u64;
        add(of_time[0].0, survival, variance, count - events, at_risk);
        at_risk -= count;
    }
    curve
}

#[cfg(test)]
mod tests;
