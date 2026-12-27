//! The curves fitted to the points of a chart: what a call asks for, and one curve for each
//! group and each column of values.

use super::{Call, as_text};
use crate::ir::Literal;
use crate::problem::and_list;
use crate::table::chart::fit::{self, Family, Fit, NoFit};
use crate::table::chart::refusal::{Curveless, Excluded, FitRefused, Why};
use crate::table::chart::{FitCurve, each_number, is_time};
use crate::table::owned::{OwnedColumn, TableError};

/// The places at which a curve is calculated.
const PLACES: usize = 200;

/// The options of a call that say what of a fit is drawn, which need `fit`.
pub(super) const OF_A_FIT: [&str; 6] = [
    "fit_family",
    "fit_per_group",
    "show_ci",
    "ci_opacity",
    "rsq",
    "show_caption",
];

/// The model of a curve.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Model {
    /// A straight line of the predictor, by a generalized linear model.
    Linear,
    /// A smooth curve, by an additive model.
    Smooth,
}

/// What a call asks of a fit.
pub(super) struct Asked {
    model: Model,
    family: Option<Family>,
    is_per_group: bool,
    has_band: bool,
    has_caption: bool,
    has_rsq: bool,
}

impl Asked {
    /// Adds what a page reads of the fit to `config`, by its names in a document.
    pub fn add_options(&self, call: &Call, config: &mut Vec<(&'static str, Literal)>) {
        for (option, name) in [
            ("fit", "fit"),
            ("fit_per_group", "fit_per_group"),
            ("show_ci", "se"),
            ("ci_opacity", "fit_alpha"),
            ("rsq", "rsq"),
        ] {
            config.extend(call.given(option).map(|l| (name, l.clone())));
        }
    }
}

/// The curves of a chart, and what the chart says of them.
pub(super) struct Fitted {
    pub curves: Vec<FitCurve>,
    /// The groups without a curve, where others have one.
    pub curveless: Option<Curveless>,
    pub caption: Option<String>,
}

impl Call<'_> {
    /// `call -> fit`: what the call asks of a fit; `None` where it asks for none. It is the
    /// one place that reads the options of a fit.
    pub(super) fn asked_fit(&self, x: usize) -> Result<Option<Asked>, TableError> {
        let is = |name, left_out| match self.given(name) {
            Some(Literal::Logical(is)) => *is,
            _ => left_out,
        };
        let Some(model) = self.given("fit").and_then(as_text) else {
            return match OF_A_FIT.into_iter().find(|n| self.given(n).is_some()) {
                Some(option) => {
                    let by = Excluded::NoFit;
                    Err(self.refused(option, Why::Excluded { by }))
                }
                None => Ok(None),
            };
        };
        if is_time(&self.table.columns()[x]) {
            let by = Excluded::Times;
            return Err(self.refused("fit", Why::Excluded { by }));
        }
        let model = match model {
            "gam" => Model::Smooth,
            _ => Model::Linear,
        };
        let family = self.given("fit_family").and_then(as_text).map(|f| match f {
            "binomial" => Family::Binomial,
            "poisson" => Family::Poisson,
            _ => Family::Gaussian,
        });
        Ok(Some(Asked {
            model,
            family,
            is_per_group: is("fit_per_group", true),
            has_band: is("show_ci", true),
            has_caption: is("show_caption", true),
            has_rsq: is("rsq", false),
        }))
    }

    /// The curve of each column of values and each group through the points at the rows of
    /// `is_complete`. A group whose points have no fit has no curve, and the call is refused
    /// where no curve is left.
    pub(super) fn fitted(
        &self,
        asked: &Asked,
        x: usize,
        y: &[usize],
        group: &[usize],
        is_complete: &[bool],
    ) -> Result<Fitted, TableError> {
        let columns = self.table.columns();
        let group = if asked.is_per_group { group } else { &[] };
        let placed = self.placed(&[], group, is_complete)?;
        let count = placed.groups.as_ref().map_or(1, |g| g.texts.len());
        let places = numbers(&columns[x]);
        let mut curves = Vec::new();
        let mut without: Vec<(Option<String>, FitRefused)> = Vec::new();
        let mut drawn: Vec<(Family, bool)> = Vec::new();
        for &i in y {
            let family = self.family_of(asked, i, is_complete)?;
            let values = numbers(&columns[i]);
            let mut points = vec![(Vec::new(), Vec::new()); count];
            for (k, &row) in placed.rows.iter().enumerate() {
                let (at, y) = (places[row as usize], values[row as usize]);
                if y.is_finite() {
                    let group = placed.groups.as_ref().map_or(0, |g| g.of_row[k]);
                    points[group].0.push(at);
                    points[group].1.push(y);
                }
            }
            for (k, (at, y)) in points.iter().enumerate() {
                let name = placed.groups.as_ref().map(|g| g.texts[k].clone());
                let made = match asked.model {
                    Model::Linear => fit::linear(at, y, family, PLACES),
                    Model::Smooth => fit::smooth(at, y, PLACES),
                };
                match made {
                    Ok(fit) => {
                        let has_band = asked.has_band && fit.band.is_some();
                        if !drawn.contains(&(family, has_band)) {
                            drawn.push((family, has_band));
                        }
                        curves.push(FitCurve {
                            y: self.name(i),
                            group: name,
                            has_rsq: family == Family::Gaussian,
                            fit: Fit {
                                band: fit.band.filter(|_| has_band),
                                ..fit
                            },
                        });
                    }
                    Err(why) => {
                        let (x, y) = (self.name(x), self.name(i));
                        without.push((name, FitRefused { why, x, y }));
                    }
                }
            }
        }
        if asked.has_rsq && drawn.iter().any(|(family, _)| *family != Family::Gaussian) {
            let by = Excluded::NoVariance;
            return Err(self.refused("rsq", Why::Excluded { by }));
        }
        if curves.is_empty() {
            let (_, of) = without.swap_remove(0);
            let argument = match of.why {
                NoFit::Rows(_) => "data",
                NoFit::OnePlace | NoFit::Places(_) | NoFit::Alike { .. } => "x",
                NoFit::OneOutcome | NoFit::Separated => "y",
                NoFit::Unsteady => "fit",
            };
            return Err(self.refused(argument, Why::Fit { of }));
        }
        let of = curves.len() + without.len();
        let curveless = (!without.is_empty()).then(|| {
            let missing = without.len() as u64;
            let (group, first) = without.swap_remove(0);
            Curveless {
                kind: self.kind,
                missing,
                of: of as u64,
                group,
                first,
            }
        });
        let caption = asked.has_caption.then(|| caption(asked.model, &drawn));
        Ok(Fitted {
            curves,
            curveless,
            caption,
        })
    }

    /// The family of the values of the column `i`: the one that the call states, or else
    /// binomial for logical values and Gaussian for numbers. Values that it does not take
    /// are refused, and so is a smooth curve of another family than the Gaussian.
    fn family_of(
        &self,
        asked: &Asked,
        i: usize,
        is_complete: &[bool],
    ) -> Result<Family, TableError> {
        let column = &self.table.columns()[i];
        let is_logical = matches!(column, OwnedColumn::Logical(_));
        let family = match asked.family {
            None if is_logical => Family::Binomial,
            stated => stated.unwrap_or(Family::Gaussian),
        };
        if is_logical && family != Family::Binomial {
            let column = self.name(i);
            return Err(self.refused("fit_family", Why::FamilyOfLogical { column, family }));
        }
        let takes = |x: f64| match family {
            Family::Gaussian => true,
            Family::Binomial => x == 0.0 || x == 1.0,
            Family::Poisson => x >= 0.0 && x.fract() == 0.0,
        };
        let values = numbers(column);
        let mut drawn = values
            .iter()
            .zip(is_complete)
            .filter(|(x, is)| **is && x.is_finite());
        if !drawn.all(|(x, _)| takes(*x)) {
            let column = self.name(i);
            return Err(self.refused("y", Why::Outcomes { column, family }));
        }
        match asked.model == Model::Smooth && family != Family::Gaussian {
            true => Err(self.refused("fit", Why::SmoothFamily { family })),
            false => Ok(family),
        }
    }
}

/// `column -> numbers`: the numbers of `column`, 0 and 1 for logical values, and `NaN` for a
/// missing one.
pub(super) fn numbers(column: &OwnedColumn) -> Vec<f64> {
    if let OwnedColumn::Logical(x) = column {
        let number = |&c: &i32| {
            if c == i32::MIN {
                f64::NAN
            } else {
                f64::from(c)
            }
        };
        return x.cells().iter().map(number).collect();
    }
    let mut of = Vec::with_capacity(column.len());
    each_number(column, |x| of.push(x.unwrap_or(f64::NAN)));
    of
}

/// The line under a chart that says what its curves and their bands are.
fn caption(model: Model, drawn: &[(Family, bool)]) -> String {
    let mut of: Vec<String> = Vec::new();
    for (family, _) in drawn {
        let name = match (model, family) {
            (Model::Smooth, _) => "GAM",
            (_, Family::Gaussian) => "linear",
            (_, Family::Binomial) => "logistic",
            (_, Family::Poisson) => "Poisson",
        };
        if !of.iter().any(|n| n == name) {
            of.push(name.to_string());
        }
    }
    let plural = if of.len() > 1 { "s" } else { "" };
    let mut text = format!("{} fit{plural}", and_list(&of));
    text[..1].make_ascii_uppercase();
    if model == Model::Smooth {
        text.push_str(" (REML)");
    }
    if drawn.iter().any(|(_, has_band)| *has_band) {
        text.push_str(", pointwise 95% confidence band of the mean");
    }
    text
}

#[cfg(test)]
mod tests;
