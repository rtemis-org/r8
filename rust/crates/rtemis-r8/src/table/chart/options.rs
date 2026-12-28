//! The parameters of the functions that draw charts, each declared once: its name, its type,
//! and its description, which a host's help, completion, and checks read.
//!
//! The names are those of the config of `@rtemis/draw`. An option that a call leaves out is
//! absent from the document, and the builder of the chart decides it; the description states
//! what it decides.

use std::sync::LazyLock;

use crate::ir::build::{DoubleSpec, character, double, integer, logical, vec};
use crate::ir::{FieldType, Literal, Param, ParamDef};

/// The parameters of `draw_scatter()`.
pub(super) static SCATTER: LazyLock<Vec<ParamDef>> = LazyLock::new(|| {
    let mut of = vec![
        parameter("data", None, "The table whose columns the chart draws."),
        column(
            "x",
            "The column along the horizontal axis: numbers, dates, or date-times.",
        ),
        ParamDef::Full(Param {
            columns_of: Some("data".into()),
            ..param(
                "y",
                Some(list(text(), 1)),
                "The column of numbers along the vertical axis, or of logical values where `fit` is given; or a list of several, each a series.",
            )
        }),
        optional(column(
            "size",
            "A column of numbers, none negative, that sets the area of each point.",
        )),
        optional(column(
            "group",
            "A column whose values give the points their colors and the legend its entries.",
        )),
        optional(column(
            "color",
            "A column of numbers that a continuous scale colors, in place of `group`.",
        )),
        optional(column(
            "hover",
            "A column whose value labels a point under the pointer.",
        )),
    ];
    of.extend(fits());
    of.extend(axes());
    of.extend(points());
    of.extend(legend());
    of
});

/// The parameters of `draw_line()`.
pub(super) static LINES: LazyLock<Vec<ParamDef>> = LazyLock::new(|| {
    let mut of = vec![
        parameter("data", None, "The table whose columns the chart draws."),
        column(
            "x",
            "The column along the horizontal axis, by which each line joins its rows: numbers, dates, date-times, or categories.",
        ),
        ParamDef::Full(Param {
            columns_of: Some("data".into()),
            ..param(
                "y",
                Some(list(text(), 1)),
                "The column of numbers along the vertical axis, or a list of several, each a line.",
            )
        }),
        optional(column(
            "group",
            "A column whose values give the rows their lines, each with its color.",
        )),
        flag(
            "area",
            "Whether the area between each line and 0 is filled.",
        ),
        flag(
            "stack",
            "Whether each line stands on the sum of those before it, which needs `area`.",
        ),
        flag(
            "points",
            "Whether each value has a marker. A value without a neighbor to join always has one.",
        ),
        palette(),
    ];
    of.extend(limits());
    of.extend(labels("the column's description or name, with its unit,"));
    of.push(zoom());
    of.extend(legend());
    of
});

/// The parameters of `draw_histogram()`.
pub(super) static HISTOGRAM: LazyLock<Vec<ParamDef>> = LazyLock::new(|| {
    let mut of = vec![
        parameter("data", None, "The table whose column the chart draws."),
        column(
            "x",
            "The column of numbers, dates, or date-times whose values the bars count.",
        ),
        optional(column(
            "group",
            "A column whose values give the rows their groups, each with bars of its own color.",
        )),
        option(
            "bins",
            // Values on both sides of 0 take two bins or more, since 0 is always an edge.
            Some(integer(Some(2.0), Some(1000.0), None, true).expect("the type of a count")),
            "The most bars of a group, from 2 to 1000; 5 to 20 if left out, more for more values. Each bar is 1, 2, or 5 times a power of ten wide, or a unit of the calendar for dates, so that a chart has at most so many, and often fewer.",
        ),
        option(
            "normalization",
            Some(choice(&["count", "probability", "percent", "density"])),
            "What the height of a bar is: `\"count\"`, the choice if left out, how many values it holds; `\"probability\"` or `\"percent\"`, their part of the values of the group; or `\"density\"`, that part divided by the width of the bar, which dates and date-times do not take.",
        ),
        option(
            "bar_mode",
            Some(choice(&["overlay", "group", "stack"])),
            "Where the bars of several groups stand: `\"overlay\"`, the choice if left out, one in front of another; `\"group\"`, side by side; or `\"stack\"`, one on top of another.",
        ),
        palette(),
        option(
            "fill_alpha",
            Some(number(Some(0.0), None, Some(1.0))),
            "The opacity of the bars, from 0 to 1; 0.75 if left out, and 0.5 where bars stand in front of others.",
        ),
        option(
            "border_alpha",
            Some(number(Some(0.0), None, Some(1.0))),
            "The opacity of the borders of the bars, from 0 to 1; 1 if left out.",
        ),
    ];
    of.extend(labels("what `normalization` states"));
    of.push(zoom());
    of.extend(legend());
    of
});

/// The parameters of `draw_density()`.
pub(super) static DENSITY: LazyLock<Vec<ParamDef>> = LazyLock::new(|| {
    let mut of = vec![
        parameter("data", None, "The table whose column the chart draws."),
        column(
            "x",
            "The column of numbers whose distribution the curves show.",
        ),
        optional(column(
            "group",
            "A column whose values give the rows their groups, each with a curve of its own color.",
        )),
        option(
            "mode",
            Some(choice(&["overlap", "ridge"])),
            "Where the curves of several groups stand: `\"overlap\"`, the choice if left out, one in front of another; or `\"ridge\"`, each in a row of its own.",
        ),
        option(
            "order",
            Some(choice(&["input", "mean", "median"])),
            "The order of the groups: `\"input\"`, the choice if left out, that of `summarize()`; or by falling `\"mean\"` or `\"median\"` of their values.",
        ),
    ];
    of.extend(widths());
    of.extend([
        palette(),
        option(
            "fill_alpha",
            Some(number(Some(0.0), None, Some(1.0))),
            "The opacity of the areas under the curves, from 0 to 1; 0.25 if left out.",
        ),
    ]);
    of.extend(labels("`Density`"));
    of.push(zoom());
    of.extend(legend());
    of
});

/// The parameters of `draw_bar()`, which name the data by role, so that `horizontal` turns
/// the picture and no argument changes its meaning.
pub(super) static BARS: LazyLock<Vec<ParamDef>> = LazyLock::new(|| {
    let mut of = vec![
        parameter("data", None, "The table whose columns the chart draws."),
        column("category", "The column whose values name the bars."),
        optional(column(
            "value",
            "The column of numbers that gives each bar its length, one row for each bar; if left out, a bar counts the rows of its category.",
        )),
        optional(column(
            "group",
            "A column whose values give each category several bars, each group with its color.",
        )),
        flag(
            "horizontal",
            "Whether the bars lie, with the categories from top to bottom.",
        ),
        flag(
            "stack",
            "Whether the bars of the groups stand on top of each other, and not side by side.",
        ),
        option(
            "order",
            Some(choice(&["input", "increasing", "decreasing"])),
            "The order of the categories: `\"input\"`, the choice if left out, that of the rows, and of the counts that of `summarize()`; or `\"increasing\"` or `\"decreasing\"`, by the sum of the bars of a category.",
        ),
        option(
            "bar_width",
            Some(number(None, Some(0.0), None)),
            "The width of a bar in pixels; by the space of the chart if left out.",
        ),
        option(
            "palette",
            Some(list(text(), 1)),
            "The colors of the groups, or of the bars where `group` is left out, such as `[\"#16A0AC\", \"orange\"]`.",
        ),
        option(
            "value_limits",
            None,
            "The lowest and the highest value of the axis of the values, such as `[0, 100]`.",
        ),
        option(
            "category_label",
            Some(text()),
            "The label of the axis of the categories; the column's description or name if left out.",
        ),
        option(
            "value_label",
            Some(text()),
            "The label of the axis of the values; the column's description or name, with its unit, or `Count` if left out.",
        ),
        option("title", Some(text()), "The title of the chart."),
        zoom(),
    ];
    of.extend(legend());
    of
});

/// The parameters of `draw_boxplot()`.
pub(super) static BOXES: LazyLock<Vec<ParamDef>> = LazyLock::new(|| {
    let points = "The values that have a point: `\"outliers\"`, the choice if left out, those past the ends of the whiskers; `\"all\"`; or `\"none\"`. A chart draws at most 10,000 of them.";
    summaries(["box", "boxes"], points, Vec::new())
});

/// The parameters of `draw_violin()`.
pub(super) static VIOLINS: LazyLock<Vec<ParamDef>> = LazyLock::new(|| {
    let points = "The values that have a point: `\"none\"`, the choice if left out; `\"outliers\"`, the choice with `show_box`, those farther from the box than 1.5 times its height; or `\"all\"`. A chart draws at most 10,000 of them.";
    let mut own = vec![flag(
        "show_box",
        "Whether each violin has a narrow box of its quartiles.",
    )];
    own.extend(widths());
    summaries(["violin", "violins"], points, own)
});

/// The parameters of a chart that summarizes numbers by category in shapes named `one` and
/// `several`, which name the data by role, as those of `draw_bar()`. `points` describes the
/// option of that name, and the parameters `own` follow it.
fn summaries([one, several]: [&str; 2], points: &str, own: Vec<ParamDef>) -> Vec<ParamDef> {
    let mut of = vec![
        parameter("data", None, "The table whose columns the chart draws."),
        ParamDef::Full(Param {
            columns_of: Some("data".into()),
            ..param(
                "value",
                Some(list(text(), 1)),
                &format!(
                    "The column of numbers that the {several} summarize, or a list of several, each with its {one}."
                ),
            )
        }),
        optional(column(
            "category",
            &format!(
                "A column whose values name the {several}; one {one} of every row if left out."
            ),
        )),
        optional(column(
            "group",
            &format!(
                "A column whose values give each category several {several}, each group with its color."
            ),
        )),
        flag(
            "horizontal",
            &format!("Whether the {several} lie, with the categories from top to bottom."),
        ),
        option("points", Some(choice(&["outliers", "all", "none"])), points),
    ];
    of.extend(own);
    of.extend([
        flag(
            "show_mean",
            &format!("Whether each {one} has a mark at the mean of its values."),
        ),
        option(
            "order",
            Some(choice(&["input", "mean", "median"])),
            "The order of the categories: `\"input\"`, the choice if left out, that of `summarize()`; or by falling `\"mean\"` or `\"median\"` of their values.",
        ),
        palette(),
        option(
            "fill_alpha",
            Some(number(Some(0.0), None, Some(1.0))),
            &format!("The opacity of the {several}, from 0 to 1; 0.25 if left out."),
        ),
        option(
            "point_size",
            Some(number(None, Some(0.0), None)),
            "The width of a point in pixels; 5 if left out.",
        ),
        option(
            "point_alpha",
            Some(number(Some(0.0), None, Some(1.0))),
            "The opacity of the points, from 0 to 1; 0.6 if left out.",
        ),
        option(
            "value_limits",
            None,
            "The lowest and the highest value of the axis of the values, such as `[0, 100]`.",
        ),
        option(
            "category_label",
            Some(text()),
            "The label of the axis of the categories; the column's description or name if left out.",
        ),
        option(
            "value_label",
            Some(text()),
            "The label of the axis of the values; the column's description or name, with its unit, if left out.",
        ),
        option("title", Some(text()), "The title of the chart."),
        zoom(),
    ]);
    of.extend(legend());
    of
}

/// The parameters of `draw_heatmap()`.
pub(super) static HEATMAP: LazyLock<Vec<ParamDef>> = LazyLock::new(|| {
    vec![
        parameter(
            "data",
            None,
            "The table whose columns the chart draws, with one row for each cell.",
        ),
        column("x", "The column whose values name the columns of cells."),
        column("y", "The column whose values name the rows of cells."),
        column(
            "value",
            "The column of numbers that gives each cell its color.",
        ),
        flag(
            "symmetric",
            "Whether the row of `a` and `b` fills the cell of `b` and `a` too, as for the table of `pairwise_cor()`, which has one row for each pair of columns. A cell of the diagonal without a row stays empty.",
        ),
        flag("show_values", "Whether each cell shows its number."),
        option(
            "value_digits",
            Some(integer(Some(0.0), Some(20.0), None, true).expect("the type of a count")),
            "The decimals of the numbers; 2 if left out, or 0 where every number is whole.",
        ),
        option(
            "value_limits",
            None,
            "The numbers at the two ends of the color scale, such as `[-1, 1]`; the range of the numbers if left out.",
        ),
        option(
            "colormap",
            Some(list(text(), 2)),
            "Two or more colors of the scale, from low to high.",
        ),
        option(
            "square_cells",
            Some(logical()),
            "Whether the cells are squares; if left out, where the rows and the columns are as many.",
        ),
        option("title", Some(text()), "The title of the chart."),
    ]
});

/// The parameters of `draw_survival()`.
pub(super) static SURVIVAL: LazyLock<Vec<ParamDef>> = LazyLock::new(|| {
    let mut of = vec![
        parameter("data", None, "The table whose columns the chart draws."),
        column(
            "time",
            "The column of numbers, none negative, that holds for each row the time of the event, or the last time at which it had not happened.",
        ),
        column(
            "event",
            "The column of logical values that says of each row whether the event happened at its time.",
        ),
        optional(column(
            "group",
            "A column whose values give the rows their groups, each with a curve of its own color.",
        )),
        shown(
            "show_ci",
            "Whether each curve has a band, the 95% confidence interval at each time.",
        ),
        shown(
            "show_censors",
            "Whether a curve has a mark at each time at which a row ends without the event.",
        ),
        shown(
            "show_median",
            "Whether to draw the time at which each curve falls to one half.",
        ),
        option(
            "landmarks",
            None,
            "A time, or a list of them, at which each curve is labeled with its percent, such as `[12, 24]`.",
        ),
        show_caption(),
        flag(
            "risk_table",
            "Whether to write under the chart how many rows of each group reach a time without the event.",
        ),
        option(
            "line_width",
            Some(number(None, Some(0.0), None)),
            "The width of the curves in pixels; 2 if left out.",
        ),
        option(
            "ci_opacity",
            Some(number(Some(0.0), None, Some(1.0))),
            "The opacity of the bands, from 0 to 1; 0.15 if left out.",
        ),
        palette(),
    ];
    of.extend(labels("`Survival probability`"));
    of.extend(legend());
    of
});

/// The labels of the axes, that of the vertical one `y` if left out, and the title.
fn labels(y: &str) -> [ParamDef; 3] {
    let ylab = format!("The label of the vertical axis; {y} if left out.");
    [
        option(
            "xlab",
            Some(text()),
            "The label of the horizontal axis; the column's description or name, with its unit, if left out.",
        ),
        option("ylab", Some(text()), &ylab),
        option("title", Some(text()), "The title of the chart."),
    ]
}

fn palette() -> ParamDef {
    option(
        "palette",
        Some(list(text(), 1)),
        "The colors of the groups, such as `[\"#16A0AC\", \"orange\"]`.",
    )
}

fn zoom() -> ParamDef {
    flag(
        "zoom",
        "Whether the pointer zooms and moves the chart: Shift and the wheel, or a drag.",
    )
}

/// The options of two axes of numbers.
fn axes() -> Vec<ParamDef> {
    let mut of = vec![
        flag("square", "Whether the plot is as high as it is wide."),
        flag(
            "equal_axes",
            "Whether one unit has the same length on both axes.",
        ),
    ];
    of.extend(limits());
    of.extend(labels("the column's description or name, with its unit,"));
    of
}

/// The options of the ranges of two axes.
fn limits() -> [ParamDef; 3] {
    [
        // Two numbers, or two dates in quotes where `x` holds times.
        option(
            "xlim",
            None,
            "The lowest and the highest value of the horizontal axis, such as `[0, 100]`.",
        ),
        option(
            "ylim",
            None,
            "The lowest and the highest value of the vertical axis, such as `[0, 100]`.",
        ),
        option(
            "pad",
            Some(number(Some(0.0), None, None)),
            "The part of the range of the data that each axis adds at both ends; 0.04 if left out.",
        ),
    ]
}

/// The options of the curves fitted to points.
fn fits() -> [ParamDef; 7] {
    [
        option(
            "fit",
            Some(choice(&["glm", "gam"])),
            "The curve through the points: `\"glm\"`, a straight line, or `\"gam\"`, a smooth curve: a cubic regression spline whose smoothness restricted maximum likelihood (REML) selects.",
        ),
        option(
            "fit_family",
            Some(choice(&["gaussian", "binomial", "poisson"])),
            "The distribution of `y`: `\"gaussian\"`, the choice for numbers; `\"binomial\"`, that for logical values, whose curve is a probability; or `\"poisson\"`, for counts.",
        ),
        shown("fit_per_group", "Whether each group has its own curve."),
        shown(
            "show_ci",
            "Whether each curve has a band, the pointwise 95% confidence interval of its mean, by Student's t distribution for `\"gaussian\"` and the normal distribution for the others.",
        ),
        option(
            "ci_opacity",
            Some(number(Some(0.0), None, Some(1.0))),
            "The opacity of the bands, from 0 to 1; 0.25 if left out.",
        ),
        flag(
            "rsq",
            "Whether the legend states the part of the variance that each curve explains, for `\"gaussian\"` alone.",
        ),
        show_caption(),
    ]
}

/// The switch of the line under a chart that says what its curves and bands are.
fn show_caption() -> ParamDef {
    shown(
        "show_caption",
        "Whether a line under the chart says what the curves and their bands are.",
    )
}

/// The options of points.
fn points() -> Vec<ParamDef> {
    vec![
        option(
            "point_size",
            Some(number(None, Some(0.0), None)),
            "The width of a point in pixels; 6 if left out. With `size`, the largest point is five times as wide, or follows the plot's width if `point_size` is left out.",
        ),
        option(
            "point_alpha",
            Some(number(Some(0.0), None, Some(1.0))),
            "The opacity of the points, from 0 to 1; lower for more points if left out.",
        ),
        palette(),
        option(
            "color_scale",
            Some(choice(&["sequential", "diverging"])),
            "How `color` is scaled: `\"sequential\"` from its lowest to its highest value, the choice if left out, or `\"diverging\"` around zero.",
        ),
        option(
            "colormap",
            Some(list(text(), 2)),
            "Two or more colors of the scale of `color`, from low to high.",
        ),
        option(
            "color_title",
            Some(text()),
            "The title of the scale of `color`; made as `xlab` if left out.",
        ),
        option(
            "size_title",
            Some(text()),
            "The title of the key of `size`; made as `xlab` if left out.",
        ),
        flag("rug", "Whether each point has a mark on both axes."),
        flag(
            "diagonal",
            "Whether to draw the line on which `x` and `y` are equal.",
        ),
        option(
            "diagonal_color",
            Some(text()),
            "The color of that line; gray if left out.",
        ),
        zoom(),
    ]
}

/// The options of the bandwidth of a density.
fn widths() -> [ParamDef; 2] {
    [
        option(
            "bandwidth",
            Some(number(None, Some(0.0), None)),
            "How far each value spreads, in its own unit: the standard deviation of the normal curve around it; if left out, Silverman's rule of thumb gives each group its own.",
        ),
        option(
            "adjust",
            Some(number(None, Some(0.0), None)),
            "The factor that multiplies the bandwidth, such as 0.5 for more detail or 2 for a smoother curve; 1 if left out.",
        ),
    ]
}

/// The options of a legend.
fn legend() -> Vec<ParamDef> {
    vec![
        option(
            "legend_position",
            Some(choice(&[
                "top",
                "bottom",
                "left",
                "right",
                "top-left",
                "top-right",
                "bottom-left",
                "bottom-right",
            ])),
            "The edge or the corner of the plot at which the legend stands; `\"top\"` if left out.",
        ),
        option(
            "legend_placement",
            Some(choice(&["outside", "inside"])),
            "Whether the legend stands `\"outside\"` the plot, the choice if left out, or `\"inside\"` it.",
        ),
        option("legend_title", Some(text()), "The title of the legend."),
    ]
}

fn param(name: &str, ty: Option<FieldType>, description: &str) -> Param {
    Param {
        name: name.into(),
        dispatch: false,
        ty,
        default: None,
        host_default: None,
        decided_default: false,
        compute: None,
        description: description.into(),
        columns_of: None,
    }
}

fn parameter(name: &str, ty: Option<FieldType>, description: &str) -> ParamDef {
    ParamDef::Full(param(name, ty, description))
}

/// A parameter that takes the name of one column of `data`.
fn column(name: &str, description: &str) -> ParamDef {
    ParamDef::Full(Param {
        columns_of: Some("data".into()),
        ..param(name, Some(text()), description)
    })
}

/// `p`, which a call may leave out.
fn optional(p: ParamDef) -> ParamDef {
    match p {
        ParamDef::Full(p) => ParamDef::Full(Param {
            default: Some(Box::new(Literal::Null)),
            ..p
        }),
        name => name,
    }
}

fn option(name: &str, ty: Option<FieldType>, description: &str) -> ParamDef {
    optional(parameter(name, ty, description))
}

fn flag(name: &str, description: &str) -> ParamDef {
    let description = format!("{description} `false` if left out.");
    option(name, Some(logical()), &description)
}

/// A flag that is set where the call leaves it out.
fn shown(name: &str, description: &str) -> ParamDef {
    let description = format!("{description} `true` if left out.");
    option(name, Some(logical()), &description)
}

fn text() -> FieldType {
    character(None, None).expect("the type of a text")
}

fn choice(values: &[&str]) -> FieldType {
    let values = values.iter().map(ToString::to_string).collect();
    character(None, Some(values)).expect("the type of a choice")
}

/// Finite numbers from `min`, or above `above`, up to `max`.
fn number(min: Option<f64>, above: Option<f64>, max: Option<f64>) -> FieldType {
    let spec = DoubleSpec {
        min,
        max,
        exclusive_min: above.or(min.is_none().then_some(f64::NEG_INFINITY)),
        exclusive_max: max.is_none().then_some(f64::INFINITY),
        integers: true,
        ..Default::default()
    };
    double(spec).expect("the type of a number")
}

/// Lists of `least` or more values of the type `of`.
fn list(of: FieldType, least: u32) -> FieldType {
    vec(of, Some(f64::from(least)), None, false).expect("the type of a list")
}
