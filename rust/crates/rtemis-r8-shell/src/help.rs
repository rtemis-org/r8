//! The help of the prompt: the functions, the commands, and how a name reads, and
//! for one function its arguments, as the core declares them.

use rtemis_r8::ir::{FieldType, Literal, Logic, ParamDef, type_text};
use rtemis_r8::name::{nearest, sharing_word};
use rtemis_r8::problem::series;
use rtemis_r8_lang::ValueKind;
use rtemis_r8_parser::ParsedExprKind;

use rtemis_r8::chart::ChartKind;

use crate::call::{CALCS, DATA, FUNCTIONS, MAP, RULE, Takes, is_required};
use crate::complete::fit;
use crate::file_values::{DIRECTORY, FILE};
use crate::files;
use crate::habits::{Habit, habit};
use crate::highlight::{Highlight, highlight_code, highlight_tokens};
use crate::remove::REMOVE;
use crate::session::{SYNTAX, Session};
use crate::syntax;
use crate::topics;
use crate::words;
use crate::workflow::{
    FORMAT_SHELL, OUTPUT_DIRECTORY, OUTPUT_FILE, WORKFLOW, default_text, is_of_program,
};

/// The characters in a line of the help.
const WIDTH: usize = 80;

/// The width of the headings `Usage`, `Examples`, and `Returns`, beside which their texts
/// stand.
const HEADING: usize = 10;

/// What stands for the value of an argument that a call may leave out and that has no
/// default.
const OPTIONAL: &str = "optional";

/// The heading of the functions of [`STEP_HELP`].
const OF_WORKFLOWS: &str = "Functions of a workflow";

/// The longest name that shares its line with its explanation.
const NAME_WIDTH: usize = 18;

/// What a function does, and two calls of it over the tables `labs`, `sites`, and
/// `trial`: for a function that takes a table, the regular call, then the call in a pipeline.
struct About {
    name: &'static str,
    does: &'static str,
    examples: [&'static str; 2],
    /// What the function gives, in sentences.
    returns: &'static str,
    /// Another form of the call: a sentence on it, and its calls.
    more: Option<(&'static str, &'static [&'static str])>,
}

const fn about(
    name: &'static str,
    does: &'static str,
    examples: [&'static str; 2],
    returns: &'static str,
) -> About {
    About {
        name,
        does,
        examples,
        returns,
        more: None,
    }
}

impl About {
    const fn more(self, does: &'static str, calls: &'static [&'static str]) -> About {
        About {
            more: Some((does, calls)),
            ..self
        }
    }
}

/// The functions, in the order in which a session uses them.
const HELP: [About; 38] = [
    about(
        "read_table",
        "reads a CSV, TSV, or Parquet file",
        [
            "labs = read_table(\"labs.csv\")",
            "read_table(\"labs.csv\", missing_strings = [\"\", \"NA\", \"unknown\"])",
        ],
        "A table with the rows and the columns of the file. Each column has the type that all its cells fit, unless `infer_types` says otherwise.",
    )
    .more(
        "Some of the columns, and the rows where a condition is true:",
        &["read_table(\"labs.csv\", columns = [id, crp], filter = crp > 10)"],
    ),
    about(
        "write_table",
        "writes a table to a CSV, TSV, or Parquet file",
        [
            "write_table(labs, \"copy.csv\")",
            "labs |> write_table(\"copy.csv\", overwrite = true)",
        ],
        "The path of the file, as a string.",
    )
    .more(
        "A step of a workflow names the file by `output_file()`, and gives the file, which stands in the folder of the run:",
        &["workflow high(labs: File) -> File {\n  rows = read_table(labs, filter = crp > 10)\n  write_table(rows, output_file(\"high.csv\"))\n}"],
    ),
    about(
        "write",
        "writes a table (.r8d), a chart (.html), a file, or a directory",
        [
            "write(labs, \"labs.r8d\")",
            "labs |> write(\"labs.r8d\", overwrite = true)",
        ],
        "The path of the file, as a string.",
    )
    .more(
        "A chart takes a page (.html), which any browser draws. The page holds the values of the chart, and so gives them to whoever has the file. A file takes any path, with its secondary files beside it, and a directory takes a new one. The drive shares their contents with the originals where it can, so that a copy takes no space:",
        &[
            "labs |> draw_scatter(age, crp) |> write(\"crp.html\")",
            "File(\"genome.fa\", secondary_files = \".fai\") |> write(\"copy.fa\")",
        ],
    ),
    about(
        "read",
        "reads a table from an R8 data file (.r8d)",
        [
            "labs = read(\"labs.r8d\")",
            "read(\"labs.r8d\", columns = [id, crp])",
        ],
        "The table that `write()` wrote, with its types, units, and descriptions.",
    ),
    about(
        FILE,
        "gives a file as a value, known by its contents",
        [
            "File(\"labs.csv\")",
            "File(\"genome.fa\", secondary_files = \".fai\")",
        ],
        "A file, with its name, its size, and the SHA-256 of its contents, which are read whole. Two files of equal contents are equal, whatever their names.",
    )
    .more(
        "As a type, such as that of a parameter, it can state `format`, the ending of the file's name, and `secondary_files`, those that must stand beside it:",
        &["workflow start(genome: File(secondary_files = \".fai\")) -> File {\n  program(\"head\", [genome], stdout = output_file(\"start.fa\"))\n}"],
    ),
    about(
        DIRECTORY,
        "gives a directory as a value, known by the contents of its files",
        ["Directory(\"runs\")", "Directory(\"runs/s1\")"],
        "A directory, with the path, the size, and the SHA-256 of the contents of each file in it, at any depth. Files that the operating system adds, such as `.DS_Store`, are left out, with a message.",
    )
    .more(
        "As a type, such as that of a parameter, it can state `must_contain`, the paths that the directory holds:",
        &["workflow listed(run: Directory(must_contain = \"counts.csv\")) -> File {\n  program(\"ls\", [run], stdout = output_file(\"listed.txt\"))\n}"],
    ),
    about(
        "filter",
        "keeps the rows where a condition is true",
        ["filter(labs, crp > 10)", "labs |> filter(crp > 10)"],
        "A table with the same columns and the rows where the condition is true, in their order. A condition that is missing in a row is refused: `crp > 10 ?? false` leaves these rows out, and `crp > 10 ?? true` keeps them. A condition that reads no column, such as `true`, keeps every row or none, with a message that `verbosity = 0` leaves out.",
    )
    .more(
        "Over an array, it keeps the items for which a function of the item `.x` is true:",
        &["filter([1, 4, 9], .x > 2)"],
    ),
    about(
        "map",
        "gives each column of a table, or each item of an array, to a function",
        [
            "labs |> select([age, crp]) |> map(mean)",
            "map([1.0, 4.0, 9.0], sqrt)",
        ],
        "Of a table, a table with the same columns and the values that the function gives for each: one row for `mean`, two for `range`, and every row for `|v| v - mean(v)`. Of an array, an array of the same length.",
    )
    .more(
        "The item is `.x`, or has the name that the function gives it:",
        &["map([1, 4, 9], .x * 2)", "map([1, 4, 9], |v| v * 2)"],
    ),
    about(
        "select",
        "keeps the columns that a list names",
        [
            "select(labs, [id, crp])",
            "labs |> select([id, crp])",
        ],
        "A table with the same rows and the named columns, in the order of the list.",
    )
    .more(
        "`each()` selects columns by their type or their name:",
        &["labs |> select([id, each(base_type = \"double\")])"],
    ),
    about(
        "drop",
        "leaves out the columns that a list names",
        [
            "drop(labs, [age, visit])",
            "labs |> drop([age, visit])",
        ],
        "A table with the same rows and the other columns.",
    )
    .more(
        "`each()` selects columns by their type or their name:",
        &["labs |> drop(each(starts_with = \"v\"))"],
    ),
    about(
        "rename",
        "gives columns new names",
        [
            "rename(labs, [\"id\", \"crp\"], [\"patient\", \"crp_mg_l\"])",
            "labs |> rename([\"id\", \"crp\"], [\"patient\", \"crp_mg_l\"])",
        ],
        "A table with the same rows and columns, under the new names.",
    ),
    about(
        "set_levels",
        "gives a column its categories, the levels, in an order",
        [
            "set_levels(labs, site, [\"south\", \"north\", \"east\"])",
            "labs |> set_levels(site, [\"south\", \"north\", \"east\"])",
        ],
        "A table whose column is categorical, with exactly these levels. Each cell keeps its text. The list must have the text of every cell. A level that the column had before and that is not in the list is removed, with a message.",
    ),
    about(
        "nan_to_missing",
        "makes each `NaN` a missing value",
        ["nan_to_missing(labs, crp)", "labs |> nan_to_missing(crp)"],
        "A table with the same rows, whose columns can be missing. A message counts the values that changed in each column. Programs such as numpy write a gap as NaN, which r8 reads as a number.",
    )
    .more(
        "Without a column, it takes every column of doubles. In a calculation, `nan_to_missing()` takes a number:",
        &[
            "labs |> nan_to_missing()",
            "labs |> set({log_crp: nan_to_missing(log(crp - 10))})",
        ],
    ),
    about(
        "omit_missing",
        "keeps the rows without a missing value",
        ["omit_missing(labs, crp)", "labs |> omit_missing([crp, age])"],
        "A table of the rows that have a value in each of these columns, in their order. Such a column can then hold no missing value, unless the table's type says that it can. `NaN` is a number and stays. A message counts the rows that are left out.",
    )
    .more(
        "Without a column, it takes every column. In a calculation, it leaves out the missing values that the function around it reads, and of an array the missing items:",
        &[
            "labs |> omit_missing()",
            "labs |> summarize({mean_crp: mean(omit_missing(crp))}, by = site)",
            "omit_missing([4, missing])",
        ],
    ),
    about(
        "require_nonmissing",
        "gives the table, which must have no missing value",
        [
            "require_nonmissing(labs, id)",
            "labs |> require_nonmissing([id, visit])",
        ],
        "The same table. These columns can then hold no missing value, unless the table's type says that they can. A missing value is an error that names its column and its row.",
    )
    .more(
        "Without a column, it takes every column. In a calculation, it gives the value, which must not be missing:",
        &[
            "labs |> select([id, site]) |> require_nonmissing()",
            "labs |> set({north: require_nonmissing(site) == \"north\"})",
        ],
    ),
    about(
        "rename_levels",
        "gives categories of a column, its levels, new names",
        [
            "rename_levels(labs, site, [\"north\"], [\"Oslo\"])",
            "labs |> rename_levels(site, [\"north\"], [\"Oslo\"])",
        ],
        "A table with the same rows, whose cells have the new names. The column must be categorical, as `set_levels()` makes one of texts. Levels of one new name become one level.",
    ),
    about(
        "set",
        "adds columns, or replaces them, by calculations",
        [
            "set(labs, {log_crp: log(crp), is_high: crp > 10})",
            "labs |> set({log_crp: log(crp), is_high: crp > 10})",
        ],
        "A table with the same rows. A new column stands after the others, and one that is replaced keeps its place.",
    )
    .more(
        "A calculation without a name gives `crp_log`, `missing` removes a unit, and `types` changes the type of a column:",
        &[
            "labs |> set({log(crp)})",
            "labs |> set(unit = {crp: \"mg/L\", age: missing})",
            "labs |> set(types = {age: double(allow_missing = true)})",
        ],
    ),
    about(
        "sort",
        "orders the rows",
        [
            "sort(labs, [site, crp], descending = crp)",
            "labs |> sort([site, crp], descending = crp)",
        ],
        "A table with the same columns and rows, in the new order. Rows with equal values keep their order, and in both directions NaN comes after the numbers, and a missing value last.",
    ),
    about(
        "summarize",
        "computes one row for each group of rows",
        [
            "summarize(labs, {n: n(), mean_age: mean(age)}, by = site)",
            "labs |> summarize({n: n(), mean_age: mean(age)}, by = site)",
        ],
        "A table with one row for each group: the columns of `by`, then the calculations. The rows are sorted by the groups, NaN after the numbers and a missing one last. Without `by` it has one row.",
    )
    .more(
        "Without names, `mean(age)` gives the column `age_mean`, and `n()` gives `n`:",
        &[
            "labs |> summarize({n(), mean(age)}, by = site)",
            "labs |> summarize({mean(each(base_type = \"double\"))})",
        ],
    ),
    about(
        "deduplicate",
        "keeps the first of the rows that are equal",
        ["deduplicate(labs, by = id)", "labs |> deduplicate(by = id)"],
        "A table with the same columns and the rows that are kept, in their order. Rows are equal where every column, or every one that `by` names, has the same value. Missing values are equal to each other, and so are NaN.",
    )
    .more(
        "The highest value of each patient, by an order first:",
        &["labs |> sort(crp, descending = crp) |> deduplicate(by = id)"],
    ),
    about(
        "pairwise_cor",
        "gives a table of correlations, one row for each pair of columns",
        [
            "pairwise_cor(labs, [age, crp])",
            "labs |> pairwise_cor([age, crp])",
        ],
        "A table with the names of the two columns, `column_x` and `column_y`, their `correlation`, from -1 to 1, and `n_used`, the number of rows that it reads. Where a column has a missing value, the correlation is missing unless `skip_missing` is `true`. A column whose numbers are all equal has no correlation, which is NaN, and a message says so.",
    )
    .more(
        "By the ranks, and without the rows where a value is missing:",
        &[
            "labs |> pairwise_cor([age, crp], coefficient = \"spearman\")",
            "labs |> pairwise_cor([age, crp], skip_missing = true)",
        ],
    ),
    about(
        "join",
        "adds the columns of another table to the rows with the same key",
        [
            "join(labs, sites, by = site)",
            "labs |> join(sites, by = site)",
        ],
        "A table with the columns of `x`, then those of `y`. The keys, the columns of `by`, stand once. With `how = \"left\"` it has every row of `x` in its order, and `missing` where `y` has no match. A key that is missing or NaN matches none.",
    ),
    about(
        "inspect",
        "shows the type and the first values of each part of a value",
        ["inspect(labs)", "labs |> inspect(head = 3)"],
        "The structure of the value, printed as one line for each part.",
    ),
    about(
        crate::call::DISTRIBUTION,
        "counts the values of a column, and draws them as bars",
        [
            "distribution(labs, crp)",
            "labs |> distribution(crp)",
        ],
        "The counts of each column that `columns` names, printed as one chart for each: a column of numbers has a bar for each range, below its mean, standard deviation, median, and quartiles, and one of categories a bar for each value. Above four columns, or without `columns`, each column prints as one line.",
    )
    .more(
        "A column of categories has a bar for each value:",
        &["distribution(labs, site)"],
    ),
    about(
        ChartKind::Bars.function(),
        "draws a bar for each category, its value or its number of rows",
        ["draw_bar(site, data = labs)", "labs |> draw_bar(site)"],
        "A chart, which the prompt shows in VS Code beside the script, and elsewhere in your browser. Without `value`, a bar counts the rows of its category. A row without a category is left out, with a message.",
    )
    .more(
        "The value of each category, which `summarize()` gives first, and horizontal bars, the longest first:",
        &[
            "labs |> summarize({mean_crp: mean(crp)}, by = site) |> draw_bar(site, mean_crp)",
            "labs |> draw_bar(site, horizontal = true, order = \"decreasing\")",
        ],
    ),
    about(
        ChartKind::Boxes.function(),
        "draws the median and the quartiles of a column as boxes",
        [
            "draw_boxplot(crp, data = labs)",
            "labs |> draw_boxplot(crp)",
        ],
        "A chart, which the prompt shows in VS Code beside the script, and elsewhere in your browser. A box holds the values from the lower to the upper quartile, those of `distribution()`, with a line at the median. Its whiskers end at the last value within 1.5 times the height of the box, and a value past them is a point. A row without a value or a category is left out, with a message.",
    )
    .more(
        "Boxes from the highest median to the lowest, and one for each of several columns:",
        &[
            "labs |> draw_boxplot(crp, category = site, order = \"median\")",
            "labs |> draw_boxplot([crp, age])",
        ],
    ),
    about(
        ChartKind::Density.function(),
        "draws the distribution of a column as a smooth curve",
        [
            "draw_density(crp, data = labs)",
            "labs |> draw_density(crp)",
        ],
        "A chart, which the prompt shows in VS Code beside the script, and elsewhere in your browser. The area under a curve between two values is the share of the rows with a value between them. A curve reaches below the lowest value and above the highest one, since it spreads each value to both sides. A group whose values are all equal has no curve, and a row without a value is left out, each with a message.",
    )
    .more(
        "A curve for each value of a column, each in a row of its own, and a curve with more detail:",
        &[
            "labs |> draw_density(crp, group = site, mode = \"ridge\")",
            "labs |> draw_density(crp, adjust = 0.5)",
        ],
    ),
    about(
        ChartKind::Heatmap.function(),
        "draws a number for each pair of two columns as a color",
        ["draw_heatmap(site, visit, crp, data = labs)", "labs |> draw_heatmap(site, visit, crp)"],
        "A chart, which the prompt shows in VS Code beside the script, and elsewhere in your browser. The values of `x` name its columns and those of `y` its rows. Each pair has one row of the table, and a pair without a row or without a number is an empty cell.",
    )
    .more(
        "The correlations of columns, each on both sides of an empty diagonal:",
        &[
            "labs |> pairwise_cor([age, crp], skip_missing = true) |> draw_heatmap(column_x, column_y, correlation, symmetric = true)",
        ],
    ),
    about(
        ChartKind::Histogram.function(),
        "draws the counts of the values of a column as bars",
        [
            "draw_histogram(crp, data = labs)",
            "labs |> draw_histogram(crp)",
        ],
        "A chart, which the prompt shows in VS Code beside the script, and elsewhere in your browser. A bar holds the values from its lower edge up to its upper one, which the next bar holds. A row without a value is left out, with a message.",
    )
    .more(
        "Bars for each value of a column, more of them, and bars of dates by the calendar:",
        &[
            "labs |> draw_histogram(crp, group = site, bins = 40)",
            "labs |> draw_histogram(visit)",
        ],
    ),
    about(
        ChartKind::Lines.function(),
        "draws a line through the values of a column",
        ["draw_line(visit, crp, group = site, data = labs)", "labs |> draw_line(visit, crp, group = site)"],
        "A chart, which the prompt shows in VS Code beside the script, and elsewhere in your browser. A line joins its rows from the lowest `x` to the highest. A row without a value of `y` leaves a gap in the line, and a row without an `x` or a group is left out, each with a message. A line has one row for each `x`, so rows of several patients or sites need `group`, or a summary first. When the clocks go back in autumn, a time such as 01:30 comes twice on that night, and the line has a point for each.",
    )
    .more(
        "One line of the means that `summarize()` gives first:",
        &[
            "labs |> summarize({crp: mean(crp)}, by = visit) |> draw_line(visit, crp)",
        ],
    ),
    about(
        ChartKind::Scatter.function(),
        "draws a point for each row, at the values of two columns",
        [
            "draw_scatter(age, crp, data = labs)",
            "labs |> draw_scatter(age, crp)",
        ],
        "A chart, which the prompt shows in VS Code beside the script, and elsewhere in your browser. A row without a value in one of its columns is left out, with a message. A curve of an event needs `x` values at which both outcomes occur. Without them, take rows of a wider range of `x`, or leave out `fit`.",
    )
    .more(
        "A color for each value of a column, and for each a fitted line with its 95% confidence band:",
        &["labs |> draw_scatter(age, crp, group = site, fit = \"glm\")"],
    ),
    about(
        ChartKind::Survival.function(),
        "draws the part of the rows that an event has not reached, by time",
        [
            "draw_survival(months, died, data = trial)",
            "trial |> draw_survival(months, died)",
        ],
        "A chart, which the prompt shows in VS Code beside the script, and elsewhere in your browser. The curve is the Kaplan–Meier estimate, with its 95% confidence interval by the variance of Greenwood, on the scale of the logarithm. A row without a time or an event is left out, with a message.",
    )
    .more(
        "A curve for each arm of a trial, and the patients at risk under them:",
        &["trial |> draw_survival(months, died, group = arm, risk_table = true)"],
    ),
    about(
        ChartKind::Violins.function(),
        "draws the distribution of a column as violins",
        ["draw_violin(crp, data = labs)", "labs |> draw_violin(crp)"],
        "A chart, which the prompt shows in VS Code beside the script, and elsewhere in your browser. A violin runs from the lowest value to the highest, and is wide where many values lie. Its width shows the shape of one distribution alone, since every violin is as wide at its widest. Values that are all equal give a line. A row without a value or a category is left out, with a message.",
    )
    .more(
        "A violin for each value of a column, with the box of its quartiles:",
        &["labs |> draw_violin(crp, category = site, show_box = true)"],
    ),
    about(
        "type_of",
        "gives the type of a value in one line",
        ["type_of(labs)", "labs |> type_of()"],
        "The type of the value, such as `table` or `double`.",
    ),
    about(
        FORMAT_SHELL,
        "writes a call of `program()` as one line for a terminal",
        [
            "format_shell(program(\"ls\", [\"-l\"], stdout = output_file(\"files.txt\")))",
            "format_shell(program(\"ls\") |> program(\"sort\", stdout = output_file(\"a.txt\")))",
        ],
        "The line, a string, for sh, bash, and zsh. No program starts. In place of a name, such as `threads`, the line holds the value of the name, and in place of a file its whole path. The line leaves out the variables of `pass_env`, which your terminal gives to the programs by itself, and the file of `result`, which the program names in its own arguments.",
    ),
    about(
        CALCS,
        "keeps named calculations for later, without computing them",
        [
            "summaries = calcs({n: n(), mean_crp: mean(crp)})",
            "more = calcs({@summaries, oldest: max(age)})",
        ],
        "The calculations. `@summaries` reads them in `summarize()` and `set()`, over the columns of the table there. `@cutoff` in a calculation is the value that `cutoff` holds when the calculations are kept.",
    )
    .more(
        "The name gives all of them, alone or beside others in the same braces, in the order in which they are written:",
        &[
            "labs |> summarize(@summaries, by = site)",
            "labs |> summarize({@summaries, oldest: max(age)}, by = site)",
        ],
    ),
    about(
        RULE,
        "keeps a condition for later, without testing it",
        [
            "adult = rule(age >= 18)",
            "adult = rule(age >= 18)\nlabs |>\n  filter(@adult)",
        ],
        "The rule. `@adult` reads it in a condition, over the columns of the table there. `@cutoff` in the condition is the value that `cutoff` holds when the rule is made.",
    ),
    about(
        REMOVE,
        "takes names out of the session and frees the memory of their values",
        ["remove(labs)", "remove(sites, high)"],
        "Nothing. Where one of the names holds no value, none is removed. A tab that shows a table keeps its copy until it is closed.",
    ),
];

/// The functions that a step of a workflow calls, whose calls stand in the body of one alone.
/// Each example declares a workflow.
const STEP_HELP: [About; 3] = [
    about(
        "program",
        "starts a program of the command line, as a step of a workflow",
        [
            "workflow sorted(text: File) -> File {\n  program(\"sort\", [text], stdout = output_file(\"sorted.txt\"))\n}",
            "workflow top(text: File, n: integer = 5) -> File {\n  program(\"sort\", [text]) |>\n    program(\"head\", [\"-n\", n], stdout = output_file(\"top.txt\"))\n}",
        ],
        "The file or the directory of `stdout` or `result`, one of which the last program names. A later step reads it by the name of this step. The program runs in the step's own folder, without a system shell, so `*`, `>`, and `$HOME` reach it as they are.",
    )
    .more(
        "A step of a workflow is one call, of a program or of a function of tables. Two calls are two steps, and the second reads the first by its name:",
        &["workflow sites(visits: File) -> File {\n  labs = read_table(visits)\n  high = filter(labs, crp > 100)\n  counts = summarize(high, {n: n()}, by = site)\n  write_table(counts, output_file(\"counts.csv\"))\n}"],
    ),
    about(
        OUTPUT_FILE,
        "names a file that a program of a workflow writes",
        [
            "workflow sorted(text: File) -> File {\n  program(\"sort\", [text], stdout = output_file(\"sorted.txt\"))\n}",
            "workflow aligned(reads: File) -> File {\n  program(\n    \"samtools\",\n    [\"sort\", \"-o\", \"a.bam\", reads],\n    result = output_file(\"a.bam\"),\n  )\n}",
        ],
        "The file, once the program has written it. The step fails where the file is not there.",
    ),
    about(
        OUTPUT_DIRECTORY,
        "names a directory that a program of a workflow writes",
        [
            "workflow unpacked(zip: File) -> Directory {\n  program(\"unzip\", [zip, \"-d\", \"a\"], result = output_directory(\"a\"))\n}",
            "workflow counts(reads: File) -> Directory {\n  program(\n    \"salmon\",\n    [\"quant\", \"-r\", reads, \"-o\", \"counts\"],\n    result = output_directory(\"counts\", must_contain = \"quant.sf\"),\n  )\n}",
        ],
        "The directory, once the program has written it. The step fails where the directory, or a path of `must_contain`, is not there.",
    ),
];

/// The arguments of `function`, one of [`STEP_HELP`], in the order of its declaration in the
/// core, which reads them without a type.
fn step_arguments(function: &str) -> Vec<ArgumentHelp> {
    let given = |name: &str, meaning: &str, takes: &str| ArgumentHelp {
        name: name.into(),
        meaning: sentence(meaning),
        takes: takes.into(),
        default: None,
        is_required: name == "name",
        is_by_name_alone: !matches!(name, "name" | "args"),
        is_repeated: false,
    };
    match function {
        OUTPUT_FILE => vec![
            given(
                "name",
                "the name that the program gives the file, without a folder",
                "`string`",
            ),
            given(
                "format",
                "the format of the file, such as `\"bam\"`. Without it, that of the file's name",
                "`string`",
            ),
            given(
                "secondary_files",
                "the files that the program writes beside it, each by its ending, such as `\".bai\"`. Without it, none belongs to the file",
                STRINGS,
            ),
        ],
        OUTPUT_DIRECTORY => vec![
            given(
                "name",
                "the name that the program gives the directory, without a folder",
                "`string`",
            ),
            given(
                "must_contain",
                "the paths in the directory that the program must have written. Without it, the directory alone must be there",
                STRINGS,
            ),
        ],
        _ => vec![
            given(
                "name",
                "the name of the program, without a folder; `PATH` tells where it is",
                "`string`",
            ),
            given(
                "args",
                "the arguments of the program, each an item of its own: `[\"-n\", 5]`, where a terminal takes `-n 5`. An item is a string, a number, a file, a directory, or a list of files, by its value or by the name of a parameter or of an earlier step. Without it, the program gets none",
                "list of values",
            ),
            given(
                "result",
                "what the program writes itself, under the name that `args` gives it. Several stand in braces, each with a name: `{bam: output_file(\"a.bam\")}`. Without it, `stdout` names the file",
                "`output_file()` or `output_directory()`",
            ),
            given(
                "stdout",
                "the file in which r8 keeps what the program prints. Without it, `result` names what the program writes",
                "`output_file()`",
            ),
            given(
                "stdin",
                "what the program reads as its standard input. `|>` can give it. Without it, the program reads nothing",
                "file or call of `program()`",
            ),
            given(
                "env",
                "the environment variables to set for the program: `{OMP_NUM_THREADS: 4}`. A run saves each value, so a name whose last word is `TOKEN`, `SECRET`, `PASSWORD`, or `API_KEY`, and the value of a sensitive field, are refused. Without it, none is set",
                "string or number for each name",
            ),
            given(
                "pass_env",
                "the variables of your own environment that the program gets, such as `HF_TOKEN`; a run saves their names alone. Without it, the program gets the usual ones alone, such as `PATH`, `HOME`, and that of your language",
                STRINGS,
            ),
        ],
    }
}

/// The help of `function`, one of the shell or of a step of a workflow.
fn about_of(function: &str) -> Option<&'static About> {
    HELP.iter().chain(&STEP_HELP).find(|a| a.name == function)
}

/// The purpose of `function`, after its name: "keeps the rows where a condition is
/// true".
pub(crate) fn purpose(function: &str) -> &'static str {
    about_of(function).map_or("", |a| a.does)
}

/// The first example of the help of `function`, without the name that it binds.
pub(crate) fn first_example(function: &str) -> Option<&'static str> {
    let about = HELP.iter().find(|a| a.name == function)?;
    let example = about.examples[0];
    Some(example.strip_prefix("labs = ").unwrap_or(example))
}

/// The first example of `function`, which takes a table, as a pipeline writes it;
/// `None` for a function that takes no table.
pub(crate) fn example(function: &str) -> Option<String> {
    if function == REMOVE {
        return Some("remove(labs)".to_string());
    }
    let about = HELP.iter().find(|a| a.name == function)?;
    if function == MAP {
        return Some(about.examples[0].to_string());
    }
    if let Some((call, table)) = about.examples[0].split_once(", data = ") {
        return Some(format!("{} |> {call})", table.trim_end_matches(')')));
    }
    let arguments = about.examples[0].strip_prefix(&format!("{function}(labs"))?;
    let arguments = arguments.strip_prefix(", ").unwrap_or(arguments);
    Some(format!("labs |> {function}({arguments}"))
}

/// The pages that lead to each other, each pair once: at most four for a function.
const SEE_ALSO: &[(&str, &str)] = &[
    ("read", "read_table"),
    (FILE, DIRECTORY),
    ("program", OUTPUT_FILE),
    ("program", OUTPUT_DIRECTORY),
    ("program", FORMAT_SHELL),
    (OUTPUT_FILE, OUTPUT_DIRECTORY),
    ("read", "write"),
    ("read_table", "write_table"),
    ("write", "write_table"),
    ("filter", RULE),
    ("summarize", CALCS),
    ("set", CALCS),
    ("filter", "map"),
    ("filter", "select"),
    ("filter", "sort"),
    ("select", "drop"),
    ("select", "rename"),
    ("set", "rename"),
    ("set_levels", "rename_levels"),
    ("set_levels", "set"),
    ("set", "summarize"),
    ("summarize", "distribution"),
    ("summarize", "draw_bar"),
    ("inspect", "type_of"),
    ("inspect", "distribution"),
    ("deduplicate", "n_distinct"),
    ("cor", "pairwise_cor"),
    ("cor", "draw_scatter"),
    ("pairwise_cor", "draw_heatmap"),
    ("draw_histogram", "distribution"),
    ("draw_histogram", "draw_boxplot"),
    ("draw_histogram", "draw_density"),
    ("draw_density", "draw_violin"),
    ("draw_boxplot", "draw_violin"),
    ("draw_line", "draw_scatter"),
    ("draw_line", "draw_survival"),
    ("draw_boxplot", "quantile"),
    ("quantile", "median"),
    ("median", "mean"),
    ("mean", "sum"),
    ("mean", "sd"),
    ("sd", "variance"),
    ("min", "max"),
    ("min", "pmin"),
    ("max", "pmax"),
    ("pmin", "pmax"),
    ("first", "last"),
    ("n", "count"),
    ("n", "n_missing"),
    ("n_missing", "is_missing"),
    ("n_missing", "n_nonmissing"),
    ("n_nonmissing", "count"),
    ("omit_missing", "require_nonmissing"),
    ("omit_missing", "n_nonmissing"),
    ("omit_missing", "filter"),
    ("nan_to_missing", "omit_missing"),
    ("require_nonmissing", "is_missing"),
    ("is_missing", "??"),
    ("round", "floor"),
    ("round", "ceiling"),
    ("round", "trunc"),
    ("round", "as_integer"),
    ("floor", "ceiling"),
    ("floor", "floor_div"),
    ("abs", "sign"),
    ("log", "exp"),
    ("contains", "starts_with"),
    ("contains", "matches"),
    ("starts_with", "ends_with"),
    ("matches", "replace_matches"),
    ("matches", "extract_match"),
    ("extract_match", "extract_part"),
    ("replace", "replace_matches"),
    ("to_lowercase", "to_uppercase"),
    ("parse_double", "parse_date"),
    ("parse_double", "parse_logical"),
    ("parse_date", "parse_instant"),
    ("parse_instant", "parse_civil_datetime"),
    ("parse_instant", "with_time_zone"),
    ("with_time_zone", "date"),
    ("with_time_zone", "hour"),
    ("parse_date", "date"),
    ("date", "hour"),
    ("date", "year"),
    ("year", "month"),
    ("month", "day"),
    ("day", "weekday"),
    ("weekday", "weekday_name"),
    ("month", "month_name"),
    ("minutes_between", "hours_between"),
    ("hours_between", "days_between"),
    ("days_between", "years_between"),
    ("parse_double", "as_double"),
    ("as_integer", "as_double"),
    ("is_finite", "is_nan"),
    ("is_nan", "nan_to_missing"),
    ("??", "nan_to_missing"),
    ("integer", "double"),
    ("categorical", "ordinal"),
    ("categorical", "set_levels"),
    ("BTreeMap", "IndexMap"),
    ("optional", "missing"),
    ("missing", "is_missing"),
    ("missing", "??"),
    ("/", "floor_div"),
    ("/", "%"),
    ("%", "floor_div"),
    ("==", "!="),
    ("==", "in"),
    ("&&", "||"),
    ("!", "!="),
];

/// The functions that [`SEE_ALSO`] pairs with `function`, each with what it does.
fn see_also(function: &str) -> Vec<(&'static str, String)> {
    let other = |&(a, b): &(&'static str, &'static str)| match function {
        f if f == a => Some(b),
        f if f == b => Some(a),
        _ => None,
    };
    let about = |name| match about_of(name) {
        Some(about) => Some((name, about.does.to_string())),
        None => words::help_of(name)
            .or_else(|| topics::help_of(name))
            .map(|h| (name, h.about)),
    };
    SEE_ALSO
        .iter()
        .filter_map(other)
        .filter_map(about)
        .collect()
}

impl Session {
    /// The help of the function `topic`, one of a calculation such as `mean` too, or that
    /// of the prompt where `topic` is empty, how a statement is written for `syntax`, what a
    /// script holds for `script`, or what differs from dplyr and polars for `differences`, laid out for a terminal; the error is the
    /// sentence of a topic without help and its suggestion.
    pub fn help(&self, topic: &str) -> Result<HelpText, String> {
        let topic = name_of(topic);
        if topic.is_empty() {
            return Ok(overview().named("", "the functions of r8"));
        }
        if topic.eq_ignore_ascii_case(syntax::TOPIC) {
            let mut forms = forms("How to write a statement of r8:", &syntax::FORMS);
            forms.blank();
            forms.paragraph(vec![space(2)], syntax::SCRIPT_MEANS);
            forms.code(vec![space(4)], &syntax::SCRIPT);
            forms.blank();
            forms.paragraph(vec![space(2)], syntax::PARTS_AFTER);
            return Ok(forms.named(syntax::TOPIC, syntax::PURPOSE));
        }
        if syntax::is_parts(topic) {
            let parts = forms("What a script holds beside its statements:", &syntax::PARTS);
            return Ok(parts.named(syntax::PARTS_TOPIC, syntax::PARTS_PURPOSE));
        }
        if topic.eq_ignore_ascii_case(syntax::DIFFERENCES_TOPIC) {
            let heading = "What dplyr and polars write, and what r8 has in its place:";
            let differences = forms(heading, &syntax::DIFFERENCES);
            return Ok(differences.named(syntax::DIFFERENCES_TOPIC, syntax::DIFFERENCES_PURPOSE));
        }
        if let Some(help) = self.function_help(topic) {
            return Ok(help.text().named(help.function, &help.about));
        }
        if let Some(help) = self.workflow_help(topic) {
            return Ok(help);
        }
        let near = match habit(topic) {
            Some(Habit::Function { name, .. }) => vec![name],
            Some(Habit::Groups) => vec!["summarize", "set"],
            _ => {
                let steps = STEP_HELP.iter().map(|a| a.name);
                let all = || {
                    (FUNCTIONS.into_iter())
                        .chain(steps.clone())
                        .chain(words::words().map(|w| w.name))
                        .chain(topics::names())
                };
                nearest(topic, all()).map_or_else(|| sharing_word(topic, FUNCTIONS), |f| vec![f])
            }
        };
        let near: Vec<_> = near.iter().map(|f| format!("`:help {f}`")).collect();
        let suggestion = match &near[..] {
            [] => "write `:help` for the functions that have one".to_string(),
            near => format!("write {}", series(near, "or")),
        };
        let topic = SYNTAX.name(topic);
        Err(format!(
            "r8 has no help for {topic}.\n  Suggestion: {suggestion}"
        ))
    }

    /// `typed -> topics`: the functions with a help that `typed` completes to, `syntax`, `script`,
    /// and `differences`, each with what it does. The functions of a calculation, the types, and the
    /// operators, which are many, wait for the first letter.
    pub fn help_topics(&self, typed: &str) -> Vec<(&'static str, String)> {
        let words = words::words().filter(|_| !typed.is_empty());
        let words = words.map(|w| (w.name, w.gives.replace('`', "")));
        let others = topics::helps().filter(|_| !typed.is_empty());
        let words = words.chain(others.map(|h| (h.function, h.about.replace('`', ""))));
        let steps = STEP_HELP.iter().map(|a| a.name);
        let topics = (FUNCTIONS.into_iter().chain(steps)).map(|f| (f, purpose(f).to_string()));
        let forms = [
            (syntax::TOPIC, syntax::PURPOSE),
            (syntax::PARTS_TOPIC, syntax::PARTS_PURPOSE),
            (syntax::DIFFERENCES_TOPIC, syntax::DIFFERENCES_PURPOSE),
        ];
        let forms = forms.map(|(topic, purpose)| (topic, purpose.to_string()));
        let mut found: Vec<_> = (topics.chain(forms).chain(words))
            .filter_map(|topic| Some((fit(topic.0, typed)?, topic)))
            .collect();
        found.sort_by_key(|(fit, _)| *fit);
        found.into_iter().map(|(_, topic)| topic).collect()
    }

    /// The help of the parameter `p` of `function`, one of the shell or a workflow of the
    /// session. The type of a workflow's parameter states what it takes.
    pub(crate) fn argument_help(&self, function: &str, p: &ParamDef) -> ArgumentHelp {
        let ParamDef::Full(d) = p else {
            return argument_help(function, p, false);
        };
        let (Some(_), Some(ty)) = (self.workflow(function), &d.ty) else {
            return argument_help(function, p, false);
        };
        ArgumentHelp {
            name: d.name.clone(),
            meaning: d.description.to_string(),
            takes: type_of(ty),
            default: default_text(d),
            is_required: is_required(p),
            is_by_name_alone: false,
            is_repeated: false,
        }
    }

    /// The help of the workflow `name` of the session: its call, and what each argument takes.
    fn workflow_help(&self, name: &str) -> Option<HelpText> {
        let w = self.workflow(name)?;
        let params = w.held.def().params.iter();
        let arguments: Vec<_> = params.map(|p| self.argument_help(name, p)).collect();
        let plain = |text: &str| (HelpPart::Plain, text.to_string());
        let mut help = HelpText::default();
        let mut usage = vec![(HelpPart::Function, name.to_string()), plain("(")];
        for (i, a) in arguments.iter().enumerate() {
            usage.push(plain(if i > 0 { ", " } else { "" }));
            usage.push((HelpPart::Argument, a.name.clone()));
            usage.extend(a.default.iter().map(|d| plain(&[" = ", d].concat())));
        }
        usage.push(plain(")"));
        help.line(usage);
        if !arguments.is_empty() {
            help.blank();
        }
        help.arguments(&blocks_of(&arguments, BY_POSITION_OR_NAME));
        Some(help.named(name, WORKFLOW))
    }

    /// The parameters of `function` that the shell reads; `None` for no function of it.
    pub(crate) fn arguments_read<'a>(
        &'a self,
        function: &'a str,
    ) -> Option<impl Iterator<Item = &'a ParamDef>> {
        let (params, ..) = self.declaration(function)?;
        Some(params.iter().filter(move |p| is_read(function, p)))
    }

    /// The help of each function of the shell, in the order of `:help`, then of each function
    /// of a workflow's step, and of each function of a calculation.
    pub fn function_helps(&self) -> impl Iterator<Item = FunctionHelp> {
        let names = HELP.iter().chain(&STEP_HELP).map(|a| a.name);
        let names = names.chain(words::words().map(|w| w.name));
        names.filter_map(|name| self.function_help(name))
    }

    /// The help of each type, operator, and word that is no function.
    pub fn topic_helps(&self) -> impl Iterator<Item = FunctionHelp> {
        topics::helps().filter_map(|h| self.function_help(h.function))
    }

    /// [`Session::function_help()`] of a function alone; `None` for a type, an operator, and a
    /// word.
    pub(crate) fn help_of_function(&self, name: &str) -> Option<FunctionHelp> {
        self.function_help(name).filter(|h| h.form.is_none())
    }

    /// `value -> title`: the title of the function or the type that `v`, a name alone, names;
    /// `None` for the name of a value and for one that names nothing.
    pub(crate) fn help_title(&self, v: &rtemis_r8_lang::Value) -> Option<HelpTitle> {
        let ValueKind::Expression(e) = v.kind() else {
            return None;
        };
        let ParsedExprKind::Path(names) = e.kind() else {
            return None;
        };
        let [(name, _)] = &**names else { return None };
        let of = self
            .get(name)
            .is_none()
            .then(|| self.function_help(name))?
            .filter(|h| h.form.is_none() || is_type(h.function))?;
        let help = of.text().named(of.function, &of.about);
        Some(HelpTitle { help })
    }

    /// `function -> help`: what a function of the shell or of a calculation does and gives,
    /// its examples, and its arguments, for a program that lays them out, and the same of a type,
    /// an operator, or a word, such as `double`, `%`, or `if`; `None` for another name.
    pub fn function_help(&self, function: &str) -> Option<FunctionHelp> {
        let Some(about) = about_of(function) else {
            let help = words::help_of(function).or_else(|| topics::help_of(function))?;
            let see_also = see_also(help.function);
            return Some(FunctionHelp { see_also, ..help });
        };
        let of = |group, arguments| FunctionHelp {
            function: about.name,
            form: None,
            group,
            about: about.does.into(),
            examples: &about.examples,
            more: about.more,
            returns: about.returns.into(),
            result: result_of(about.name),
            given: BY_POSITION_OR_NAME,
            arguments,
            see_also: see_also(function),
        };
        if is_of_program(function) {
            return Some(of(OF_WORKFLOWS, step_arguments(function)));
        }
        let (params, positional, _) = self.declaration(function)?;
        let first = positional.unwrap_or(params.len());
        let read = params
            .iter()
            .enumerate()
            .filter(|(_, p)| is_read(function, p));
        let mut arguments: Vec<_> = read
            .map(|(i, p)| argument_help(function, p, i >= first || p.name() == DATA))
            .collect();
        arguments.sort_by_key(|a| (a.name == "verbosity", a.is_by_name_alone));
        Some(of("Functions", arguments))
    }
}

/// The help of a function of the shell or of a calculation, in its parts. A text holds code between
/// backticks ([`code_parts()`]).
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct FunctionHelp {
    /// The name of the function.
    pub function: &'static str,
    /// How a type, an operator, or a word is written, `x > y`; `None` for a function, whose call
    /// its name begins.
    pub form: Option<&'static str>,
    /// The functions that it is listed with: "Functions of many rows".
    pub group: &'static str,
    /// What the function does, after its name: "keeps the rows where a condition is
    /// true".
    pub about: String,
    /// Calls of the function, each a statement.
    pub examples: &'static [&'static str],
    /// Another form of the call: a sentence on it, and its calls.
    pub more: Option<(&'static str, &'static [&'static str])>,
    /// What the function gives, in sentences.
    pub returns: String,
    /// The type of what the function gives, as [`ArgumentHelp::takes`] writes one; `None` for a
    /// function that gives nothing.
    pub result: Option<&'static str>,
    /// How a call gives the arguments that take a position, "by position or by name"; empty for a
    /// topic, which has none.
    pub given: &'static str,
    /// The arguments: the required ones, the optional ones that take a position, and those by
    /// name alone, `verbosity` last ([`FunctionHelp::blocks()`]).
    pub arguments: Vec<ArgumentHelp>,
    /// The functions whose pages it leads to, each with what it does.
    pub see_also: Vec<(&'static str, String)>,
}

/// How a call gives an argument that takes a position.
pub(crate) const BY_POSITION_OR_NAME: &str = "by position or by name";

/// The arguments of a function that a call gives in one way.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct ArgumentBlock<'a> {
    /// "Required arguments", "Optional arguments", or "Keyword arguments", of which the first two
    /// take a position, and the last are given by name alone; or "Limits", those of a type.
    pub heading: &'static str,
    /// How a call gives them, after the heading and a colon; empty where the heading says it.
    pub given: &'static str,
    /// The arguments, in the order of the usage.
    pub arguments: Vec<&'a ArgumentHelp>,
}

impl ArgumentBlock<'_> {
    /// How a call gives the arguments, after the heading: ": by position or by name".
    pub(crate) fn rest(&self) -> String {
        match self.given {
            "" => String::new(),
            given => format!(": {given}"),
        }
    }
}

/// `arguments` in their blocks, without the empty ones; `given` is that of [`FunctionHelp`].
fn blocks_of<'a>(arguments: &'a [ArgumentHelp], given: &'static str) -> Vec<ArgumentBlock<'a>> {
    let block = |heading, given, is_of: fn(&ArgumentHelp) -> bool| ArgumentBlock {
        heading,
        given,
        arguments: arguments.iter().filter(|a| is_of(a)).collect(),
    };
    let blocks = [
        block("Required arguments", given, ArgumentHelp::is_under_required),
        block("Optional arguments", given, |a| {
            !a.is_by_name_alone && !a.is_required
        }),
        block("Keyword arguments", "", |a| a.is_by_name_alone),
    ];
    let blocks = blocks.into_iter();
    blocks.filter(|b| !b.arguments.is_empty()).collect()
}

/// The help of an argument, in its parts, whose texts hold code between backticks.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct ArgumentHelp {
    /// The name of the argument.
    pub name: String,
    /// What the argument means, and what happens without it, in sentences: "The table to match
    /// with."
    pub meaning: String,
    /// What the argument takes: its type as r8 writes one, between backticks,
    /// "`integer(min = 1)`", or a phrase where no type states it, "column or list of columns".
    pub takes: String,
    /// The value that stands for the argument where a call leaves it out, as r8 writes it.
    pub default: Option<String>,
    /// Whether each call gives the argument.
    pub is_required: bool,
    /// Whether a call gives the argument by its name alone.
    pub is_by_name_alone: bool,
    /// Whether a call can give further values for the argument, one after another.
    pub is_repeated: bool,
}

impl ArgumentHelp {
    /// The help in one line: "`integer(min = 1)`, optional. The most threads that the work
    /// takes."
    pub fn line(&self) -> String {
        let state = match &self.default {
            Some(value) => format!("default `{value}`"),
            None if self.is_required => "required".to_string(),
            None => OPTIONAL.to_string(),
        };
        let first = [&*self.takes, &*state];
        let first: Vec<_> = first.into_iter().filter(|t| !t.is_empty()).collect();
        let line = format!("{}. {}", first.join(", "), self.meaning);
        line.trim_end().to_string()
    }

    /// Whether the heading "Required arguments" stands over the argument and says that it is
    /// required.
    pub(crate) fn is_under_required(&self) -> bool {
        self.is_required && !self.is_by_name_alone
    }

    /// What stands beside the type: the default, or `optional`; `required` only where the heading
    /// over the argument does not say it.
    fn state(&self) -> HelpLine {
        match &self.default {
            Some(value) => [vec![(HelpPart::Muted, "default ".into())], code(value)].concat(),
            None if self.is_under_required() => Vec::new(),
            None if self.is_required => vec![(HelpPart::Muted, "required".into())],
            None => vec![(HelpPart::Muted, OPTIONAL.into())],
        }
    }
}

impl FunctionHelp {
    /// The arguments under the headings that say whether a call gives them and how.
    /// Those of a type are its limits.
    pub fn blocks(&self) -> Vec<ArgumentBlock<'_>> {
        if self.form.is_some() && !self.arguments.is_empty() {
            return vec![ArgumentBlock {
                heading: "Limits",
                given: "by name",
                arguments: self.arguments.iter().collect(),
            }];
        }
        blocks_of(&self.arguments, self.given)
    }

    /// The call with every argument in the order of [`FunctionHelp::arguments`], as the
    /// parameters state it, and the type that it gives: `sort(x, by) -> table`. A required
    /// argument has its name alone, every other its default after `=`, or the muted word
    /// `optional` where it has none. The parts of each argument stand together, for a host that
    /// wraps the line. `shown` names the arguments of a short form, which ends in `...`.
    pub fn usage(&self, shown: Option<&[&str]>) -> Vec<Vec<(HelpPart, String)>> {
        let mut first = match self.form {
            Some(form) => code(form),
            None => vec![(HelpPart::Function, self.function.into())],
        };
        first.extend(self.is_called().then(|| plain("(")));
        let mut out = vec![first];
        let is_shown = |a: &&ArgumentHelp| shown.is_none_or(|s| s.contains(&&*a.name));
        out.extend(self.arguments.iter().filter(is_shown).map(usage_of));
        out.extend(shown.map(|_| vec![plain("...")]));
        let last = out.len() - 1;
        for argument in &mut out[1..].iter_mut().take(last.saturating_sub(1)) {
            argument.push(plain(", "));
        }
        out[last].extend(self.usage_end());
        out
    }

    /// Whether the usage has brackets: that of a function, and of a type with limits.
    fn is_called(&self) -> bool {
        self.form.is_none() || !self.arguments.is_empty()
    }

    /// The heading of [`FunctionHelp::returns`]: "Returns", or "Values" for a type.
    pub fn returns_heading(&self) -> &'static str {
        match self.group {
            topics::TYPES => "Values",
            _ => "Returns",
        }
    }

    /// The end of the usage: the closing bracket, and the type that the call gives.
    pub(crate) fn usage_end(&self) -> Vec<(HelpPart, String)> {
        let mut out: Vec<_> = self.is_called().then(|| plain(")")).into_iter().collect();
        if let Some(result) = self.result {
            out.push(plain(" -> "));
            out.extend(takes_parts(result));
        }
        out
    }

    /// The help as the prompt prints it: the function, its usage, its examples, what it
    /// gives, and its arguments ([`HelpText::arguments()`]).
    fn text(&self) -> HelpText {
        let mut out = HelpText::default();
        out.line(vec![
            name_part(self.function),
            (HelpPart::Plain, format!("  {}", self.about)),
        ]);
        let heading = |text: &str| {
            let rest = HEADING.saturating_sub(text.len());
            vec![(HelpPart::Strong, text.into()), space(rest)]
        };
        out.blank();
        out.usage(heading("Usage"), self.usage(None));
        out.blank();
        if !self.examples.is_empty() {
            out.code(heading("Examples"), self.examples);
        }
        if let Some((does, calls)) = self.more {
            out.blank();
            out.paragraph(vec![space(HEADING)], does);
            out.code(vec![space(HEADING)], calls);
        }
        if !self.examples.is_empty() || self.more.is_some() {
            out.blank();
        }
        out.paragraph(heading(self.returns_heading()), &self.returns);
        if !self.arguments.is_empty() {
            out.blank();
            out.arguments(&self.blocks());
        }
        out.see_also(heading("See also"), &self.see_also);
        out
    }
}

/// An argument in a usage: `x`, `head = 8`, or `by = optional`.
pub(crate) fn usage_of(a: &ArgumentHelp) -> Vec<(HelpPart, String)> {
    let mut parts = vec![(HelpPart::Argument, a.name.clone())];
    match &a.default {
        Some(value) => parts.extend([vec![plain(" = ")], code(value)].concat()),
        None if a.is_repeated => parts.push(plain(", ...")),
        None if a.is_required => {}
        None => parts.extend([plain(" = "), (HelpPart::Muted, OPTIONAL.into())]),
    }
    parts
}

/// The lines of a terminal that the help of a function keeps within.
const SCREEN: usize = 44;

/// What a part of a help is, by which a host draws it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum HelpPart {
    /// Text.
    Plain,
    /// A heading, or a command or a key of the prompt.
    Strong,
    /// Secondary text, such as what an argument takes.
    Muted,
    /// The name of the function that the help explains, or of one in the list.
    Function,
    /// The name of an argument.
    Argument,
    /// Code: a value, or a part of an example.
    Code(Highlight),
}

/// What the name of a function or a type alone on a line gives: the first line of its help,
/// which leads to the whole of it.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct HelpTitle {
    /// The whole help of the function.
    pub help: HelpText,
}

impl HelpTitle {
    /// The name of the function and what it does, for a host in which the name opens the help.
    pub fn line(&self) -> HelpText {
        HelpText {
            lines: self.help.lines[..1].to_vec(),
            ..self.help.clone()
        }
    }

    /// [`HelpTitle::line()`], and the command that prints the whole help.
    pub fn text(&self) -> HelpText {
        let mut out = self.line();
        let topic = &self.help.topic;
        let held = if is_type(topic) {
            "limits"
        } else {
            "arguments"
        };
        let command = format!("`:help {topic}` shows its {held} and examples");
        out.line(vec![(HelpPart::Muted, command)]);
        out
    }
}

/// A help laid out for a terminal; its [`Display`](std::fmt::Display) is its plain text.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct HelpText {
    /// What it explains, such as `filter`; empty for the overview.
    pub topic: String,
    /// The topic and what it does, in one line.
    pub title: String,
    /// The lines, each in its parts.
    pub lines: Vec<HelpLine>,
}

/// The parts of a line, in order.
type HelpLine = Vec<(HelpPart, String)>;

impl std::fmt::Display for HelpText {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for (i, line) in self.lines.iter().enumerate() {
            let line: String = line.iter().map(|(_, text)| &**text).collect();
            write!(f, "{}{}", if i > 0 { "\n" } else { "" }, line.trim_end())?;
        }
        Ok(())
    }
}

/// `text -> parts`: the parts of `text`, each with whether it is code, which stands
/// between backticks.
pub fn code_parts(text: &str) -> impl Iterator<Item = (bool, &str)> {
    let parts = text.split('`').enumerate();
    parts
        .map(|(i, part)| (i % 2 == 1, part))
        .filter(|(_, part)| !part.is_empty())
}

/// `text -> sentence`: `text`, which goes on after a name, as a sentence of its own.
pub(crate) fn sentence(text: &str) -> String {
    let mut rest = text.chars();
    let first = rest.next().map(|c| c.to_ascii_uppercase());
    let mut out: String = first.into_iter().chain(rest).collect();
    if !out.is_empty() && !out.ends_with('.') {
        out.push('.');
    }
    out
}

/// Whether the page of `name` is that of a type.
fn is_type(name: &str) -> bool {
    topics::part_of(name) == Highlight::Type
}

/// The name of a page in its color.
fn name_part(name: &str) -> (HelpPart, String) {
    let part = match topics::part_of(name) {
        Highlight::Type => HelpPart::Code(Highlight::Type),
        _ => HelpPart::Function,
    };
    (part, name.to_string())
}

fn plain(text: &str) -> (HelpPart, String) {
    (HelpPart::Plain, text.to_string())
}

fn space(count: usize) -> (HelpPart, String) {
    (HelpPart::Plain, " ".repeat(count))
}

/// The parts of `text`, which states what an argument takes or what a function gives: a type in
/// the colors of code, and the words of a phrase muted.
fn takes_parts(text: &str) -> HelpLine {
    let parts = code_parts(text).flat_map(|(is_code, part)| match is_code {
        true => code(part),
        false => vec![(HelpPart::Muted, part.to_string())],
    });
    parts.collect()
}

/// [`takes_parts()`] in lines of at most `width` characters, broken at spaces, each further line
/// two characters in.
fn takes_lines(text: &str, width: usize) -> Vec<HelpLine> {
    let mut lines: Vec<HelpLine> = vec![vec![]];
    let mut word: HelpLine = vec![];
    let mut place = |word: &mut HelpLine| {
        let line = lines.last_mut().expect("a line");
        let text: String = word.iter().map(|(_, t)| &**t).collect();
        if !line.is_empty() && self::width(line) + text.trim_end().chars().count() > width {
            lines.push(vec![space(2)]);
        }
        lines.last_mut().expect("a line").append(word);
    };
    for (part, text) in takes_parts(text) {
        for piece in text.split_inclusive(' ') {
            word.push((part, piece.to_string()));
            if piece.ends_with(' ') {
                place(&mut word);
            }
        }
    }
    place(&mut word);
    for line in &mut lines {
        if let Some((_, last)) = line.last_mut() {
            last.truncate(last.trim_end().len());
        }
    }
    lines
}

/// `text`, a piece of r8, in its colors.
fn code(text: &str) -> HelpLine {
    let parts = highlight_code(text).into_iter();
    parts
        .map(|(h, text)| (HelpPart::Code(h), text.to_string()))
        .collect()
}

fn width(line: &HelpLine) -> usize {
    line.iter().map(|(_, text)| text.chars().count()).sum()
}

/// `text` as `part`, in lines of at most `width` characters. Code is one word; a value in
/// it, `"strict"` or `true`, is told by its form and loses its backticks, and a name keeps
/// them.
fn wrapped(part: HelpPart, text: &str, width: usize) -> Vec<HelpLine> {
    let is_value = |h: &Highlight| {
        matches!(
            h,
            Highlight::String | Highlight::Number | Highlight::Constant
        )
    };
    // The words, each in its parts, such as the code `by` and the comma after it.
    let mut words: Vec<HelpLine> = vec![vec![]];
    for (is_code, piece) in code_parts(text) {
        let tokens = highlight_tokens(piece);
        if !is_code {
            for (i, word) in piece.split(' ').enumerate() {
                if i > 0 {
                    words.push(vec![]);
                }
                if let (Some(last), false) = (words.last_mut(), word.is_empty()) {
                    last.push((part, word.to_string()));
                }
            }
        } else if let Some(last) = words.last_mut() {
            match tokens.iter().all(|(h, _)| is_value(h)) {
                true => last.extend(code(piece)),
                false => last.push((part, format!("`{piece}`"))),
            }
        }
    }
    let mut lines: Vec<HelpLine> = vec![vec![]];
    for word in words {
        let line = lines.last_mut().expect("a line");
        let used = self::width(line);
        if used > 0 && used + 1 + self::width(&word) > width {
            lines.push(word);
        } else {
            let mut word = word.into_iter();
            // One part goes on through the spaces between its words.
            match (line.last_mut(), word.next()) {
                (Some((part, text)), Some((next, word))) if *part == next => {
                    *text += &format!(" {word}");
                }
                (last, next) => {
                    let space = last.map(|_| space(1));
                    line.extend(space.into_iter().chain(next));
                }
            }
            line.extend(word);
        }
    }
    lines
}

/// Whether the shell reads the parameter `p` of `function`.
fn is_read(function: &str, p: &ParamDef) -> bool {
    files::is_carried(function, p) && !matches!(Takes::of(p), Takes::Unread)
}

/// The help of the parameter `p` of `function`, one that a call gives by its name alone
/// where `is_by_name_alone`.
pub(crate) fn argument_help(function: &str, p: &ParamDef, is_by_name_alone: bool) -> ArgumentHelp {
    let takes = Takes::of(p);
    let (ty, default) = match p {
        ParamDef::Full(p) => (p.ty.as_ref(), p.default.as_deref()),
        ParamDef::Name(_) => (None, None),
    };
    let declared = match p {
        ParamDef::Full(p) => &*p.description,
        ParamDef::Name(_) => "",
    };
    let mut meaning = sentence(meaning(function, p.name()).unwrap_or(declared));
    if matches!((&takes, p.name()), (Takes::Table, "x" | DATA)) {
        meaning += " `|>` can give it.";
    }
    if let Some(happens) = left_out(function, p.name()) {
        meaning += &format!(" Without it, {happens}.");
    }
    let default = match (function, p.name()) {
        // What the reader takes where the declaration states no value.
        ("read_table", "encoding") => Some("\"UTF-8\"".to_string()),
        ("read_table", "descriptor") => Some("true".to_string()),
        _ => default.filter(|l| l.is_value()).map(written),
    };
    ArgumentHelp {
        name: p.name().to_string(),
        meaning,
        takes: takes_of(function, p.name(), &takes, ty),
        default,
        // The core reads a call without the levels, to refuse it with a list of the texts.
        is_required: is_required(p) || (function, p.name()) == ("set_levels", "levels"),
        is_by_name_alone,
        is_repeated: (function, p.name()) == (REMOVE, "names"),
    }
}

/// What an argument takes that reads one string as a list of one.
const STRINGS: &str = "`string` or `Array<string>`";

/// What the argument `name` of `function` takes: its type, or one fixed phrase where no type of
/// r8 states it.
fn takes_of(function: &str, name: &str, takes: &Takes, ty: Option<&FieldType>) -> String {
    let phrase = match (function, name) {
        (REMOVE, "names") => "one or more names",
        ("read_table", "descriptor") => "`logical` or `string`",
        ("select" | "drop" | "pairwise_cor", "columns") => "column, `each()`, or list of them",
        (_, "xlim" | "ylim") => "two numbers or two dates",
        (_, "value_limits") => "two numbers",
        (_, "landmarks") => "`double` or `Array<double>`",
        _ => match takes {
            Takes::Table if function == "write" => "table, chart, file, or directory",
            Takes::Table if matches!(function, "filter" | MAP) => "table or array",
            Takes::Table => "table",
            Takes::Value => "any value",
            Takes::Condition => "condition",
            Takes::Function => "function",
            Takes::Entries => "named calculations",
            Takes::Texts => "strings for each column",
            Takes::Facts if name == "of" => "column for each column",
            Takes::Facts => "string for each column",
            Takes::Marks => "logical for each column",
            Takes::Types => "type for each column",
            Takes::Column { many: true } => "column or list of columns",
            Takes::Column { many: false } => "column",
            Takes::Program => "call of `program()`",
            Takes::Strings => match ty {
                // A list of two or more items takes no single string.
                Some(t @ FieldType::Vec { min_length, .. })
                    if min_length.is_some_and(|n| n > 1) =>
                {
                    return type_of(t);
                }
                Some(t @ FieldType::Vec { element, .. }) => {
                    return format!("{} or {}", type_of(element), type_of(t));
                }
                _ => STRINGS,
            },
            Takes::Constant | Takes::Unread => return ty.map_or_else(String::new, type_of),
        },
    };
    phrase.to_string()
}

/// `type -> text`: the type `ty` as a declaration of r8 writes it, between backticks, for an
/// argument that a call may leave out as well. The text leaves out that a whole number stands
/// for a double, or a whole double for an integer: a number that is written has no such
/// difference for its reader.
fn type_of(ty: &FieldType) -> String {
    let mut ty = ty.present().clone();
    match &mut ty {
        FieldType::Integer(t) => t.whole_doubles = false,
        FieldType::Double(t) => t.integers = false,
        _ => {}
    }
    type_text::print(&ty).map_or_else(String::new, |t| format!("`{t}`"))
}

/// The type of what `function` gives, `None` for one that gives nothing.
fn result_of(function: &str) -> Option<&'static str> {
    Some(match function {
        "inspect" | REMOVE => return None,
        "filter" | MAP => "table or array",
        "write" | "write_table" | "type_of" | FORMAT_SHELL => "`string`",
        RULE => "rule",
        CALCS => "calculations",
        crate::call::DISTRIBUTION => "distribution",
        FILE | OUTPUT_FILE => "`File`",
        DIRECTORY | OUTPUT_DIRECTORY => "`Directory`",
        "program" => "`File` or `Directory`",
        f if ChartKind::of_function(f).is_some() => "chart",
        _ => "table",
    })
}

/// What happens where a call leaves out the argument `name` of `function`, after "Without it, ".
fn left_out(function: &str, name: &str) -> Option<&'static str> {
    Some(match (function, name) {
        (RULE, "when") => "it must hold in every row",
        (RULE, "description") => "a report shows the condition",
        (RULE, "id") => "a report shows the name that holds the rule",
        ("join", "by") => "the names that both tables have",
        ("join", "by_y") => "the names of `by`",
        ("set" | "summarize", "by") => "all rows are one group",
        ("read" | "read_table", "columns") => "every column is read",
        ("read_table", "filter") => "every row is read",
        (crate::call::DISTRIBUTION, "columns") => "every column is counted, each in one line",
        ("deduplicate", "by") => "every column is compared",
        ("nan_to_missing", "columns") => "every column of doubles is taken",
        ("omit_missing" | "require_nonmissing", "columns") => "every column is taken",
        ("sort", "descending") => "every column is ordered from low to high",
        ("set", "values") => "no column is added",
        ("set", "types" | "unit" | "description" | "of" | "sensitive" | "unique") => {
            "each column keeps what it has"
        }
        ("read_table", "categorical_text_max_levels" | "categorical_integer_max_levels") => {
            "no such column is"
        }
        ("read_table", "missing_strings_in") => "`missing_strings` alone holds",
        ("read_table", "keep_text_in") => "none are kept",
        (FILE, "secondary_files") => "none are read",
        ("read_table", "time_zone") => "such times have no zone",
        ("join", "suffix_y") => "a join with such a column is refused",
        ("read_table", "header") => {
            "the first line holds them, and one that looks like data is refused"
        }
        ("read_table", "delimiter") => "a tab for a TSV file, and found in a CSV file",
        (_, "delimiter") => "that of the format",
        (_, "n_threads") => "r8 chooses how many",
        (_, "format") => "that of the file's name",
        _ => return None,
    })
}

/// What the argument `name` of `function` means; `None` for one that the core's
/// declaration describes in the shell's words.
fn meaning(function: &str, name: &str) -> Option<&'static str> {
    Some(match (function, name) {
        ("inspect" | "type_of", "x") => "the value to look at",
        (FORMAT_SHELL, _) => {
            "the name of the program, its arguments, and the file of its result, as a step of a workflow writes them; `|>` joins another program"
        }
        ("write", "x") => "what to write",
        (CALCS, "calculations") => "names and calculations, such as `{n: n()}`",
        (RULE, "condition") => "the condition on the columns, such as `age >= 18`",
        (RULE, "when") => "the rows in which it must hold, such as `crp > 200`",
        (RULE, "description") => "what the rule means, for a reader",
        (RULE, "id") => "the name of the rule in a report",
        ("filter" | MAP, "x") => "the table or the array to work on",
        (f, "x") if ChartKind::of_function(f).is_none() => "the table to work on",
        ("read" | "read_table", "file") => "the file to read: a path or a `File`",
        ("read_table", "categorical_text_max_levels") => {
            "the most levels of an inferred column of text that is read as categorical"
        }
        ("read_table", "categorical_integer_max_levels") => {
            "the most levels of an inferred column of integer codes that is read as categorical"
        }
        (FILE, "path") => {
            "the file; a path from the working directory, or from `~`, your home directory"
        }
        (DIRECTORY, "path") => {
            "the directory; a path from the working directory, or from `~`, your home directory"
        }
        (FILE, "secondary_files") => {
            "the files beside it that belong to it, each by its ending: `\".bai\"` for `s1.bam.bai` beside `s1.bam`, and `\"^.dict\"` for `genome.dict` beside `genome.fa`, where `^` drops the ending `.fa`"
        }
        (_, "file") => "the file to write",
        ("filter", "rule") => {
            "the rows to keep, such as `crp > 10`, or the items of an array, `.x > 2`"
        }
        ("map", "f") => "the function of each column or item",
        ("select", "columns") => "the columns to keep",
        ("drop", "columns") => "the columns to leave out",
        ("read" | "read_table", "columns") => "the columns to read",
        ("read_table", "filter") => "the rows to read, such as `crp > 10`",
        (crate::call::DISTRIBUTION, "columns") => "the columns to count",
        ("rename", "from") => "the columns to rename",
        ("rename", "to") => "their new names, in the same order",
        ("set_levels" | "rename_levels", "column") => "the column",
        ("set_levels", "levels") => {
            "its levels, in the order that you want. A call without them is refused, with a message that lists the texts of the column"
        }
        ("rename_levels", "from") => "the levels to rename",
        ("rename_levels", "to") => "their new names, in the same order",
        ("set", "values") => "the columns to add or to replace, in braces: `{log_crp: log(crp)}`",
        ("set" | "summarize", "by") => "the groups",
        ("set", "types") => "the new type of columns of the table: `{age: double}`",
        ("set", "reorder_levels") => {
            "whether a type in `types` may put the levels of a column in another order"
        }
        ("set", "convert_zones") => "whether a type in `types` may show times in another time zone",
        ("set", "unit" | "description") => "a string for each column; `{crp: missing}` removes it",
        ("set", "of") => {
            "the column whose original strings a column holds, as in `{crp_text: crp}`"
        }
        ("set", "sensitive") => {
            "which columns print as `<sensitive>`: `{crp: true}` marks `crp` and the column of its original strings, `{crp: false}` unmarks `crp` alone"
        }
        ("set", "unique") => {
            "the columns whose values must not repeat, though missing values may: `{id: true}` checks and marks `id`, `{id: false}` unmarks it"
        }
        ("sort", "by") => "the columns to order by, the most important first",
        ("sort", "descending") => "the columns of `by` to order from high to low",
        ("deduplicate", "by") => "the columns to compare",
        ("nan_to_missing", "columns") => "the columns whose NaN become missing",
        ("omit_missing", "columns") => "the columns whose missing values leave out a row",
        ("require_nonmissing", "columns") => "the columns that must have no missing value",
        ("pairwise_cor", "columns") => "the columns of numbers to correlate",
        ("pairwise_cor", "coefficient") => {
            "`\"pearson\"` for the correlation of the values, `\"spearman\"` for that of their ranks"
        }
        ("pairwise_cor", "skip_missing") => {
            "whether each pair leaves out the rows where one of its columns is missing"
        }
        ("summarize", "aggregates") => "the columns to compute, in braces: `{mean_crp: mean(crp)}`",
        ("join", "y") => "the table to match with",
        ("join", "by") => "the keys",
        ("join", "by_y") => "the keys of `y`, where they have other names than in `by`",
        ("join", "how") => {
            "which rows stay; `\"semi\"` and `\"anti\"` keep the rows of `x` that have a match, or have none, and add no column"
        }
        ("join", "relationship") => "how many rows of the other table a row may match",
        ("join", "must_match") => "the tables whose rows must all match, or the join is refused",
        ("join", "suffix_y") => "the end of the new name of a column of `y` whose name `x` has too",
        ("write_table", "descriptor") => {
            "whether the column types are written too, into a `.r8h` file beside a CSV or TSV file; `read_table()` then uses them"
        }
        ("write" | "write_table", "overwrite") => "whether a file of that name is replaced",
        ("inspect", "head") => "how many values a line shows; `0` shows the types alone",
        ("read_table", "infer_types") => {
            "how the type of a column is found: from all of its cells, from most of them, or not at all, so that it stays text"
        }
        ("read_table", "missing_strings") => "the strings that are read as missing",
        ("read_table", "missing_strings_in") => {
            "more strings that are read as missing, for single columns: `{age: \"-99\"}`"
        }
        ("read_table", "missing_if_quoted") => {
            "whether a cell in double quotes, such as `\"NA\"`, is read as missing too"
        }
        ("read_table", "keep_text_in") => {
            "the columns whose original strings are kept, those of `crp` in a second column `crp.text`"
        }
        ("read_table", "time_zone") => {
            "the time zone of the times that are written without one, such as `\"Europe/Oslo\"`"
        }
        ("read_table", "descriptor") => {
            "whether the column types of the `.r8h` file beside the file are used, or the path of another `.r8h` file"
        }
        ("read_table", "encoding") => "the encoding of the file",
        (_, "format") => "the format of the file",
        ("read_table", "header") => {
            "whether the first line holds the names of the columns; `false` names them `x_1`, `x_2`, and so on"
        }
        (_, "delimiter") => "the character between two cells",
        (_, "n_threads") => "the most threads that the work takes",
        (_, "verbosity") => "`0` silences the messages",
        _ => return None,
    })
}

/// The constant `l` as r8 writes it.
fn written(l: &Literal) -> String {
    fn logic(l: &Literal) -> Logic {
        match l {
            Literal::Logical(b) => Logic::Bool(*b),
            Literal::Integer(i) => Logic::Integer(*i),
            Literal::Double(x) => Logic::Double(*x),
            Literal::Character(s) => Logic::String((**s).into()),
            Literal::List(items) => Logic::Array(items.iter().map(logic).collect()),
            _ => Logic::Null,
        }
    }
    rtemis_r8::rules::text::text(&logic(l))
}

/// The commands and the keys of the prompt, each with what it does.
const COMMANDS: [(&str, &str); 12] = [
    (
        ":values, :view",
        "list the values, and show a table in a tab of VS Code",
    ),
    (
        ":log, :save",
        "list the statements that ran, and write them to a file",
    ),
    (
        ":run, :rerun-all",
        "run a file, and a statement with each step of its workflows",
    ),
    (
        ":hash, :title",
        "record a file, to tell when it changes, and give the session a title",
    ),
    (
        ":distributions",
        "plots each column in a table's header, as in `:distributions on`; a plot reads at most 10,000 rows",
    ),
    (
        ":reset, :quit",
        "remove every value, and end r8, as Ctrl-D does",
    ),
    (
        "Enter",
        "runs the statement, or starts a line where it goes on",
    ),
    ("Option+Enter", "or Alt+Enter, starts a new line"),
    ("Tab", "completes a word, or lists what can stand there"),
    ("?", "asks for help; Backspace at an empty line goes back"),
    (
        ";",
        "goes to the system's shell; Backspace at an empty line goes back",
    ),
    (
        "Ctrl-C",
        "clears the line, or stops the statement that runs",
    ),
];

/// `"filter()" -> "filter"`: the name in a topic, as `:help filter()` and `:help "filter"`
/// ask for `filter`.
pub(crate) fn name_of(topic: &str) -> &str {
    let topic = topic.trim().trim_end_matches("()");
    topic.trim_matches(['"', '`'])
}

fn overview() -> HelpText {
    let mut out = HelpText::default();
    out.heading("Read a table, then give it to a function with `|>`:");
    out.code(
        vec![space(2)],
        &[
            "labs = read_table(\"labs.csv\")",
            "labs |> filter(crp > 10) |> sort(crp)",
        ],
    );
    out.blank();
    out.heading("Functions, of which `:help filter`, or `?filter` for short, explains one:");
    let is_chart = |a: &&About| ChartKind::of_function(a.name).is_some();
    let others = || HELP.iter().filter(|a| !is_chart(a));
    let widest = others().map(|a| a.name.len()).max().unwrap_or(0);
    for a in others() {
        out.entry((HelpPart::Function, a.name), widest, a.does);
    }
    out.blank();
    out.heading("Charts:");
    let mut line = vec![space(2)];
    for (i, a) in HELP.iter().filter(is_chart).enumerate() {
        let comma = if i == 0 { "" } else { ", " };
        if width(&line) + comma.len() + a.name.len() >= WIDTH {
            line.push((HelpPart::Plain, ",".into()));
            out.line(std::mem::replace(&mut line, vec![space(2)]));
        } else if i > 0 {
            line.push((HelpPart::Plain, comma.into()));
        }
        line.push((HelpPart::Function, a.name.into()));
    }
    out.line(line);
    out.blank();
    out.heading(&[OF_WORKFLOWS, ":"].concat());
    for a in &STEP_HELP {
        out.entry((HelpPart::Function, a.name), widest, a.does);
    }
    out.blank();
    for text in [
        "On a table, `filter(crp > @limit)` reads the column `crp` and the value `limit`.",
        "A cell without a value is `missing`, and `is_missing(crp)` tests for it.",
        "`:help mean` explains a calculation's function, and `:help syntax` how to write.",
        "`:help double` explains a type, and `:help %` an operator.",
        "`:help differences` gives r8's form of what dplyr and polars write.",
    ] {
        out.line(vec![(HelpPart::Plain, text.into())]);
    }
    out.blank();
    out.heading("Commands, which Tab lists after `:`, and keys:");
    for (name, does) in COMMANDS {
        out.entry((HelpPart::Strong, name), 17, does);
    }
    out
}

/// The `forms` under `heading`, each with its meaning and, under that, an example.
fn forms(heading: &str, forms: &[syntax::Syntax]) -> HelpText {
    let mut out = HelpText::default();
    out.heading(heading);
    let widest = forms.iter().map(|f| f.form.len()).max();
    let widest = widest.unwrap_or(0);
    for f in forms {
        out.blank();
        out.entry((HelpPart::Strong, f.form), widest, f.means);
        out.code(vec![space(widest + 4)], &[f.example]);
    }
    out
}

impl HelpText {
    fn named(mut self, topic: &str, about: &str) -> HelpText {
        self.topic = topic.to_string();
        self.title = [topic, about].join(if topic.is_empty() { "" } else { ": " });
        self
    }

    fn line(&mut self, line: HelpLine) {
        self.lines.push(line);
    }

    fn blank(&mut self) {
        self.line(vec![]);
    }

    fn heading(&mut self, text: &str) {
        self.line(vec![(HelpPart::Strong, text.into())]);
    }

    /// Statements of r8 after `lead`, each on a line, or each step on a line of a pipeline
    /// that is wider.
    fn code(&mut self, mut lead: HelpLine, statements: &[&str]) {
        let indent = width(&lead);
        let lines = statements.iter().flat_map(|s| {
            let is_wide = indent + s.chars().count() > WIDTH;
            let s = if is_wide {
                s.replace(" |> ", " |>\n  ")
            } else {
                s.to_string()
            };
            // The colors are those of the whole statement, prose of several lines among them.
            let mut lines = vec![HelpLine::new()];
            for (part, text) in code(&s) {
                for (i, text) in text.split('\n').enumerate() {
                    if i > 0 {
                        lines.push(HelpLine::new());
                    }
                    if !text.is_empty() {
                        lines.last_mut().expect("a line").push((part, text.into()));
                    }
                }
            }
            lines
        });
        for line in lines {
            let lead = std::mem::replace(&mut lead, vec![space(indent)]);
            self.line([lead, line].concat());
        }
    }

    /// The parts of a usage after `lead`, a further line under the first argument.
    fn usage(&mut self, lead: HelpLine, usage: Vec<HelpLine>) {
        let indent = width(&lead) + usage.first().map_or(0, width);
        let mut line = lead;
        for parts in usage {
            // The space after a comma ends no line, so it can stand beyond the width.
            let comma = usize::from(parts.last().is_some_and(|(_, text)| text.ends_with(' ')));
            if width(&line) > indent && width(&line) + width(&parts) > WIDTH + comma {
                if let Some((_, text)) = line.last_mut() {
                    text.truncate(text.trim_end().len());
                }
                self.line(std::mem::replace(&mut line, vec![space(indent)]));
            }
            line.extend(parts);
        }
        self.line(line);
    }

    /// The arguments of `blocks` under their headings, each in two parts: its name, what it takes,
    /// and its state, such as the default, in a line of three columns; and under what it takes,
    /// what it means.
    fn arguments(&mut self, blocks: &[ArgumentBlock]) {
        let arguments = || blocks.iter().flat_map(|b| b.arguments.iter());
        let names = arguments().map(|a| a.name.len());
        let widest = names.filter(|w| *w <= NAME_WIDTH).max().unwrap_or(0);
        let states = arguments().map(|a| width(&a.state()));
        let middle = WIDTH - widest - 2 - states.max().unwrap_or(0) - 2;
        let headed = blocks.iter().enumerate().flat_map(|(i, b)| {
            let of = b.arguments.iter().enumerate();
            of.map(move |(j, a)| ((j == 0).then_some((i, b)), a))
        });
        for (begins, a) in headed {
            if let Some((i, block)) = begins {
                if i > 0 {
                    self.blank();
                }
                let heading = (HelpPart::Strong, block.heading.into());
                self.line(vec![heading, (HelpPart::Muted, block.rest())]);
            }
            let mut lead = vec![(HelpPart::Argument, a.name.clone())];
            if a.name.len() > widest {
                self.line(std::mem::replace(&mut lead, vec![space(widest + 2)]));
            } else {
                lead.push(space(widest + 2 - a.name.len()));
            }
            let mut state = a.state();
            for takes in takes_lines(&a.takes, middle) {
                let mut line = std::mem::replace(&mut lead, vec![space(widest + 2)]);
                let rest = middle - width(&takes);
                line.extend(takes);
                if !state.is_empty() {
                    line.push(space(rest + 2));
                    line.append(&mut state);
                }
                self.line(line);
            }
            if !a.meaning.is_empty() {
                self.paragraph(lead, &a.meaning);
            }
        }
    }

    /// `text` after `lead`, its further lines under its first word.
    fn paragraph(&mut self, mut lead: HelpLine, text: &str) {
        let indent = width(&lead);
        for words in wrapped(HelpPart::Plain, text, WIDTH - indent) {
            let lead = std::mem::replace(&mut lead, vec![space(indent)]);
            self.line([lead, words].concat());
        }
    }

    /// The functions `others` after `lead`: each on a line with what it does where the screen
    /// has the room, and else the names alone.
    fn see_also(&mut self, mut lead: HelpLine, others: &[(&str, String)]) {
        if others.is_empty() {
            return;
        }
        self.blank();
        if self.lines.len() + others.len() > SCREEN {
            for (i, (other, _)) in others.iter().enumerate() {
                let comma = (HelpPart::Plain, ", ".to_string());
                lead.extend((i > 0).then_some(comma));
                lead.push(name_part(other));
            }
            return self.line(lead);
        }
        let indent = width(&lead);
        let widest = others.iter().map(|(n, _)| n.len()).max().unwrap_or(0);
        for (other, does) in others {
            lead.extend([name_part(other), space(widest + 2 - other.len())]);
            self.paragraph(std::mem::replace(&mut lead, vec![space(indent)]), does);
        }
    }

    /// A name in a column of `widest` characters, and what it does.
    fn entry(&mut self, (part, name): (HelpPart, &str), widest: usize, does: &str) {
        let name = (part, format!("{name:widest$}"));
        self.paragraph(vec![space(2), name, space(2)], does);
    }
}

/// Each example over the example files of `tests/sessions/files`, in the order of
/// a session.
#[cfg(test)]
pub(crate) fn examples() -> Vec<&'static str> {
    let topics = topics::helps().flat_map(|h| h.examples);
    // `remove()`, whose example ends the session, is the last function.
    let functions = HELP.iter().flat_map(|a| {
        let more = a.more.map_or(&[][..], |(_, c)| c);
        a.examples.iter().chain(more).copied()
    });
    let forms = syntax::FORMS.iter().chain(&syntax::PARTS);
    let forms = forms.chain(&syntax::DIFFERENCES);
    let forms = forms.map(|f| f.example).chain(syntax::SCRIPT);
    let (first, others) = (functions.clone().take(1), functions.skip(1));
    first
        .chain(forms)
        .chain(topics.copied())
        .chain(others)
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::call::first_position;
    use rtemis_r8_parser::{Form, Operator, r8_spelling};

    #[test]
    fn each_function_has_help_within_a_screen() {
        let mut names = HELP.map(|a| a.name);
        names.sort_unstable();
        assert_eq!(names, FUNCTIONS);
        let session = Session::new();
        let words = words::words().map(|w| w.name);
        for topic in FUNCTIONS
            .into_iter()
            .chain(["", "syntax", "differences"])
            .chain(STEP_HELP.iter().map(|a| a.name))
            .chain(words)
            .chain(topics::helps().map(|h| h.function))
        {
            let text = session.help(topic).expect("a help").to_string();
            // r8's word for the type of a column with levels is "categorical".
            let words = text.split_whitespace().collect::<Vec<_>>().join(" ");
            let words = words.to_lowercase();
            assert!(!words.contains("a factor"), "{topic}: {text}");
            // `set()` and `join()` take ten arguments, `draw_histogram()` sixteen,
            // `read_table()` and `draw_bar()` seventeen, `draw_boxplot()` eighteen,
            // `draw_survival()` more, and `draw_scatter()` thirty-five; the overview lists
            // every function and command.
            let most = match topic {
                "" => 69,
                "program" => 72,
                "syntax" => 50,
                "differences" => 72,
                "read_table" => 86,
                "join" => 46,
                "set" => 64,
                "draw_scatter" => 152,
                "draw_bar" => 87,
                "draw_boxplot" => 92,
                "draw_density" => 80,
                "draw_violin" => 105,
                "draw_line" => 87,
                "draw_heatmap" => 54,
                "draw_histogram" => 82,
                "draw_survival" => 87,
                _ => SCREEN,
            };
            assert!(
                text.lines().count() <= most,
                "{topic}: {}",
                text.lines().count()
            );
            for line in text.lines() {
                assert!(line.chars().count() <= WIDTH, "{topic}: {line}");
                assert_eq!(line.trim_end(), line, "{topic}");
            }
        }
    }

    #[test]
    fn a_pair_of_pages_leads_both_ways_and_stands_once() {
        let session = Session::new();
        let page = |f: &str| session.function_help(f).unwrap_or_else(|| panic!("{f}"));
        for (i, (a, b)) in SEE_ALSO.iter().enumerate() {
            assert_ne!(a, b);
            let rest = &SEE_ALSO[i + 1..];
            assert!(
                !rest.contains(&(a, b)) && !rest.contains(&(b, a)),
                "{a} {b}"
            );
            for (from, to) in [(a, b), (b, a)] {
                let others = page(from).see_also;
                assert!(others.contains(&(to, page(to).about)), "{from}: {others:?}");
                assert!(others.len() <= 4, "{from}: {others:?}");
            }
        }
        let text = |topic| session.help(topic).expect("a help").to_string();
        let short = "\n\nSee also  read         reads ";
        assert!(text("write").contains(short), "{}", text("write"));
        // A long page holds the names alone.
        let long = "\n\nSee also  read, write_table";
        assert!(text("read_table").ends_with(long), "{}", text("read_table"));
        assert!(!text("remove").contains("See also"));
    }

    #[test]
    fn the_help_of_a_function_states_its_declaration() {
        let session = Session::new();
        let help = session.help("filter").expect("a help");
        let text = help.to_string();
        let place = |line: &str| {
            let found = text.lines().position(|l| l == line);
            found.unwrap_or_else(|| panic!("{line}\n{text}"))
        };
        let lines = [
            "filter  keeps the rows where a condition is true",
            "Usage     filter(x, rule, n_threads = optional, verbosity = 1) -> table or array",
            "Examples  filter(labs, crp > 10)",
            "          labs |> filter(crp > 10)",
            "Returns   A table with the same columns and the rows where the condition is",
            "Required arguments: by position or by name",
            "x          table or array",
            "           The table or the array to work on. `|>` can give it.",
            "rule       condition",
            "           The rows to keep, such as `crp > 10`, or the items of an array,",
            "Keyword arguments",
            "n_threads  integer(min = 1)                                            optional",
            "           The most threads that the work takes. Without it, r8 chooses how",
            "verbosity  integer(min = 0)                                            default 1",
            "           0 silences the messages.",
        ];
        assert!(lines.map(place).is_sorted(), "{text}");
        let parts = |of: HelpPart| {
            let parts = help
                .lines
                .iter()
                .flatten()
                .filter(move |(part, _)| *part == of);
            parts.map(|(_, text)| &**text).collect::<Vec<_>>()
        };
        let functions = ["filter", "filter", "rule", "map", "select", "sort"];
        assert_eq!(parts(HelpPart::Function), functions);
        assert_eq!(
            parts(HelpPart::Strong),
            [
                "Usage",
                "Examples",
                "Returns",
                "Required arguments",
                "Keyword arguments",
                "See also"
            ]
        );
        assert_eq!(
            parts(HelpPart::Argument),
            ["x", "rule", "n_threads", "verbosity"].repeat(2)
        );
        // A type and a default have the colors of code.
        let called = parts(HelpPart::Code(Highlight::Function));
        assert_eq!(called, ["filter"; 3]);
        assert_eq!(parts(HelpPart::Code(Highlight::Type)), ["integer"; 2]);
        assert_eq!(parts(HelpPart::Code(Highlight::Number))[..2], ["1", "10"]);
        assert_eq!(session.help("\"filter\""), session.help("filter()"));
    }

    /// The usage states each parameter that the core declares and r8 reads, in the order
    /// in which a call gives them, with the declared default.
    #[test]
    fn the_usage_of_each_function_is_its_declaration() {
        let session = Session::new();
        for f in FUNCTIONS {
            let (params, positional, _) = session.declaration(f).expect("a function");
            let (first, rest) = params.split_at(positional.unwrap_or(params.len()));
            let read = |ps: &'static str, of: &[ParamDef]| -> Vec<String> {
                let of = of.iter().filter(|p| is_read(f, p));
                let of = of.filter(|p| (p.name() == "verbosity") == (ps == "last"));
                let of = of.map(|p| {
                    let default = match p {
                        ParamDef::Full(d) => d.default.as_deref().filter(|l| l.is_value()),
                        ParamDef::Name(_) => None,
                    };
                    match (default, (f, p.name())) {
                        (Some(l), _) => format!("{} = {}", p.name(), written(l)),
                        (_, ("read_table", "encoding")) => "encoding = \"UTF-8\"".into(),
                        (_, ("read_table", "descriptor")) => "descriptor = true".into(),
                        (_, (REMOVE, "names")) => "names, ...".into(),
                        (_, ("set_levels", "levels")) => "levels".into(),
                        _ if is_required(p) => p.name().into(),
                        _ => format!("{} = optional", p.name()),
                    }
                });
                of.collect()
            };
            let mut first = read("", first);
            // The table of a chart follows the arguments by position.
            first.rotate_left(first_position(params, false));
            let all = [first, read("", rest), read("last", params)].concat();
            let help = session.function_help(f).expect("a help");
            let text = |shown| -> String {
                let parts = help.usage(shown).into_iter().flatten();
                parts.map(|(_, text)| text).collect()
            };
            let result = help.result.map_or_else(String::new, |r| format!(" -> {r}"));
            let result = result.replace('`', "");
            assert_eq!(text(None), format!("{f}({}){result}", all.join(", ")));
            let short = format!("{f}({}, ...){result}", all[0]);
            assert_eq!(text(Some(&[&help.arguments[0].name])), short);
        }
    }

    /// What stands beside an argument where no type of r8 states what it takes.
    const PHRASES: [&str; 19] = [
        "table",
        "table or array",
        "table, chart, file, or directory",
        "any value",
        "column",
        "column or list of columns",
        "column, `each()`, or list of them",
        "condition",
        "named calculations",
        "function",
        "one or more names",
        "string for each column",
        "strings for each column",
        "column for each column",
        "logical for each column",
        "type for each column",
        "two numbers",
        "two numbers or two dates",
        "call of `program()`",
    ];

    /// The type beside an argument is the one that the core checks, where the declaration has one,
    /// without the two limits that say that whole numbers and doubles stand for each other.
    #[test]
    fn the_type_of_each_argument_is_the_one_that_the_core_checks() {
        let session = Session::new();
        for f in FUNCTIONS {
            let (params, ..) = session.declaration(f).expect("a function");
            for p in params.iter().filter(|p| is_read(f, p)) {
                let takes = argument_help(f, p, false).takes;
                let types: Vec<_> = code_parts(&takes)
                    .filter(|(is_code, _)| *is_code)
                    .filter_map(|(_, t)| type_text::parse(t, &|_| None).ok())
                    .collect();
                let declared = p.ty().map(|ty| ty.present().clone());
                let name = p.name();
                match (Takes::of(p), declared) {
                    (Takes::Constant, Some(mut ty)) => {
                        match &mut ty {
                            FieldType::Integer(t) => t.whole_doubles = false,
                            FieldType::Double(t) => t.integers = false,
                            _ => {}
                        }
                        assert_eq!(types, [ty], "{f}, {name}: {takes}");
                    }
                    // A list that also takes one string alone, or a list of two or more.
                    (Takes::Strings, Some(ty)) => {
                        assert_eq!(types.last(), Some(&ty), "{f}, {name}: {takes}");
                        assert!(types.len() == 2 || takes.contains("min_length"), "{takes}");
                    }
                    _ if types.is_empty() => {
                        assert!(PHRASES.contains(&&*takes), "{f}, {name}: {takes}");
                    }
                    _ => assert!(types.len() == 2, "{f}, {name}: {takes}"),
                }
            }
        }
    }

    #[test]
    fn the_help_says_what_happens_without_an_optional_argument() {
        for help in Session::new().function_helps() {
            let is_chart = ChartKind::of_function(help.function).is_some();
            let has_result = !matches!(help.function, "inspect" | REMOVE);
            assert_eq!(help.result.is_some(), has_result, "{}", help.function);
            for a in help.arguments.iter().filter(|_| !is_chart) {
                assert!(!a.takes.is_empty(), "{}, {}", help.function, a.name);
                let is_optional = a.default.is_none() && !a.is_required;
                let is_said = a.meaning.contains("Without it, ");
                assert_eq!(is_optional, is_said, "{}, {}", help.function, a.name);
                assert!(a.meaning.ends_with('.'), "{}", a.meaning);
            }
        }
    }

    #[test]
    fn a_value_in_a_text_of_the_help_stands_between_backticks() {
        let session = Session::new();
        for help in session.function_helps().chain(session.topic_helps()) {
            // The blocks hold the arguments in the order of the usage.
            let blocks = help.blocks();
            let in_blocks = blocks.iter().flat_map(|b| b.arguments.iter().copied());
            assert!(in_blocks.eq(&help.arguments), "{}", help.function);
            let arguments = help.arguments.iter();
            let arguments = arguments.flat_map(|a| [&*a.meaning, &*a.takes]);
            for text in arguments.chain([&*help.about, &help.returns]) {
                assert_eq!(text.matches('`').count() % 2, 0, "{text}");
                for (_, part) in code_parts(text).filter(|(is_code, _)| !is_code) {
                    let mut words = part.split(|c: char| !(c.is_alphanumeric() || c == '_'));
                    let is_name = |w: &str| help.arguments.iter().any(|a| a.name == w);
                    let is_code = |w: &str| w.contains('_') && is_name(w);
                    let is_text = !part.contains('"') && !words.any(is_code);
                    assert!(is_text, "{}: {text}", help.function);
                }
            }
            assert!(help.arguments.iter().all(|a| !a.meaning.is_empty()));
            let last = help.arguments.iter().position(|a| a.name == "verbosity");
            assert!(last.is_none_or(|i| i + 1 == help.arguments.len()));
        }
    }

    #[test]
    fn each_type_operator_and_word_has_its_help() {
        let session = Session::new();
        let helps: Vec<_> = session.topic_helps().collect();
        let of = |name: &str| session.function_help(name).expect(name);
        // The parser of types states its names, and the limits that it takes.
        for name in type_text::NAMES {
            let help = of(name);
            let form = help.form.unwrap_or(name);
            let refused = type_text::parse(&format!("{form}(none = 1)"), &|_| None);
            let refused = refused.expect_err(form).sentence(SYNTAX);
            let limits = refused
                .split_once("must be ")
                .and_then(|(_, r)| r.split_once(", not "));
            let limits = limits.map_or(vec![], |(l, _)| l.split([',', ' ', '`']).collect());
            let limits = limits.into_iter().filter(|l| !["", "or"].contains(l));
            if [FILE, DIRECTORY, "date"].contains(&name) {
                let (about, _) = help.more.expect("the type");
                assert!(
                    limits.clone().all(|l| about.contains(&format!("`{l}`"))),
                    "{refused}"
                );
                assert!(limits.count() > 0, "{refused}");
                continue;
            }
            let given = help.arguments.iter().map(|a| &*a.name);
            assert!(limits.eq(given), "{name}: {refused}");
            assert_eq!(help.returns_heading(), "Values", "{name}");
            for a in &help.arguments {
                let value = match (&a.default, &*a.takes) {
                    (Some(default), _) => default.as_str(),
                    (_, "`integer`" | "`integer(min = 0)`") => "1",
                    (_, "`double`") => "1.0",
                    (_, "`Array<integer>`") => "[1]",
                    (_, "`Array<double>`") => "[1.0]",
                    (_, "`Array<string>`") => "[\"a\"]",
                    (_, "`string`") => "\"a\"",
                    other => panic!("{name}: {other:?}"),
                };
                let ty = format!("{form}({} = {value})", a.name);
                let read = type_text::parse(&ty, &|_| None);
                assert!(read.is_ok(), "{ty}: {read:?}");
            }
        }
        let operators = Operator::ALL.iter();
        let operators =
            operators.flat_map(|o| [Form::Infix, Form::Prefix].map(|f| r8_spelling(*o, f)));
        for operator in operators.flatten().chain(["|>", "@", "if", "missing"]) {
            let help = of(operator);
            assert!(!help.examples.is_empty(), "{operator}");
            let written = help.examples.iter().any(|e| e.contains(operator));
            assert!(written && help.arguments.is_empty(), "{operator}");
        }
        assert_eq!(of("else").function, "if");
        // A name has one help.
        for help in &helps {
            assert!(
                !session
                    .function_helps()
                    .any(|h| h.function == help.function)
            );
            assert!(!help.about.is_empty() && help.returns.ends_with('.'));
        }
        let error = session.help("integr").expect_err("no help");
        assert!(error.contains("`:help integer`"), "{error}");
    }

    #[test]
    fn a_function_of_a_table_shows_its_call_then_the_pipeline() {
        let has_pipeline = |a: &&About| {
            !a.name.starts_with("read")
                && ![REMOVE, MAP, FILE, DIRECTORY, FORMAT_SHELL, RULE, CALCS].contains(&a.name)
        };
        for a in HELP.iter().filter(has_pipeline) {
            let [call, pipeline] = a.examples;
            let is_of_labs = call.starts_with(&format!("{}(labs", a.name));
            let is_named = ["labs", "trial"].map(|t| call.ends_with(&format!(", data = {t})")));
            assert!(is_of_labs || is_named.contains(&true), "{call}");
            let piped = example(a.name).expect("an example");
            // The second call of a writer writes the file of the first again.
            let piped = match a.name {
                "write" | "write_table" => piped.replace(')', ", overwrite = true)"),
                "inspect" => piped.replace("()", "(head = 3)"),
                _ => piped,
            };
            assert_eq!(pipeline, piped);
        }
        assert_eq!(example("read_table"), None);
    }

    /// Each example of a step's function declares its workflow in r8's one style, and the core
    /// reads each argument that the help names.
    #[test]
    fn the_help_of_a_step_states_what_a_workflow_takes() {
        let mut session = Session::new();
        let mut declares = |text: &str| {
            let ran = session.run(text, &mut crate::Transcript::default());
            ran.unwrap_or_else(|e| panic!("{text}: {:?}", e.error));
        };
        for example in STEP_HELP.iter().flat_map(|a| a.examples) {
            assert_eq!(
                rtemis_r8_lang::format(example)
                    .as_deref()
                    .map(str::trim_end),
                Ok(example)
            );
            declares(example);
        }
        declares(
            "workflow both(reads: File) -> File {
  first = program(
    name = \"a\",
    args = [\"-n\", 5, reads],
    result = {
      bam: output_file(name = \"a.bam\", format = \"bam\", secondary_files = \".bai\"),
      logs: output_directory(name = \"logs\", must_contain = [\"a.log\"]),
    },
    stdin = reads,
    env = {OMP_NUM_THREADS: 4},
    pass_env = \"HF_TOKEN\",
  )
  program(\"sort\", [first.bam], stdout = output_file(\"b\"))
}",
        );
        let names = |f| {
            step_arguments(f)
                .into_iter()
                .map(|a| a.name)
                .collect::<Vec<_>>()
        };
        let of_program = [
            "name", "args", "result", "stdout", "stdin", "env", "pass_env",
        ];
        assert_eq!(names("program"), of_program);
        assert_eq!(names(OUTPUT_FILE), ["name", "format", "secondary_files"]);
        assert_eq!(names(OUTPUT_DIRECTORY), ["name", "must_contain"]);
    }

    #[test]
    fn the_topic_of_the_forms_is_found_by_its_name() {
        let session = Session::new();
        let text = session.help("Syntax").expect("a help").to_string();
        for f in &syntax::FORMS {
            assert!(text.contains(f.form) && text.contains(f.example), "{text}");
        }
        assert_eq!(session.help_topics("synt")[0].0, "syntax");
        assert!(text.trim_end().ends_with(syntax::PARTS_AFTER), "{text}");
        for topic in ["script", "Scripts"] {
            let text = session.help(topic).expect("a help").to_string();
            for p in &syntax::PARTS {
                let lines = p.example.lines().all(|l| text.contains(l));
                assert!(text.contains(p.form) && lines, "{text}");
            }
        }
        assert_eq!(session.help_topics("scr")[0].0, "script");
        let text = session.help("differences").expect("a help").to_string();
        for d in &syntax::DIFFERENCES {
            assert!(text.contains(d.form), "{text}");
        }
        assert_eq!(session.help_topics("diff")[0].0, "differences");
    }

    #[test]
    fn a_topic_without_help_names_the_nearest() {
        let session = Session::new();
        for (topic, expected) in [
            ("fitler", "write `:help filter`"),
            ("meen", "write `:help mean`"),
            ("progam", "write `:help program`"),
            ("arrange", "write `:help sort`"),
            ("group_by", "write `:help summarize` or `:help set`"),
            ("plot", "write `:help draw_scatter`"),
            ("regress", "write `:help` for the functions that have one"),
        ] {
            let text = session.help(topic).expect_err(topic);
            assert!(text.ends_with(expected), "{text}");
        }
    }
}
