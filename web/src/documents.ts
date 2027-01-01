/**
 * The documents that r8 gives a page. A reader skips a `kind` that it does not know. A member whose
 * name ends in `_index` or `_offset` counts from 0, and one that ends in `_number` from 1.
 */

import type { ArrayPlace, Expression } from "./table.ts";

/** A part of a line, and its role in it, such as `column_name`. */
export type Span = [text: string, role: string];
/** A line, from 0, and the UTF-16 units before a place there. */
export type Place = { line: number; character: number };
export type Range = { start: Place; end: Place };

/** A column of a page of a table. */
export type PageColumn = {
  name: string;
  type: string;
  role: string;
  /** The unit, as `mg/L`. A page writes it in parentheses where it shares a line with the
   * name or the type, and without them on a row of its own. */
  unit: string | null;
  /** The zone of a date-time or the count of a factor's levels: `UTC`, `3 levels`. */
  qualifier: string | null;
  description: string | null;
  /** The missing cells of the whole column; `null` where r8 has not counted them. */
  missing: number | null;
  missing_text: string;
  is_number: boolean;
  /** The decimals of the cells of a column of doubles, or `each` where each has its own. */
  decimals?: number | "each";
  /**
   * The two lines of the plot of the column's distribution, in a font of one width; none where
   * tables print without plots.
   */
  plot?: string[];
  /** The cells as r8 prints them, `null` for a missing one; none in a sensitive column. */
  cells?: (string | null)[];
  /** The whole value of a cell whose print rounds or escapes it. */
  exact?: (string | null)[];
  sensitive?: true;
};

/** A page of the table of an output. */
export type TableDocument = {
  kind: "table";
  /** The output that the table is, for `Session.page()` and `Session.release()`. */
  output_id: number;
  /** The place of the statement in the text that ran, from 0, as in every document that has it. */
  statement_index?: number;
  header: Span[];
  n_rows: number;
  n_columns: number;
  /** The place of the page's first row in the table, from 0. */
  row_offset: number;
  /** The place of the page's first column in the table, from 0. */
  column_offset: number;
  /** The number that r8 prints for the page's first row, from 1. */
  first_row_number: number;
  missing_word: string;
  columns: PageColumn[];
  rules: Span[][];
  /** Of the output of a statement: the whole table as r8's prompt prints it, in lines of 80
   * characters, which `Session.layout()` gives in another width. */
  lines?: Span[][];
};

/** The help of a topic, empty for the overview, and its line for a page that shows it elsewhere. */
export type HelpDocument = { kind: "help"; topic: string; title: string; lines: Span[][] };

/** What the name of a function gives alone on a line: the first line of the help of `topic`. */
export type TitleDocument = Omit<HelpDocument, "kind"> & { kind: "title"; statement_index?: number };

/**
 * What r8's prompt prints as it starts: the logo in lines of at most `width` characters, whose
 * columns go from the first of `colors` to the second, and the lines that stand beside it from
 * its second line on.
 */
export type BannerDocument = {
  kind: "banner";
  logo: string[];
  width: number;
  colors: [first: string, last: string];
  lines: Span[][];
};

/** A value, a binding, a message, or an error, in its lines. */
export type TextDocument = {
  kind: "value" | "binding" | "message" | "error";
  statement_index?: number;
  severity?: "error" | "warning" | "info";
  /** The code of a message, such as `unknown_column`. */
  code?: string;
  /** The sentence that names what a message is about. */
  headline?: string;
  lines: Span[][];
  /** The place of an error in the text that ran. */
  at?: Range;
  correction?: { at: Range; new: string } | null;
  /**
   * The rows in which an expression of a typed function has no value: why the first of them
   * has none, such as "a string that is not a number", its number, from 1, and their count.
   */
  rows_without_value?: { reason: string; first_row_number: number; n_rows: number };
  /** The rows in which the condition of a filter is missing. */
  rows_undecided?: { first_row_number: number; n_rows: number };
  /** The entry of a recipe that r8 refuses, by its position from 0. */
  entry?: number;
  /** The session started over, by `:reset`: `reads` counts the statements after it from 0. */
  is_reset?: true;
};

/** A chart: the line that r8 prints for it, and its document, the text of the JSON that `@rtemis/draw` takes. */
export type ChartDocument = {
  kind: "chart";
  statement_index?: number;
  lines: Span[][];
  chart_json: string;
};

/** The start of a statement, the first document that it gives, with its place in the text. */
export type StartedDocument = { kind: "started"; statement_index: number; at: Range };

/** The type of a value, such as `table`, with its size or the value itself as the `detail`, such as
 * `344 × 8`. The detail is empty where the type says all. */
export type TypeLabel = { type: string; detail: string };

/** The end of a statement, the last document that it gives. */
export type EndedDocument = {
  kind: "ended";
  statement_index: number;
  /**
   * `interrupted` where `Session.interrupt()` ended the statement, and `lost` where the statement
   * ended r8 itself, which then started again.
   */
  state: "value" | "failed" | "interrupted" | "fault" | "lost";
  lines?: Span[][];
  at?: Range;
  /** The names that the statement bound: that of each argument for the block `args`. */
  names?: string[];
  /** The place of the statement in r8's log, from 0: of the last argument of the block `args`, each of
   * which has a place, and `null` for the block `metadata`, which has none. */
  log_index?: number | null;
  reads?: number[];
  /** The type of the value that the statement gave or bound; `null` where it gave none, and for a block. */
  type_label?: TypeLabel | null;
  /** For a statement that drew a chart, the statements that draw it in a new session. */
  code?: string;
};

export type CompletionsDocument = {
  kind: "completions";
  /**
   * `text` takes the place `at`, with the cursor after it, and then comes `closing`: the closing
   * half of a bracket or a quote that `text` opens, or an empty text.
   */
  completions: { text: string; at: Range; closing: string; about: string }[];
};

export type CallHelpDocument = {
  kind: "call_help";
  function: string | null;
  about?: string;
  arguments?: { name: string; about: string }[];
  active?: number | null;
};

/** Whether a text is whole, or goes on in a further line. */
export type IsCompleteDocument = {
  kind: "is_complete";
  is_complete: boolean;
  /** The spaces that a line after the text begins with, `null` within a passage of prose. */
  indentation: number | null;
};

export type ValuesDocument = {
  kind: "values";
  /** Each name with its value in one line, and the number of columns of a table. */
  values: { name: string; line: string; n_columns: number | null }[];
  message: string | null;
};

/** A column without its cells. */
export type SummaryColumn = {
  name: string;
  type: string;
  unit: string | null;
  description: string | null;
  /** Whether r8 withholds its cells; stated for a table that a page holds. */
  sensitive?: boolean;
};

export type ColumnsDocument = {
  kind: "columns";
  /** The number of all columns of the table, of which `columns` holds those asked for. */
  n_columns: number;
  columns: SummaryColumn[];
};

/** A message that a call gives beside its result. */
export type Diagnosis = TextDocument & { kind: "message" };

/** How a CSV or TSV file separates its cells, and whether its first line is the header. */
export type TextForm = { delimiter: string; header: boolean };

/** The number of a table that a typed function made. */
export type TableMadeDocument = {
  kind: "table_made";
  table: number;
  n_rows: number;
  n_columns: number;
  messages: Diagnosis[];
  text_form?: TextForm;
};

/** The cells of a group of rows of a column, by the bins or the levels of the column. */
export type GroupCounts = {
  n_rows: number;
  missing: number;
  nan: number;
  negative_infinite: number;
  positive_infinite: number;
  counts: number[];
};

/**
 * An edge of a bin: its exact text, and its number: days since 1970-01-01 of a date, and
 * microseconds of the civil reading of a date-time in the zone of its column.
 */
export type BinEdge = { text: string; value: number };

/** The counts of the cells of a column. */
export type ColumnDistribution = {
  name: string;
  missing: number;
  /**
   * The missing cells of the rows that the condition chose; `null` without a condition, and for a
   * sensitive column.
   */
  missing_in_subgroup: number | null;
} & (
  | ((
      | { bins: { lower: BinEdge; upper: BinEdge; label: string }[] }
      /** The last count is that of the `n_other_levels` other levels, where there are any. */
      | { levels: string[]; n_other_levels: number }
    ) & { all_rows: GroupCounts; subgroup: GroupCounts | null })
  /**
   * Why the column has no counts: it is sensitive, its type has neither numbers nor levels, or a
   * cell of it holds no value of its type.
   */
  | { no_distribution: "sensitive" | "unsupported_type" | "invalid_cell" }
);

/** The counts of columns over `n_rows` rows, and over the `n_subgroup_rows` that a condition chose. */
export type DistributionsDocument = {
  kind: "distributions";
  n_rows: number;
  n_subgroup_rows: number | null;
  columns: ColumnDistribution[];
};

/** The columns of a file that r8 does not read, each with the reason, such as `lists or records`. */
export type UnreadColumnsDocument = {
  kind: "unread_columns";
  columns: { name: string; reason: string }[];
};

/**
 * An entry of the recipe of a view: an operation, and the text of its arguments in r8 without
 * the table, `{ op: "sort", r8: "crp, descending = crp" }`.
 */
export type RecipeEntry = { op: "filter" | "sort" | "select"; r8: string };

export type RecipeDocument = { kind: "recipe"; recipe: RecipeEntry[] };

/** An end of a range, which `exclusive` leaves out of it, as in `age > 40`. */
export type RangeEnd = { value: Expression; exclusive?: true };

/**
 * The form of a condition on one column, as a filter panel sets it. An integer among its values
 * is `{ $integer: 40 }`.
 */
export type ConditionForm = { column: string } & (
  /** At least one of the two ends. */
  | { kind: "range"; least?: RangeEnd; greatest?: RangeEnd }
  | { kind: "equals"; value: Expression }
  /** `is_missing(site)` lists no value. */
  | { kind: "in"; values: Expression[]; is_negated: boolean; or_missing: boolean }
  | { kind: "present" }
  /** The characters of `string` as they are written, in lowercase where `ignores_case` holds. */
  | { kind: "contains"; string: string; ignores_case: boolean }
  /** `text` is what the pattern searches where it is computed from the cell. */
  | { kind: "matches"; pattern: string; text?: Expression }
);

/** What an entry of a recipe reads. */
export type RecipeCall = {
  kind: "recipe_call";
  /** The columns that it names, those that `each()` excludes among them. */
  reads: string[];
  /** Whether `each()` reads others, which the table decides. */
  reads_by_type: boolean;
  /** The form of the condition of a filter, and `null` for one that has none. */
  condition: ConditionForm | null;
  /** The columns of a sort, the first foremost, and those of them in descending order. */
  order: { by: string[]; descending: string[] } | null;
  /**
   * The columns that a selection names, which come first, and `exclude` where every other column
   * but those follows. `null` for another selection, such as `each(base_type = "double")`.
   */
  selection: { columns: string[]; exclude: string[] | null } | null;
};

/** What each entry of a recipe reads, or its refusal, of the kind `error`. */
export type RecipeCallsDocument = {
  kind: "recipe_calls";
  entries: (RecipeCall | (Omit<TextDocument, "kind"> & { kind: "error" }))[];
};

/** The text of a condition in r8. */
export type ConditionTextDocument = { kind: "condition_text"; text: string };

/** The hash of the content of a table, `sha256:` and 64 digits. */
export type HashDocument = { kind: "hash"; hash: string };

/** The end of a write of a file, and what it states beside it. */
export type WrittenDocument = { kind: "written"; messages: Diagnosis[] };

/** Where the cells of columns stand in the bytes beside the document. */
export type ArraysDocument = { kind: "arrays"; n_rows: number; columns: ArrayPlace[] };

/** The factors of a table with their levels, without a sensitive column. */
export type LevelsDocument = {
  kind: "levels";
  columns: { name: string; levels: string[]; is_ordered: boolean }[];
};

/** The CSS declarations of a style on a light and on a dark page, such as `color:#006BB9`. */
export type RoleStyle = { light: string; dark: string };

/** The style of each role that has one, by the names that spans and columns state. */
export type RoleStylesDocument = { kind: "role_styles"; styles: Record<string, RoleStyle> };

export type LogDocument = {
  kind: "log";
  entries: { text: string; name: string | null; reads: number[] }[];
  message: string | null;
};

/** The table of `:view`, for `Session.viewer()`. A page without viewers shows the `lines`. */
export type ViewDocument = {
  kind: "view";
  output: number;
  /** What `:view` names: `labs`, or another expression. */
  text: string;
  lines: Span[][];
};

/** The answer to a question of a viewer, `null` for none. */
export type ViewerAnswerDocument = { kind: "viewer_answer"; answer: unknown };

export type OutputDocument =
  | TableDocument
  | ViewDocument
  | ViewerAnswerDocument
  | TextDocument
  | BannerDocument
  | HelpDocument
  | TitleDocument
  | ChartDocument
  | StartedDocument
  | EndedDocument
  | CompletionsDocument
  | CallHelpDocument
  | IsCompleteDocument
  | ValuesDocument
  | ColumnsDocument
  | LevelsDocument
  | TableMadeDocument
  | ArraysDocument
  | WrittenDocument
  | HashDocument
  | UnreadColumnsDocument
  | RecipeDocument
  | RecipeCallsDocument
  | ConditionTextDocument
  | DistributionsDocument
  | RoleStylesDocument
  | LogDocument;
