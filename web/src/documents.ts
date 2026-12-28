/** The documents that r8 gives a page. A reader skips a `kind` that it does not know. */

import type { ArrayPlace } from "./table.ts";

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
  output: number;
  statement?: number;
  header: Span[];
  rows: number;
  columns: number;
  first_row: number;
  first_column: number;
  /** The number that r8 prints for the page's first row, which `first_row` counts from 0. */
  first_number: number;
  missing_word: string;
  page: PageColumn[];
  rules: Span[][];
};

/** The help of a topic, empty for the overview, and its line for a page that shows it elsewhere. */
export type HelpDocument = { kind: "help"; topic: string; title: string; lines: Span[][] };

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
  statement?: number;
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
   * has none, such as "a text that is not a number", its number, from 1, and their count.
   */
  no_value?: { reason: string; first_row: number; rows: number };
  /** The session started over, by `:reset`: `reads` counts the statements after it from 0. */
  is_reset?: true;
};

/** A chart: the line that r8 prints for it, and its document, the JSON that `@rtemis/draw` takes. */
export type ChartDocument = {
  kind: "chart";
  statement?: number;
  lines: Span[][];
  chart: string;
};

/** The start of a statement, the first document that it gives, with its place in the text. */
export type StartedDocument = { kind: "started"; statement: number; at: Range };

/** The end of a statement, the last document that it gives. */
export type EndedDocument = {
  kind: "ended";
  statement: number;
  /** `lost` where the statement ended r8 itself, which then started again. */
  state: "value" | "failed" | "stopped" | "fault" | "lost";
  lines?: Span[][];
  at?: Range;
  name?: string | null;
  position?: number;
  reads?: number[];
  /** The table that the statement gave or bound, in one line: `table, 344 rows × 8 columns`. */
  table?: string | null;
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
};

export type ValuesDocument = {
  kind: "values";
  values: { name: string; line: string; columns: number | null }[];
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
  count: number;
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
  rows: number;
  columns: number;
  messages: Diagnosis[];
  text_form?: TextForm;
};

/** The cells of a group of rows of a column, by the bins or the levels of the column. */
export type GroupCounts = {
  rows: number;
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
  /** The missing cells of the rows chosen by `among`, `null` without it and for a sensitive column. */
  missing_among: number | null;
} & (
  | ((
      | { bins: { lower: BinEdge; upper: BinEdge; label: string }[] }
      /** The last count is that of the `merged` other levels, where there are any. */
      | { levels: string[]; merged: number }
    ) & { every_row: GroupCounts; among: GroupCounts | null })
  /** Why the column has no counts: it is sensitive, or its type has neither numbers nor levels. */
  | { without: "sensitive" | "type" | "unread" }
);

/** The counts of columns over `rows` rows, and over the `among` of them that a condition chose. */
export type DistributionsDocument = {
  kind: "distributions";
  rows: number;
  among: number | null;
  columns: ColumnDistribution[];
};

/** The columns of a file that r8 does not read, each with the reason, such as `lists or records`. */
export type UnreadColumnsDocument = {
  kind: "unread_columns";
  columns: { name: string; reason: string }[];
};

/** The hash of the content of a table, `sha256:` and 64 digits. */
export type HashDocument = { kind: "hash"; hash: string };

/** The end of a write of a file, and what it states beside it. */
export type WrittenDocument = { kind: "written"; messages: Diagnosis[] };

/** Where the cells of columns stand in the bytes beside the document. */
export type ArraysDocument = { kind: "arrays"; rows: number; columns: ArrayPlace[] };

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

export type OutputDocument =
  | TableDocument
  | TextDocument
  | BannerDocument
  | HelpDocument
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
  | DistributionsDocument
  | RoleStylesDocument
  | LogDocument;
