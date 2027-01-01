// What the tab of a table and the extension tell each other, and the page of a table that r8
// answers.

/** A range of positions: the first one, and the one after the last. */
export type Range = [from: number, to: number];

/** The decimals of a column of doubles, which a later page takes to keep its form. */
export type Decimals = "each" | number;

/** The question `r8/page`, whose rows and columns r8 cuts to 200 and 50. */
export type Question = {
  output: number;
  rows: Range;
  columns: Range;
  decimals: (Decimals | null)[];
  count_missing: boolean;
  /** Whether r8 plots the distribution of each whole column. */
  distributions: boolean;
};

export type Column = {
  name: string;
  type: string;
  /** The unit, as `mg/L`. A page writes it in parentheses where it shares a line with the
   * name or the type, and without them on a row of its own. */
  unit: string | null;
  /** The zone of a date-time or the count of a factor's levels: `UTC`, `3 levels`. */
  qualifier: string | null;
  description: string | null;
  /** The missing cells of the whole column, where r8 counted them. */
  missing: number | null;
  missing_text: string;
  is_number: boolean;
  /** What its type is, by which the type has its color: `type_number`. */
  role: string;
  decimals?: Decimals;
  /** The plot of the distribution of the whole column: two lines of block characters. */
  plot?: [string, string];
  /** The column's cells stay in r8. */
  sensitive?: boolean;
  /** The cells as r8 prints them, and `null` for a missing one. */
  cells?: (string | null)[];
  /** The whole text of each cell whose printed text is shorter. */
  exact?: (string | null)[];
};

/** The answer to `r8/role_styles`: the CSS declarations of each role on a light and on a dark
 * page. */
export type RoleStyles = Record<string, { light: string; dark: string }>;

/** A text that a condition can go on with: it replaces the characters `at`, and the `closing`
 * half follows the cursor. */
export type Completion = { text: string; at: Range; closing: string; about: string };

/** The answer to `r8/condition`: what the field shows of a text with the cursor at a place, and
 * what a key does there. */
export type Condition = {
  parts: [text: string, part: string][];
  completions: Completion[];
  /** The opening halves that take their closing half along. */
  opens: Record<string, string>;
  /** The closing half that moves the cursor over the same character. */
  over: string | null;
  /** Whether Backspace removes a pair of halves. */
  is_pair: boolean;
};

/** The answer to `r8/page`. */
export type Page = {
  output_id: number;
  /** The type and the size of the whole table: `table, 344 rows × 8 columns`. */
  line: string;
  n_rows: number;
  n_columns: number;
  /** The places of the first row and of the first column of the page in the table, from 0. */
  row_offset: number;
  column_offset: number;
  /** The number of the first row of the page, as r8 prints it. */
  first_row_number: number;
  /** Of an arranged table: the number of its arrangement, whose rows `n_rows` counts, and
   * the number of each row of the page in the table. */
  request?: number;
  numbers?: number[];
  columns: Column[];
};

/** A table to show, and a sentence on it, such as that its name has a new one. That of a file
 * has the statement `reads`, with which a script reads it, and that of a notebook is
 * `ofNotebook`. A host that states neither the
 * colors nor the completions of a condition gives the `plain_filter`: a condition that shows the
 * form of one, or an empty text. A page that a host loads again takes the `arrangement` that it had. */
export type Shown = {
  output: number;
  text: string;
  note: string;
  reads?: string;
  ofNotebook?: true;
  plain_filter?: string;
  arrangement?: Arrangement;
};

/** A column that the rows are sorted by. */
export type Order = { name: string; descending: boolean };

/** The rows that a tab shows of its table: those of `condition`, sorted by `by`. */
export type Arrangement = { condition: string | null; by: Order[] };

/** The arrangement of the number `request`, and what it gave. */
export type Arranged = Arrangement & {
  request: number;
  /** The number of its rows, or `null` where r8 refused it, as `message` states: r8 then
   * filtered nothing, and the rows before it stay. */
  rows: number | null;
  /** The number of the table's rows. */
  total: number;
  /** The number of the rows where the condition is missing, which are not shown. */
  undecided: number;
  message: string;
  /** The statement that gives these rows in a script. */
  statement: string | null;
};

export type ToPage =
  | { show: Shown }
  /** Whether the headers show the distribution of each column. */
  | { distributions: boolean }
  | { note: string }
  | { page: Page | null; id: number }
  | { arranged: Arranged }
  | { styles: RoleStyles }
  | { condition: Condition | null; number: number }
  /** Why the tab has no table, and whether an editor of text shows the file. */
  | { refused: string; isText: boolean };

export type FromPage =
  | { ready: true }
  | { styles: true }
  | { condition: { text: string; cursor: number }; number: number }
  | { ask: Question; id: number }
  /** A table that `is_new` takes what it can of the arrangement of the last one. */
  | { arrange: Arrangement & { request: number; is_new: boolean } }
  | { write: string }
  | { openText: true };
