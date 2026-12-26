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
};

export type Column = {
  name: string;
  type: string;
  qualifier: string | null;
  description: string | null;
  /** The missing cells of the whole column, where r8 counted them. */
  missing: number | null;
  missing_text: string;
  is_number: boolean;
  decimals?: Decimals;
  /** The column's cells stay in r8. */
  sensitive?: boolean;
  /** The cells as r8 prints them, and `null` for a missing one. */
  cells?: (string | null)[];
  /** The whole text of each cell whose printed text is shorter. */
  exact?: (string | null)[];
};

/** The answer to `r8/page`. */
export type Page = {
  output: number;
  header: [text: string, role: string][];
  rows: number;
  columns: number;
  first_row: number;
  first_column: number;
  /** The number of the first row of the page, as r8 prints it. */
  first_number: number;
  page: Column[];
};

/** A table to show, and a sentence on it, such as that its name has a new one. */
export type Shown = { output: number; text: string; note: string };

export type ToPage = { show: Shown } | { note: string } | { page: Page | null; id: number };

export type FromPage = { ready: true } | { ask: Question; id: number };
