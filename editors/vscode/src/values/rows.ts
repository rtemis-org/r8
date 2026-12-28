// The rows of the view "Values", from what r8 answers.

/** A name of the session, with its line as `:values` prints it. */
export type Value = {
  name: string;
  line: string;
  /** The number of a table's columns, which any other value lacks. */
  n_columns: number | null;
};

/** The answer to `r8/values`. */
export type Values = {
  values: Value[];
  /** What r8 says where no name holds a value. */
  message: string | null;
};

export type Column = { name: string; type: string; unit?: string | null; description?: string | null };

/** The answer to `r8/columns`, with 500 columns at most. */
export type Columns = {
  /** The number of the table's columns, 0 where the name holds no table any more. */
  n_columns: number;
  columns: Column[];
};

/** Asks r8 for the columns of a table from the position `from`. */
export type AskColumns = (name: string, from: number) => Promise<Columns | undefined>;

export type Row = {
  /** Its place in the tree, by which the editor keeps a table open over a change. */
  id: string;
  label: string;
  description?: string;
  tooltip?: string;
  /** Whether the row is a name of the session, which "Remove from Session" removes. */
  isValue?: boolean;
  /** The name of the table that the row opens. */
  opens?: string;
  /** The name of the table of which the row shows more columns. */
  more?: string;
};

/** The columns that a table shows at first, and that each "Show more" adds. */
export const STEP = 500;

export function rowOf({ name, line, n_columns }: Value): Row {
  const row = { id: name, label: name, description: line, tooltip: `${name}: ${line}`, isValue: true };
  return n_columns === null ? row : { ...row, opens: name };
}

/** The rows of the first `limit` columns of the table `name`, and one that shows more. */
export async function columnRows(name: string, limit: number, ask: AskColumns): Promise<Row[]> {
  const shown: Column[] = [];
  let count = 0;
  do {
    const answer = await ask(name, shown.length);
    if (answer === undefined || answer.columns.length === 0) {
      break;
    }
    count = answer.n_columns;
    shown.push(...answer.columns);
  } while (shown.length < Math.min(count, limit));
  const rows: Row[] = shown.map((c, i) => ({
    id: `${name}\n${i}`,
    label: c.name,
    description: c.type,
    tooltip: [`${c.name}: ${c.type}`, c.unit && `Unit: ${c.unit}`, c.description].filter(Boolean).join("\n"),
  }));
  const left = count - shown.length;
  if (left > 0) {
    const all = left.toLocaleString("en-US");
    const label = left > STEP ? `Show ${STEP} more of ${all}` : `Show ${all} more`;
    rows.push({ id: `${name}\nmore`, label, more: name });
  }
  return rows;
}
