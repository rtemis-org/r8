// What r8's kernel says of the outputs of a notebook, and what a tab says where no kernel runs.

export const NOT_RUNNING = "The session of this notebook has not started yet. Run the cell that makes the table, and open the viewer again.";
export const ENDED =
  "The rows cannot be filtered or sorted, since the session of this notebook has ended. Run the notebook again, and open the viewer again.";

/** How long an answer takes before the tab says what it waits for, in milliseconds. */
export const PATIENCE = 400;
export const WAITS = "A cell of the notebook is running. This tab shows the rows of its table when that cell has ended.";

/** Of an output that is a table: the name that holds it, or the number of the one that
 * `:view` in a cell of r8 or `labs.view()` in one of Python gave, whose title is `text`. */
export type OfTable = { table?: string; view?: number; text?: string };

/** The title of the table that the output `of` views, where the cell holds `source`. */
export function titleOf(of: OfTable, source: string): string {
  return of.text ?? source.trim().replace(/^:view\s+/, "");
}

/** The text of a cell that asks the session of a notebook of `language` the question `method`,
 * whose output is the answer. A string of JSON is one of Python. */
export function questionOf(language: string, method: string, params: object): string {
  const question = JSON.stringify({ method, params });
  return language === "python"
    ? `__import__("rtemis.r8._viewer", fromlist=["question"]).question(${JSON.stringify(question)})`
    : `:viewer ${question}`;
}

/** What r8 says of the output with VS Code's `metadata`, which holds that of the notebook's
 * file one level down. */
export function tableOf(metadata: Record<string, unknown> | undefined): OfTable | undefined {
  const { metadata: own } = (metadata ?? {}) as { metadata?: { r8?: OfTable } };
  return own?.r8;
}
