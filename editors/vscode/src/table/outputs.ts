// What r8's kernel says of the outputs of a notebook, and what a tab says where no kernel runs.

export const NOT_RUNNING = "The session of this notebook has not started yet. Run the cell that makes the table, and open the viewer again.";
export const ENDED =
  "The rows cannot be filtered or sorted, since the session of this notebook has ended. Run the notebook again, and open the viewer again.";

/** Of an output that is a table: the name that holds it, or the number of the one that
 * `:view` gave. */
export type OfTable = { table?: string; view?: number };

/** What r8 says of the output with VS Code's `metadata`, which holds that of the notebook's
 * file one level down. */
export function tableOf(metadata: Record<string, unknown> | undefined): OfTable | undefined {
  const { metadata: own } = (metadata ?? {}) as { metadata?: { r8?: OfTable } };
  return own?.r8;
}
