/** The indentation of a line as the user begins it, by r8's layout. */

import { type EditorState, type Extension, Transaction } from "@codemirror/state";
import { EditorView } from "@codemirror/view";

/** A line that the user began by Enter, or on which a closing bracket is the first character. */
export type TypedLine = {
  /** The line and the UTF-16 units before the cursor there, from 0. */
  line: number;
  character: number;
  /** What the user typed: the end of a line, or the bracket. */
  typed: string;
  /** The text of the lines before it, without the last end of a line. */
  before: string;
};

/** The time in ms after which an answer comes too late: the user has gone on with the line. */
const PATIENCE = 1000;

/** What the user typed, where the indentation of the line depends on it. */
function typedBy(transaction: Transaction): string | undefined {
  const event = transaction.annotation(Transaction.userEvent);
  let typed: string | undefined;
  transaction.changes.iterChanges((_from, _to, _start, _end, inserted) => {
    const text = inserted.toString();
    if (event === "input" && text.startsWith("\n")) typed = "\n";
    if (event === "input.type" && /^[)\]}]$/.test(text)) typed = text;
  });
  return typed;
}

function lineAtCursor(state: EditorState) {
  const { head, empty } = state.selection.main;
  const line = state.doc.lineAt(head);
  const spaces = /^[ \t]*/.exec(line.text)?.[0].length ?? 0;
  return { head, empty, line, spaces };
}

/**
 * Gives a line its indentation once Enter begins it, or a closing bracket is its first character.
 * `ask` gives the spaces, or `null` where the line stays as it is. Until the answer, and while
 * statements run, the line has the indentation of the line above it.
 */
export function indentAsTyped(ask: (line: TypedLine) => Promise<number | null>): Extension {
  return EditorView.updateListener.of(({ view, state, transactions }) => {
    const typed = transactions.map(typedBy).find((t) => t !== undefined);
    if (typed === undefined || state.selection.ranges.length > 1) return;
    const { head, line } = lineAtCursor(state);
    const character = head - line.from;
    if (line.text.slice(0, character).trim() !== typed.trim()) return;
    const before = state.sliceDoc(0, Math.max(0, line.from - 1));
    const asked = performance.now();
    const take = (indentation: number | null) => {
      if (indentation === null || performance.now() - asked > PATIENCE) return;
      const now = lineAtCursor(view.state);
      const isSame = now.empty && now.line.from === line.from && now.head >= line.from + now.spaces;
      if (!isSame || view.state.sliceDoc(0, before.length) !== before) return;
      if (indentation === now.spaces) return;
      view.dispatch({
        changes: { from: line.from, to: line.from + now.spaces, insert: " ".repeat(indentation) },
        selection: { anchor: now.head - now.spaces + indentation },
        // One undo takes back the line and its indentation.
        userEvent: "input.type",
      });
    };
    // The editor takes no change while it tells of one.
    void ask({ line: line.number - 1, character, typed, before }).then(take, () => {});
  });
}
