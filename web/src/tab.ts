/** The key Tab of the page's editors. */

import { acceptCompletion, completionStatus, startCompletion } from "@codemirror/autocomplete";
import { indentLess, indentMore } from "@codemirror/commands";
import type { EditorView, KeyBinding } from "@codemirror/view";

/** The time between two tries to take a completion, and their count, in all more than the 75 ms
 * for which the editor takes no key for a list that opened. */
const [PAUSE, TRIES] = [25, 12];

/** Takes the chosen completion, as soon as the list that shows takes a key, or opens the list. */
export function completeByTab(view: EditorView): true {
  if (acceptCompletion(view)) return true;
  if (completionStatus(view.state) !== "active") {
    startCompletion(view);
    return true;
  }
  const { doc } = view.state;
  let left = TRIES;
  const again = setInterval(() => {
    left -= 1;
    // A list for another text is not the one that the key was for.
    const isOver = left === 0 || !view.state.doc.eq(doc) || completionStatus(view.state) === null;
    if (isOver || acceptCompletion(view)) clearInterval(again);
  }, PAUSE);
  return true;
}

/** Whether a name, or what an opening bracket, a quote, or a dot begins, stands before the cursor. */
function hasName({ state }: EditorView): boolean {
  const { empty, head } = state.selection.main;
  const { from, text } = state.doc.lineAt(head);
  return empty && /[\p{L}\p{N}_.([{"'`]$/u.test(text.slice(0, head - from));
}

/** Tab in a script: completes what stands before the cursor, and indents where nothing does. */
export const tabInScript: KeyBinding = {
  key: "Tab",
  run: (view) => {
    const completes = completionStatus(view.state) === "active" || hasName(view);
    return completes ? completeByTab(view) : indentMore(view);
  },
  shift: indentLess,
};
