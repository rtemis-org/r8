/** The key that interrupts a statement. */

import type { EditorView } from "@codemirror/view";
import { IS_MAC } from "./insert.ts";
import type { Prompt } from "./prompt.ts";

export type InterruptOptions = {
  prompt: Prompt;
  /** The editor of the script, where it stands within the same element. */
  script?: EditorView;
  /** Whether a statement runs. */
  isRunning: () => boolean;
  stop: () => void;
};

/**
 * Makes Ctrl+C within `element` stop the statement that runs, as in a terminal. While none
 * runs, the key empties the prompt that has the focus. Where Ctrl+C copies, on every system but
 * macOS, it copies a selected text and stops nothing.
 */
export function interruptByKey(
  element: HTMLElement,
  { prompt, script, isRunning, stop }: InterruptOptions,
): void {
  element.addEventListener("keydown", (event) => {
    const { key, ctrlKey, metaKey, altKey, shiftKey } = event;
    if (key.toLowerCase() !== "c" || !ctrlKey || metaKey || altKey || shiftKey) return;
    const view = [prompt.view, script].find((v) => v?.hasFocus);
    const isSelected = view
      ? view.state.selection.ranges.some((range) => !range.empty)
      : getSelection()?.isCollapsed === false;
    if (!IS_MAC && isSelected) return;
    if (isRunning()) stop();
    else if (view === prompt.view) prompt.clear();
    else return;
    event.preventDefault();
    // An editor's own key for the copy of a line runs no more.
    event.stopPropagation();
  }, { capture: true });
}
