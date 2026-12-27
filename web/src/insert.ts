/** The keys that write a mark of a script or a pipe, at the prompt and in a script. */

import type { KeyBinding } from "@codemirror/view";

export const IS_MAC = /Mac|iP(hone|ad|od)/.test(navigator.platform);

/** The text before and after the cursor for each key, by its code: 2 and 3, and M. The character
 * of the key is another one, as Option with M gives "µ" on macOS. */
const TEXTS: Record<number, [before: string, after: string]> = {
  50: ["# ", " ----"],
  51: ["# %% ", ""],
  77: [" |> ", ""],
};

/** Whether the modifiers are Cmd and Option on macOS, and Ctrl and Alt elsewhere. AltGr gives
 * Ctrl and Alt too on Windows, where it types a character, such as "³" on a German layout. */
function isOurs(event: KeyboardEvent): boolean {
  const { altKey, ctrlKey, metaKey, shiftKey } = event;
  if (!altKey || shiftKey || event.getModifierState("AltGraph")) return false;
  return IS_MAC ? metaKey && !ctrlKey : ctrlKey && !metaKey;
}

/**
 * With Cmd and Option on macOS, and Ctrl and Alt elsewhere: 2 writes `# ` and ` ----` around the
 * cursor, a section; 3 writes `# %% `, a cell; and M writes ` |> `.
 */
export const insertKeys: KeyBinding = {
  any: (view, event) => {
    const texts = isOurs(event) && TEXTS[event.keyCode];
    if (!texts) return false;
    const [written, after] = texts;
    const { from, to } = view.state.selection.main;
    const hasSpace = /\s/.test(view.state.sliceDoc(Math.max(0, from - 1), from));
    const before = hasSpace ? written.trimStart() : written;
    view.dispatch({
      changes: { from, to, insert: before + after },
      selection: { anchor: from + before.length },
      userEvent: "input",
      scrollIntoView: true,
    });
    return true;
  },
};
