/** The lines of `///`, which say why a statement is in the script, as sentences with a line beside
 * them. The line of the cursor shows its text. */

import { type EditorState, type Extension, type Range, StateEffect, StateField } from "@codemirror/state";
import { Decoration, type DecorationSet, EditorView, ViewPlugin, type ViewUpdate } from "@codemirror/view";

/** Shows the lines at these places as sentences, and no other. */
export const setRationales = StateEffect.define<number[]>();

const places = StateField.define<number[]>({
  create: () => [],
  update(shown, change) {
    const given = change.effects.find((e) => e.is(setRationales));
    if (given) return given.value;
    return change.docChanged ? shown.map((at) => change.changes.mapPos(at, 1)) : shown;
  },
});

const sentence = Decoration.line({ class: "r8-rationale" });
const hidden = Decoration.replace({});

function drawn(state: EditorState, hasFocus: boolean): DecorationSet {
  const cursor = hasFocus ? state.doc.lineAt(state.selection.main.head).number : 0;
  const all: Range<Decoration>[] = [];
  for (const at of new Set(state.field(places).map((at) => state.doc.lineAt(at).from))) {
    const { number, text } = state.doc.lineAt(at);
    const mark = /^\s*(\/\/\/[ \t]*)\S/.exec(text)?.[1];
    if (!mark || number === cursor) continue;
    const from = at + text.indexOf(mark);
    all.push(sentence.range(at), hidden.range(from, from + mark.length));
  }
  return Decoration.set(all, true);
}

class Sentences {
  drawn: DecorationSet;
  /** Whether a button of the mouse is down. The text then stays in its place, so that a click that
   * moves by a pixel selects nothing. */
  isPressed = false;
  readonly #release: () => void;
  readonly #view: EditorView;

  constructor(view: EditorView) {
    this.#view = view;
    this.drawn = drawn(view.state, view.hasFocus);
    this.#release = () => {
      if (!this.isPressed) return;
      this.isPressed = false;
      view.dispatch({});
    };
    window.addEventListener("mouseup", this.#release);
  }

  update(change: ViewUpdate): void {
    if (this.isPressed && !change.docChanged) return;
    this.drawn = drawn(change.state, this.#view.hasFocus);
  }

  destroy(): void {
    window.removeEventListener("mouseup", this.#release);
  }
}

const sentences = ViewPlugin.fromClass(Sentences, {
  decorations: (plugin) => plugin.drawn,
  eventObservers: {
    mousedown() {
      this.isPressed = true;
    },
  },
});

export const rationales: Extension = [places, sentences];
