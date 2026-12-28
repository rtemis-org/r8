/** A change of a script that waits for the user, who accepts or rejects it in the editor. */

import { isolateHistory } from "@codemirror/commands";
import { type EditorState, type Extension, type Range, StateEffect, StateField } from "@codemirror/state";
import { Decoration, type DecorationSet, EditorView, WidgetType } from "@codemirror/view";
import type { CodeSpan } from "./code.ts";

/** A change that another than the user proposes, such as the agent of an app. */
export type ProposedEdit = {
  /** The part of the script that `text` replaces, in UTF-16 units from 0, without the unit at `to`.
   * Without `replaces`, `text` goes after the script, on a line of its own. */
  replaces?: { from: number; to: number };
  text: string;
  /** Why, in one line for the user. */
  reason: string;
};

/** What became of a proposed edit. It is `outdated` once the user edits the part that it replaces, or
 * once another edit takes its place, and where the user typed before the editor could show it. */
export type EditOutcome = "accepted" | "rejected" | "outdated";

type Waiting = ProposedEdit & { parts: CodeSpan[]; decided: (outcome: EditOutcome) => void };

const put = StateEffect.define<Waiting | null>();

/** The suggestion that waits. An edit elsewhere moves it with its part of the script. */
const waiting = StateField.define<Waiting | null>({
  create: () => null,
  update(shown, change) {
    for (const effect of change.effects) if (effect.is(put)) return effect.value;
    if (!shown?.replaces || !change.docChanged) return shown;
    const { from, to } = shown.replaces;
    if (change.changes.touchesRange(from, to)) return null;
    return { ...shown, replaces: { from: change.changes.mapPos(from, 1), to: change.changes.mapPos(to, -1) } };
  },
  provide: (field) => EditorView.decorations.compute([field, "doc"], (state) => decorated(state, state.field(field))),
});

function decorated(state: EditorState, shown: Waiting | null): DecorationSet {
  if (!shown) return Decoration.none;
  const { from, to } = shown.replaces ?? { from: state.doc.length, to: state.doc.length };
  const all: Range<Decoration>[] = [];
  if (from < to) all.push(Decoration.mark({ class: "r8-replaced" }).range(from, to));
  const place = state.doc.lineAt(to).to;
  all.push(Decoration.widget({ widget: new SuggestionWidget(shown), side: 1, block: true }).range(place));
  return Decoration.set(all, true);
}

class SuggestionWidget extends WidgetType {
  readonly #shown: Waiting;

  constructor(shown: Waiting) {
    super();
    this.#shown = shown;
  }

  override eq(other: SuggestionWidget): boolean {
    return other.#shown.decided === this.#shown.decided;
  }

  override toDOM(view: EditorView): HTMLElement {
    const { parts, reason } = this.#shown;
    const made = document.createElement("div");
    made.className = "r8-suggestion";
    made.setAttribute("role", "group");
    made.setAttribute("aria-label", "Suggested change");
    const add = <Name extends "pre" | "p" | "button">(name: Name, text: string) => {
      const element = document.createElement(name);
      element.textContent = text;
      made.append(element);
      return element;
    };
    if (parts.length > 0) {
      const code = add("pre", "");
      for (const [text, kind] of parts) {
        const part = document.createElement("span");
        if (kind) part.className = `r8-code-${kind}`;
        part.textContent = text;
        code.append(part);
      }
    }
    add("p", reason);
    add("button", "Accept").onclick = () => decide(view, "accepted");
    add("button", "Reject").onclick = () => decide(view, "rejected");
    return made;
  }

  override ignoreEvent(): boolean {
    return true;
  }
}

/** Ends the suggestion that waits. An accepted one changes the script as one step of undo, and
 * nothing runs. */
function decide(view: EditorView, outcome: "accepted" | "rejected"): void {
  const shown = view.state.field(waiting);
  if (!shown) return;
  const { doc } = view.state;
  const effects = put.of(null);
  if (outcome === "rejected") view.dispatch({ effects });
  else {
    const isAfterText = !shown.replaces && doc.line(doc.lines).length > 0;
    const from = shown.replaces?.from ?? doc.length;
    const insert = isAfterText ? `\n${shown.text}` : shown.text;
    view.dispatch({
      changes: { from, to: shown.replaces?.to ?? from, insert },
      selection: { anchor: from + insert.length },
      annotations: isolateHistory.of("full"),
      effects,
      userEvent: "input.suggestion",
    });
  }
  view.focus();
  shown.decided(outcome);
}

/** Lets an editor show suggestions. */
export const suggestions: Extension = [
  waiting,
  EditorView.updateListener.of(({ startState, state, transactions }) => {
    const before = startState.field(waiting);
    const after = state.field(waiting);
    const isDecided = transactions.some((t) => t.effects.some((e) => e.is(put) && e.value === null));
    if (before && !isDecided && before.decided !== after?.decided) before.decided("outdated");
  }),
];

/** Shows `suggestion` in place of the one that waits, and calls `decided` once. */
export function propose(view: EditorView, suggestion: ProposedEdit, parts: CodeSpan[], decided: Waiting["decided"]): void {
  const effects: StateEffect<unknown>[] = [put.of({ ...suggestion, parts, decided })];
  // The place of a user who types stays.
  const place = suggestion.replaces?.from ?? view.state.doc.length;
  if (!view.hasFocus) effects.push(EditorView.scrollIntoView(place, { y: "center" }));
  view.dispatch({ effects });
}
