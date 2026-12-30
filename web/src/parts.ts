/** The blocks `metadata` and `args` of a script, which a page can show beside the text in place of
 * their lines. The text keeps the lines, and the others keep their numbers. */

import { EditorSelection, EditorState, type Extension, StateEffect, StateField, type Text } from "@codemirror/state";
import { Decoration, type DecorationSet, EditorView } from "@codemirror/view";
import type { Range } from "./documents.ts";

/** A value of a field of `metadata`. */
export type MetadataValue = string | number | boolean | MetadataValue[] | { [name: string]: MetadataValue };

/** An argument that a run of the script takes, of its block `args`. */
export type ScriptArgument = {
  name: string;
  /** `null` for a type that no argument takes, which has a diagnostic. */
  type: string | null;
  is_required: boolean;
  /** What the argument is. */
  description: string | null;
  unit: string | null;
  /** The text of its lines of `///`: why the script takes it. */
  rationale: string | null;
};

/** The parts of a script beside its statements. A block is `null` where the script has none, and
 * its content is `null` where it has an error. */
export type ScriptParts = {
  metadata: { range: Range; fields: Record<string, MetadataValue> | null } | null;
  /** `default` is the text of the default. */
  arguments: { range: Range; arguments: (ScriptArgument & { default: string | null })[] | null } | null;
  /** Every field that `metadata` takes, with what it means. */
  metadata_fields: { name: string; description: string }[];
};

/** A part of the text, whole lines from the start of the first to the end of the last. */
type Lines = { from: number; to: number };

/** Folds the lines of these places, and of no other. Each has the empty lines after it. */
export const setFolded = StateEffect.define<Lines[]>();

/** The whole lines of the blocks at `places`, with the empty lines after each. The last line of the
 * text stays, so that the cursor has a place. */
export function linesOf(doc: Text, places: Lines[]): Lines[] {
  const found: Lines[] = [];
  for (const place of places) {
    const from = doc.lineAt(place.from).from;
    let last = doc.lineAt(place.to);
    while (last.number < doc.lines - 1 && doc.line(last.number + 1).text.trim() === "") last = doc.line(last.number + 1);
    if (last.number === doc.lines) continue;
    const before = found.at(-1);
    if (before && before.to + 1 >= from) before.to = last.to;
    else found.push({ from, to: last.to });
  }
  return found;
}

const hidden = Decoration.replace({ block: true });

const folded = StateField.define<DecorationSet>({
  create: () => Decoration.none,
  update(shown, change) {
    const given = change.effects.find((e) => e.is(setFolded));
    // The lines of a fold can be deleted, with the end of the last one.
    if (!given) {
      const { length } = change.newDoc;
      return shown.map(change.changes).update({ filter: (from, to) => from < to && to < length });
    }
    return Decoration.set(linesOf(change.newDoc, given.value).map(({ from, to }) => hidden.range(from, to)));
  },
  provide: (field) => [
    EditorView.decorations.from(field),
    EditorView.atomicRanges.of((view) => view.state.field(field)),
  ],
});

/** The folded lines that hold `at`. */
function foldAt(state: EditorState, at: number): Lines | undefined {
  let found: Lines | undefined;
  state.field(folded).between(at, at, (from, to) => {
    found = { from, to };
  });
  return found;
}

/** Whether a change of `state` from `from` to `to` takes a part of folded lines, or the end of the
 * last one. */
function takesFolded(state: EditorState, from: number, to: number): boolean {
  let takes = false;
  state.field(folded).between(from, to, (start, end) => {
    takes ||= from <= end && to > start;
  });
  return takes;
}

/** Keeps a key such as Backspace, and the key that moves a line, from folded lines beside the
 * cursor. */
const guard = EditorState.transactionFilter.of((change) => {
  const { startState: state } = change;
  const isOfKey = change.isUserEvent("delete") || change.isUserEvent("move");
  if (!isOfKey || !change.docChanged || !state.selection.main.empty) return change;
  let takes = false;
  change.changes.iterChangedRanges((from, to) => (takes ||= takesFolded(state, from, to)));
  return takes ? [] : change;
});

/** Gives folded lines the empty line at their end back. CodeMirror reads the page's text again after some
 * inputs, such as a dictated text with a line break, and then loses the last break of a replaced range
 * that ends with an empty line. */
const kept = EditorState.transactionFilter.of((change) => {
  const { startState: state } = change;
  if (!change.isUserEvent("input") || !change.docChanged || !state.selection.main.empty) return change;
  let takes = false;
  change.changes.iterChangedRanges((from, to) => (takes ||= takesFolded(state, from, to)));
  if (!takes) return change;
  const old = state.doc.toString();
  let text = change.newDoc.toString();
  let lost = 0;
  state.field(folded).between(0, old.length, (_, end) => {
    const isLost = old[end - 1] === "\n" && text.startsWith(old.slice(0, end)) && text[end] !== "\n";
    if (isLost) text = `${text.slice(0, end)}\n${text.slice(end)}`;
    lost += Number(isLost);
  });
  if (lost === 0) return change;
  const most = Math.min(old.length, text.length);
  let [from, after] = [0, 0];
  while (from < most && old[from] === text[from]) from++;
  while (after < most - from && old.at(-1 - after) === text.at(-1 - after)) after++;
  return {
    changes: { from, to: old.length - after, insert: text.slice(from, text.length - after) },
    selection: { anchor: change.newSelection.main.head + lost },
    userEvent: "input.type",
    scrollIntoView: true,
  };
});

/** Keeps a cursor out of folded lines: it stands on the first line after them. A selected text can
 * hold them, as that of the whole script does, and is copied and deleted with them. The browser gives
 * a selection that begins with them back from the first line after them, which is no change of it. */
const selection = EditorState.transactionFilter.of((change) => {
  if (!change.selection && !change.effects.some((e) => e.is(setFolded))) return change;
  const { anchor, head, empty } = change.newSelection.main;
  const before = change.startState.selection.main;
  if (empty) {
    const fold = foldAt(change.state, head);
    return fold ? [change, { selection: EditorSelection.cursor(fold.to + 1), sequential: true }] : change;
  }
  const fold = foldAt(change.startState, before.anchor);
  const isSame = !change.docChanged && head === before.head && anchor === (fold?.to ?? -2) + 1;
  return isSame && !before.empty ? [change, { selection: before }] : change;
});

export const blocks: Extension = [folded, guard, kept, selection];
