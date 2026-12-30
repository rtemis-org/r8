/** The names of tables in a code, which a click opens in a viewer. */

import { type Extension, Prec, StateEffect, StateField } from "@codemirror/state";
import { Decoration, type DecorationSet, EditorView, ViewPlugin } from "@codemirror/view";
import { IS_MAC } from "./insert.ts";
import { marks } from "./look.ts";

/** The tables that a click on their names opens. */
export type TableLinks = {
  /** Whether `name` holds a table of the session. */
  has: (name: string) => boolean;
  open: (name: string) => void;
};

type Place = { from: number; to: number; name: string };

const setLink = StateEffect.define<Place | null>();
const link = Decoration.mark({ class: "r8-link" });
const links = StateField.define<DecorationSet>({
  create: () => Decoration.none,
  update(shown, { effects, docChanged }) {
    const given = effects.find((e) => e.is(setLink));
    if (given) return given.value ? Decoration.set(link.range(given.value.from, given.value.to)) : Decoration.none;
    return docChanged ? Decoration.none : shown;
  },
  provide: (field) => EditorView.decorations.from(field),
});

const NAME = /`[^`]+`|[\p{L}_][\p{L}\p{N}_.]*/gu;
const isHeld = ({ metaKey, ctrlKey }: MouseEvent | KeyboardEvent) => (IS_MAC ? metaKey && !ctrlKey : ctrlKey && !metaKey);

/** The name of a table at a point of the page. The word of a comment, a string, an argument, or a
 * function is none. */
function tableAt(view: EditorView, point: { x: number; y: number }, { has }: TableLinks): Place | null {
  const at = view.posAtCoords(point);
  if (at === null) return null;
  const line = view.state.doc.lineAt(at);
  const found = [...line.text.matchAll(NAME)].find((m) => m.index <= at - line.from && at - line.from <= m.index + m[0].length);
  if (!found) return null;
  const [from, name] = [line.from + found.index, found[0].replaceAll("`", "")];
  const to = from + found[0].length;
  // Beside the end of a line, the nearest place is still that of its last character.
  const [start, end] = [view.coordsAtPos(from), view.coordsAtPos(to)];
  if (start && end && start.top === end.top && (point.x < start.left || point.x > end.right)) return null;
  let isName = has(name);
  view.state.field(marks).between(from + 1, to, (_from, _to, { spec }) => {
    if (spec.class !== "r8-code-name") isName = false;
  });
  return isName ? { from, to, name } : null;
}

/**
 * Opens the table whose name the user clicks with Cmd on macOS, and with Ctrl elsewhere. While the key
 * is held, the name under the pointer is underlined. A click on any other place has the editor's own
 * effect.
 */
export function tableLinks(tables: TableLinks): Extension {
  const follow = ViewPlugin.define((view) => {
    let point: { x: number; y: number } | undefined;
    let shown: Place | null = null;
    const show = (next: Place | null) => {
      if (next?.from === shown?.from && next?.to === shown?.to) return;
      shown = next;
      view.dispatch({ effects: setLink.of(next) });
    };
    const move = (event: MouseEvent) => {
      point = { x: event.clientX, y: event.clientY };
      show(isHeld(event) ? tableAt(view, point, tables) : null);
    };
    const key = (event: KeyboardEvent) => show(point && isHeld(event) ? tableAt(view, point, tables) : null);
    const leave = () => {
      point = undefined;
      show(null);
    };
    view.dom.addEventListener("mousemove", move);
    view.dom.addEventListener("mouseleave", leave);
    addEventListener("keydown", key);
    addEventListener("keyup", key);
    addEventListener("blur", leave);
    return {
      update: ({ docChanged }) => {
        if (docChanged) shown = null;
      },
      destroy() {
        view.dom.removeEventListener("mousemove", move);
        view.dom.removeEventListener("mouseleave", leave);
        removeEventListener("keydown", key);
        removeEventListener("keyup", key);
        removeEventListener("blur", leave);
      },
    };
  });
  const click = EditorView.domEventHandlers({
    mousedown: (event, view) => {
      if (event.button !== 0 || !isHeld(event)) return false;
      const table = tableAt(view, { x: event.clientX, y: event.clientY }, tables);
      if (!table) return false;
      event.preventDefault();
      tables.open(table.name);
      return true;
    },
  });
  return [links, follow, Prec.highest(click)];
}
