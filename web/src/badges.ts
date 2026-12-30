/** The type of what each statement gives, as a badge after the end of the statement's last line. The
 * badge is a part of the line behind its text, so it covers no code in any width. */

import { countColumn, type EditorState, type Extension, StateEffect, StateField, type Text } from "@codemirror/state";
import { Decoration, type DecorationSet, EditorView, type PluginValue, ViewPlugin, WidgetType } from "@codemirror/view";
import type { TypeLabel } from "./documents.ts";

/** Where the badges stand: in one column past the code, or at the right edge. */
export type BadgePlace = "code" | "edge";

/** The badge of a statement that ends at `at`, with the columns of a table as its `tip`. */
export type Badge = { at: number; label: TypeLabel; tip?: string };

type Shown = {
  badges: Badge[];
  place: BadgePlace;
  /** The column of the badges, in characters from the start of the line. */
  column: number;
  drawn: DecorationSet;
};

/** Shows these badges and no other. */
export const setBadges = StateEffect.define<Omit<Shown, "drawn">>();

/** The longest line whose end moves the column. A longer one has its badge after its own end. */
const LONGEST = 72;
/** The column of a script of short lines, which its first lines leave where it is. */
const FIRST = 40;
const STEP = 8;

/** Characters that take the width of two. */
const WIDE =
  /[\u1100-\u115f\u2e80-\ua4cf\uac00-\ud7a3\uf900-\ufaff\ufe30-\ufe6f\uff00-\uff60\uffe0-\uffe6]|\p{Emoji_Presentation}/gu;

/** The characters that `text` takes on the screen. */
const widthOf = (text: string) => countColumn(text, 4) + (text.match(WIDE)?.length ?? 0);

/** The column past the code of `doc`: past its longest line that is no comment, is none of the
 * lines that `isHidden` names, and has at most 72 characters. */
export function columnOf(doc: Text, isHidden: (at: number) => boolean): number {
  let longest = FIRST - 2;
  for (let n = 1; n <= doc.lines; n++) {
    const { from, text } = doc.line(n);
    const width = /^\s*(#|\/\/\/)/.test(text) || isHidden(from) ? 0 : widthOf(text);
    if (width <= LONGEST) longest = Math.max(longest, width);
  }
  return Math.ceil((longest + 2) / STEP) * STEP;
}

class BadgeWidget extends WidgetType {
  readonly #badge: Badge;
  readonly #width: number;

  /** `width` is that of the text of the line, in characters. */
  constructor(badge: Badge, width: number) {
    super();
    this.#badge = badge;
    this.#width = width;
  }

  override eq(other: BadgeWidget): boolean {
    const [a, b] = [this.#badge, other.#badge];
    const isSame = a.label.type === b.label.type && a.label.detail === b.label.detail && a.tip === b.tip;
    return isSame && this.#width === other.#width;
  }

  override toDOM(): HTMLElement {
    const { label, tip } = this.#badge;
    const outer = document.createElement("span");
    outer.className = "r8-type";
    outer.style.setProperty("--r8-line-width", `${this.#width}ch`);
    const inner = document.createElement("span");
    inner.className = "r8-badge";
    const type = document.createElement("span");
    type.className = "r8-code-type";
    type.textContent = label.type;
    inner.append(type, label.detail && `  ${label.detail}`);
    if (tip) inner.title = tip;
    outer.append(inner);
    return outer;
  }

  /** A click beside the text puts the cursor at the end of the line. */
  override ignoreEvent(): boolean {
    return false;
  }
}

function drawn({ doc }: EditorState, badges: Badge[]): DecorationSet {
  // Of two statements on one line, the last gives the badge.
  const lines = new Map(badges.map((badge) => [doc.lineAt(badge.at).to, badge]));
  const all = [...lines].map(([to, badge]) => {
    const widget = new BadgeWidget(badge, widthOf(doc.lineAt(to).text));
    return Decoration.widget({ widget, side: 1 }).range(to);
  });
  return Decoration.set(all, true);
}

const field = StateField.define<Shown>({
  create: () => ({ badges: [], place: "code", column: FIRST, drawn: Decoration.none }),
  update(shown, change) {
    const given = change.effects.find((e) => e.is(setBadges))?.value;
    if (given) return { ...given, drawn: drawn(change.state, given.badges) };
    if (!change.docChanged) return shown;
    // A badge stays with the end of its statement, so a new line after it has none.
    const badges = shown.badges.map((b) => ({ ...b, at: change.changes.mapPos(b.at, -1) }));
    return { ...shown, badges, drawn: drawn(change.state, badges) };
  },
  provide: (f) => EditorView.decorations.from(f, ({ drawn }) => drawn),
});

/** Gives the look the column, and the width of the pane beside the numbers. */
class Places implements PluginValue {
  constructor(view: EditorView) {
    this.#measure(view);
  }

  update({ view, geometryChanged, startState, state }: Parameters<NonNullable<PluginValue["update"]>>[0]): void {
    if (geometryChanged || startState.field(field) !== state.field(field)) this.#measure(view);
  }

  #measure(view: EditorView): void {
    view.requestMeasure({
      key: this,
      read: ({ scrollDOM }) => {
        const gutters = scrollDOM.querySelector<HTMLElement>(".cm-gutters")?.offsetWidth ?? 0;
        return scrollDOM.clientWidth - gutters;
      },
      write: (width, { state, dom, scrollDOM }) => {
        const { column, place } = state.field(field);
        dom.classList.toggle("r8-types-at-edge", place === "edge");
        // The line has a space of 6 pixels before its text, and of 2 after it.
        scrollDOM.style.setProperty("--r8-pane-width", `${width - 12}px`);
        scrollDOM.style.setProperty("--r8-type-column", `${column}ch`);
      },
    });
  }
}

export const badges: Extension = [field, ViewPlugin.fromClass(Places)];
