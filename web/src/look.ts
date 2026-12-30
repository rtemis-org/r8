/** What the editors of the page share: their place, their look, and the places of a text. */

import { type EditorState, StateEffect, StateField } from "@codemirror/state";
import { Decoration, type DecorationSet, EditorView } from "@codemirror/view";
import type { CodeKind } from "./code.ts";
import type { Place } from "./documents.ts";

/**
 * The root of an editor within `parent`. In a shadow root the editor takes its style by a
 * sheet, which a page's security policy allows without `unsafe-inline`, and no rule of the page
 * reaches it.
 *
 * A key that types a character stays within the root. Outside of it the event names `parent`
 * and no field of text, so a page with a shortcut on that character would take the key.
 */
export function rootOf(parent: Element): ShadowRoot {
  if (parent.shadowRoot) return parent.shadowRoot;
  const root = parent.attachShadow({ mode: "open" });
  root.addEventListener("keydown", (event) => {
    const { key, ctrlKey, metaKey } = event as KeyboardEvent;
    if (key.length === 1 && !ctrlKey && !metaKey) event.stopPropagation();
  });
  return root;
}

export function offset(state: EditorState, { line, character }: Place): number {
  const of = state.doc.line(Math.min(line + 1, state.doc.lines));
  return Math.min(of.from + character, of.to);
}

export const setMarks = StateEffect.define<DecorationSet>();

/** The colors and the types of a text, which move with its text until the next ones. */
export const marks = StateField.define<DecorationSet>({
  create: () => Decoration.none,
  update(shown, change) {
    const given = change.effects.find((e) => e.is(setMarks));
    return given ? given.value : shown.map(change.changes);
  },
  provide: (field) => EditorView.decorations.from(field),
});

/**
 * Puts the cursor of an editor that takes the focus where it was. Colors that arrive while the
 * editor is without the focus replace the text's elements, so the browser has another place for
 * the cursor, which the editor would take for a move by the user.
 */
export const steadyCursor = EditorView.domEventHandlers({ focus: (_, view) => view.focus() });

const code = (kind: CodeKind) => Decoration.mark({ class: `r8-code-${kind}` });

/** The mark of each kind of code, whose color the look states. */
export const colorOf: Record<CodeKind, Decoration> = {
  comment: code("comment"),
  function: code("function"),
  keyword: code("keyword"),
  number: code("number"),
  string: code("string"),
  name: code("name"),
  parameter: code("parameter"),
  type: code("type"),
};

const color = (name: string, light: string, dark: string) => ({
  color: `var(--r8-${name}, light-dark(${light}, ${dark}))`,
});

/** The look of the editor, in the colors of r8's prompt where the page states no other. */
export const look = EditorView.theme({
  "&": { height: "100%", background: "transparent", color: "inherit" },
  "&.cm-focused": { outline: "none" },
  ".cm-scroller": {
    font: "var(--r8-font-size, 13px) / 1.6 var(--r8-font, ui-monospace, Menlo, Consolas, monospace)",
    fontFeatureSettings: "var(--r8-font-features, normal)",
  },
  ".cm-content": { caretColor: "currentColor" },
  ".cm-cursor": { borderLeftColor: "currentColor" },
  // The selection lies behind the text. The first selector is as specific as CodeMirror's own.
  "&.cm-focused > .cm-scroller > .cm-selectionLayer .cm-selectionBackground, .cm-selectionBackground":
    { background: "var(--r8-selection, light-dark(#CCF2EE, #0A3531))" },
  ".r8-link, .r8-link *": { textDecoration: "underline", cursor: "pointer" },
  ".cm-gutters": {
    background: "transparent",
    border: "none",
    ...color("muted", "#8a8a8a", "#7a7a7a"),
  },
  ".r8-prompt": { minWidth: "3ch", textAlign: "right" },
  ".r8-help-mark": color("name", "#955301", "#DB9557"),
  ".cm-activeLine": { background: "color-mix(in srgb, currentColor 4%, transparent)" },
  ".cm-panels": {
    background: "var(--r8-background, Canvas)",
    color: "inherit",
    borderBottom: "1px solid var(--r8-line, light-dark(#ddd, #444))",
    font: "var(--r8-tip-font-size, 12px) / 1.5 var(--r8-tip-font, system-ui, sans-serif)",
  },
  ".cm-panel.cm-search :is(input, button)": {
    border: "1px solid var(--r8-line, light-dark(#ddd, #444))",
    borderRadius: "4px",
    background: "transparent",
    color: "inherit",
    fontSize: "inherit",
  },
  ".cm-panel.cm-search label": { fontSize: "inherit" },
  ".cm-tooltip": {
    background: "var(--r8-background, Canvas)",
    color: "inherit",
    border: "1px solid var(--r8-line, light-dark(#ddd, #444))",
    borderRadius: "6px",
  },
  // The help at the pointer, and the text beside a completion: 60 characters and 12 lines at most.
  ".cm-tooltip-hover, .cm-tooltip.cm-completionInfo": {
    boxSizing: "border-box",
    width: "max-content",
    maxWidth: "min(62ch, 90vw)",
    maxHeight: "calc(12lh + 1em)",
    overflow: "auto",
    padding: "0.5em 0.75em",
    // A page whose tips are light on a dark page, or dark on a light one, states their scheme.
    colorScheme: "var(--r8-tip-scheme, inherit)",
    background: "var(--r8-tip-background, var(--r8-background, Canvas))",
    color: "var(--r8-tip-color, inherit)",
    font: "var(--r8-tip-font-size, 12px) / 1.5 var(--r8-tip-font, system-ui, sans-serif)",
  },
  // Darker than in the script, for a tip on gray: 4.5 to 1 on #b7b7b7.
  ".r8-tip": {
    "--r8-function": "light-dark(#2A4A69, #79A2CE)",
    "--r8-name": "light-dark(#6B3C01, #DB9557)",
    "--r8-type": "light-dark(#702B77, #E397EA)",
    "--r8-number": "light-dark(#004F53, #00BDC5)",
    "--r8-string": "light-dark(#264E4D, #6CA3A0)",
    "--r8-keyword": "light-dark(#43417A, #A3A4F8)",
  },
  ".r8-tip pre, .r8-tip code": {
    font: "1em / 1.5 var(--r8-font, ui-monospace, Menlo, Consolas, monospace)",
    fontFeatureSettings: "var(--r8-font-features, normal)",
  },
  ".r8-tip pre": { margin: "0 0 0.5em", whiteSpace: "pre-wrap", paddingLeft: "2ch", textIndent: "-2ch" },
  ".r8-tip p, .r8-tip ul": { margin: "0", padding: "0", listStyle: "none" },
  ".r8-tip button": {
    padding: "0",
    border: "0",
    background: "none",
    font: "inherit",
    cursor: "pointer",
    textDecoration: "underline",
    ...color("function", "#345B82", "#79A2CE"),
  },
  ".cm-tooltip.cm-tooltip-autocomplete > ul": {
    fontFamily: "var(--r8-font, ui-monospace, Menlo, Consolas, monospace)",
    fontFeatureSettings: "var(--r8-font-features, normal)",
  },
  ".cm-tooltip-autocomplete > ul > li[aria-selected]": {
    background: "color-mix(in srgb, currentColor 12%, transparent)",
    color: "inherit",
  },
  ".r8-replaced": {
    background: "light-dark(rgb(200 40 40 / 14%), rgb(255 90 90 / 22%))",
    textDecoration: "line-through",
  },
  ".r8-suggestion": {
    margin: "0.25em 0 0.5em",
    padding: "0.4em 0.75em",
    borderLeft: "3px solid light-dark(#00784A, #45BF82)",
    background: "light-dark(rgb(0 120 74 / 8%), rgb(69 191 130 / 12%))",
  },
  ".r8-suggestion pre": { margin: "0", font: "inherit", whiteSpace: "pre-wrap" },
  ".r8-suggestion p": {
    margin: "0.4em 0",
    font: "var(--r8-tip-font-size, 12px) / 1.5 var(--r8-tip-font, system-ui, sans-serif)",
  },
  ".r8-suggestion button": {
    marginRight: "0.5em",
    padding: "0.15em 0.75em",
    border: "1px solid var(--r8-line, light-dark(#bbb, #555))",
    borderRadius: "4px",
    background: "var(--r8-background, Canvas)",
    color: "inherit",
    font: "var(--r8-tip-font-size, 12px) / 1.5 var(--r8-tip-font, system-ui, sans-serif)",
    cursor: "pointer",
  },
  // The space is a part of the element: the editor draws the cursor at the end of the text at the
  // left edge of the element after it. In a narrow pane the column leaves a badge in sight, and a
  // line that is longer still has its badge 2 characters after its end.
  ".r8-type": {
    whiteSpace: "pre",
    paddingLeft:
      "max(2ch, min(var(--r8-type-column, 40ch), var(--r8-pane-width, 100vw) - 20ch) - var(--r8-line-width, 0ch))",
    ...color("muted", "#767676", "#8f8f8f"),
  },
  "&.r8-types-at-edge .r8-type": {
    display: "inline-block",
    boxSizing: "border-box",
    minWidth: "calc(var(--r8-pane-width, 100vw) - var(--r8-line-width, 0ch))",
    paddingLeft: "2ch",
    textAlign: "right",
  },
  ".r8-badge": {
    padding: "0.1em 0.6em",
    borderRadius: "0.35em",
    background: "color-mix(in srgb, currentColor 11%, transparent)",
    fontSize: "0.92em",
  },
  // As high as a line of the code. The line beside the sentence is a part of the background.
  ".r8-rationale": {
    fontFamily: "var(--r8-tip-font, system-ui, sans-serif)",
    paddingLeft: "calc(6px + 1.2em)",
    backgroundImage: "linear-gradient(var(--r8-keyword, light-dark(#5B58A5, #A3A4F8)) 0 0)",
    backgroundPosition: "6px 50%",
    backgroundSize: "2px 1.3em",
    backgroundRepeat: "no-repeat",
  },
  ".r8-code-comment": color("muted", "#767676", "#8f8f8f"),
  // The gray of a comment has a contrast below 4.5 to 1 with the selection.
  ".r8-code-comment::selection": { color: "light-dark(#000, #FFF)" },
  ".r8-code-function": color("function", "#345B82", "#79A2CE"),
  ".r8-code-keyword": color("keyword", "#5B58A5", "#A3A4F8"),
  ".r8-code-number": color("number", "#00757A", "#00BDC5"),
  ".r8-code-string": color("string", "#346B69", "#6CA3A0"),
  ".r8-code-name": color("name", "#955301", "#DB9557"),
  ".r8-code-parameter": color("name", "#955301", "#DB9557"),
  ".r8-code-type": color("type", "#8F3799", "#E397EA"),
});
