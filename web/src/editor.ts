/** An editor of a script, whose answers come from the language server of a session. */

import { closeBrackets, closeBracketsKeymap } from "@codemirror/autocomplete";
import { defaultKeymap, history, historyKeymap, indentWithTab } from "@codemirror/commands";
import { bracketMatching, indentUnit } from "@codemirror/language";
import { type Diagnostic, setDiagnostics } from "@codemirror/lint";
import {
  formatKeymap,
  hoverTooltips,
  LSPClient,
  LSPPlugin,
  serverCompletion,
  serverDiagnostics,
  signatureHelp,
  type Transport,
  type WorkspaceMapping,
} from "@codemirror/lsp-client";
import { EditorState, type Range as Placed, RangeSet, StateEffect, StateField } from "@codemirror/state";
import {
  Decoration,
  type DecorationSet,
  drawSelection,
  EditorView,
  highlightActiveLine,
  keymap,
  lineNumbers,
  WidgetType,
} from "@codemirror/view";
import type { Range } from "./documents.ts";
import type { ServerMessage, Session } from "./session.ts";

/** What a run takes: the statement at the cursor, its cell, or the whole script. */
export type Part = "statement" | "cell" | "script";

export type ScriptOptions = {
  /** The session whose language server reads the script. */
  session: Session;
  /** The element that takes the editor, in a shadow root of its own. */
  parent: Element;
  text?: string;
  /** The name of the script beside the page's files, `script.r8` by default. */
  name?: string;
  /** Called by the keys of a run: Ctrl or Cmd with Enter, and Shift with Enter for the cell. */
  run?: (part: Part) => void;
  changed?: (text: string) => void;
};

/** The help of a function as HTML, whose links name other functions. */
export type HelpPage = { name?: string; html: string };

/** The time that a question to the server waits for the statements that run. */
const PATIENCE = 24 * 60 * 60 * 1000;

type SelectionRange = { range: Range; parent?: SelectionRange };
type Tokens = { data: { deltaLine: number }[] | number[] };
type Hint = { position: Range["start"]; label: string; tooltip?: string };
type Fault = { range: Range; severity?: number; message: string };
type Fix = { title: string; diagnostics?: Fault[]; edit?: { changes?: Record<string, Edit[]> } };
type Edit = { range: Range; newText: string };

/** The type that a statement gives, beside its line. */
class TypeWidget extends WidgetType {
  readonly #hint: Hint;

  constructor(hint: Hint) {
    super();
    this.#hint = hint;
  }

  override eq(other: TypeWidget): boolean {
    return other.#hint.label === this.#hint.label && other.#hint.tooltip === this.#hint.tooltip;
  }

  override toDOM(): HTMLElement {
    const made = document.createElement("span");
    made.className = "r8-type";
    made.textContent = this.#hint.label;
    if (this.#hint.tooltip) made.title = this.#hint.tooltip;
    return made;
  }
}

const setMarks = StateEffect.define<DecorationSet>();

/** The colors and the types of the script, which move with its text until the next ones. */
const marks = StateField.define<DecorationSet>({
  create: () => Decoration.none,
  update(shown, change) {
    const given = change.effects.find((e) => e.is(setMarks));
    return given ? given.value : shown.map(change.changes);
  },
  provide: (field) => EditorView.decorations.from(field),
});

/** An editor of one script. */
export class ScriptEditor {
  readonly view: EditorView;
  readonly #session: Session;
  readonly #client: LSPClient;
  readonly #uri: string;
  #handlers: ((message: string) => void)[] = [];
  /** Whether the session has gone, whose server then answers nothing. */
  #isClosed = false;

  constructor({ session, parent, text = "", name = "script.r8", run, changed }: ScriptOptions) {
    this.#session = session;
    this.#uri = `file:///files/${encodeURIComponent(name)}`;
    this.#client = new LSPClient({
      timeout: PATIENCE,
      initializationOptions: { readColumns: true },
      sanitizeHTML: plainHTML,
      extensions: [serverCompletion(), hoverTooltips(), signatureHelp(), serverDiagnostics()],
      notificationHandlers: {
        "textDocument/publishDiagnostics": (_, { version, diagnostics }) => {
          if (version === this.#client.workspace.getFile(this.#uri)?.version) void this.#show(diagnostics);
          return true;
        },
      },
    });
    const runs = (part: Part) => () => {
      run?.(part);
      return run !== undefined;
    };
    // In a shadow root the editor takes its style by a sheet, which a page's security policy
    // allows without `unsafe-inline`, and no rule of the page reaches it.
    const root = parent.shadowRoot ?? parent.attachShadow({ mode: "open" });
    this.view = new EditorView({
      parent: root,
      root,
      state: EditorState.create({
        doc: text,
        extensions: [
          keymap.of([
            { key: "Mod-Enter", run: runs("statement") },
            { key: "Shift-Enter", run: runs("cell") },
          ]),
          lineNumbers(),
          history(),
          drawSelection(),
          highlightActiveLine(),
          bracketMatching(),
          closeBrackets(),
          indentUnit.of("  "),
          marks,
          this.#client.plugin(this.#uri, "r8"),
          keymap.of([...closeBracketsKeymap, ...formatKeymap, ...defaultKeymap, ...historyKeymap, indentWithTab]),
          EditorView.contentAttributes.of({ "aria-label": "Script", spellcheck: "false" }),
          EditorView.updateListener.of((u) => u.docChanged && changed?.(this.text)),
          look,
        ],
      }),
    });
    this.#client.connect(this.#transport());
  }

  get text(): string {
    return this.view.state.doc.toString();
  }

  set text(insert: string) {
    this.view.dispatch({ changes: { from: 0, to: this.view.state.doc.length, insert } });
  }

  /** Writes `text` after the script, on a line of its own, with the cursor after it. */
  append(text: string): void {
    const { doc } = this.view.state;
    const insert = doc.length > 0 && doc.line(doc.lines).length > 0 ? `\n${text}` : text;
    const end = doc.length + insert.length;
    this.view.dispatch({
      changes: { from: doc.length, insert },
      selection: { anchor: end },
      scrollIntoView: true,
    });
  }

  /** Opens the script again in the server of a session that started r8 again. */
  restarted(): void {
    this.#client.disconnect();
    this.#client.connect(this.#transport());
  }

  /**
   * The text that a run of `part` takes, with its first line, from 0: the selected text, or the
   * statement at the cursor, its cell, or the script. After a statement the cursor
   * goes to the next one.
   */
  async take(part: Part): Promise<{ text: string; line: number }> {
    const { state } = this.view;
    const { from, to, empty, head } = state.selection.main;
    if (part === "script") return { text: this.text, line: 0 };
    if (part === "statement" && !empty) {
      return { text: state.sliceDoc(from, to), line: state.doc.lineAt(from).number - 1 };
    }
    this.#client.sync();
    const line = state.doc.lineAt(head);
    const params = {
      textDocument: { uri: this.#uri },
      positions: [{ line: line.number - 1, character: head - line.from }],
    };
    const [around] = await this.#ask<SelectionRange[]>("textDocument/selectionRange", params);
    if (!around) return { text: "", line: 0 };
    const { range } = part === "cell" && around.parent ? around.parent : around;
    const [start, end] = [offset(state, range.start), offset(state, range.end)];
    if (part === "statement" && state.doc.eq(this.view.state.doc)) {
      const next = Math.min(state.doc.lineAt(end).to + 1, state.doc.length);
      this.view.dispatch({ selection: { anchor: next }, scrollIntoView: true });
    }
    return { text: state.sliceDoc(start, end), line: range.start.line };
  }

  /**
   * The page of the help of `topic`, of the function at the cursor, or of all functions for an
   * empty text; `null` where no function has the name or stands there.
   */
  async help(topic?: string): Promise<HelpPage | null> {
    if (topic !== undefined) return this.#ask("r8/help", { function: topic });
    this.#client.sync();
    const plugin = LSPPlugin.get(this.view);
    const position = plugin?.toPosition(this.view.state.selection.main.head);
    return this.#ask("r8/help", { textDocument: { uri: this.#uri }, position });
  }

  destroy(): void {
    this.#isClosed = true;
    this.view.destroy();
  }

  #transport(): Transport {
    this.#handlers = [];
    const handlers = this.#handlers;
    return {
      send: (message) => {
        const answered = this.#session.editor(JSON.parse(message) as ServerMessage);
        // A session that starts r8 again tells its page, which calls `restarted()`.
        const take = (given: ServerMessage[]) => {
          if (this.#isClosed || handlers !== this.#handlers) return;
          for (const one of given) for (const handler of handlers) handler(JSON.stringify(one));
        };
        void answered.then(take, () => {});
      },
      subscribe: (handler) => void handlers.push(handler),
      unsubscribe: (handler) => void handlers.splice(handlers.indexOf(handler) >>> 0, 1),
    };
  }

  #ask<Answer>(method: string, params: object): Promise<Answer> {
    return this.#client.request<object, Answer>(method, params);
  }

  /** Shows the faults of the script with their fixes, its colors, and its types. */
  async #show(faults: Fault[]): Promise<void> {
    const textDocument = { uri: this.#uri };
    const { doc } = LSPPlugin.get(this.view)?.client.workspace.getFile(this.#uri) ?? this.view.state;
    const last = doc.line(doc.lines);
    const range = {
      start: { line: 0, character: 0 },
      end: { line: doc.lines - 1, character: last.length },
    };
    const context = { diagnostics: [] };
    await this.#client.withMapping(async (mapping) => {
      const [tokens, hints, fixes] = await Promise.all([
        this.#ask<Tokens | null>("textDocument/semanticTokens/full", { textDocument }),
        this.#ask<Hint[] | null>("textDocument/inlayHint", { textDocument, range }),
        faults.length > 0
          ? this.#ask<Fix[] | null>("textDocument/codeAction", { textDocument, range, context })
          : null,
      ]);
      if (this.#isClosed) return;
      const at = (place: Range["start"], side?: number) => mapping.mapPosition(this.#uri, place, side);
      const colors = colored((tokens?.data ?? []) as number[], at);
      const types = (hints ?? []).map((hint) =>
        Decoration.widget({ widget: new TypeWidget(hint), side: 1 }).range(at(hint.position, 1)),
      );
      const shown = faults.map((fault) => this.#fault(fault, fixes ?? [], mapping));
      this.view.dispatch(setDiagnostics(this.view.state, shown), {
        effects: setMarks.of(RangeSet.of([...colors, ...types], true)),
      });
    });
  }

  #fault(fault: Fault, fixes: Fix[], mapping: WorkspaceMapping): Diagnostic {
    const [from, to] = [fault.range.start, fault.range.end].map((p) => mapping.mapPosition(this.#uri, p));
    const own = fixes.filter((f) => f.diagnostics?.some((d) => isSame(d, fault)));
    const actions = own.map(({ title, edit }) => {
      const edits = Object.values(edit?.changes ?? {}).flat();
      // The places are those of the text that the server read, which a change moves.
      const changes = edits.map(({ range, newText }) => ({
        from: mapping.mapPosition(this.#uri, range.start),
        to: mapping.mapPosition(this.#uri, range.end),
        insert: newText,
      }));
      const { doc } = this.view.state;
      const apply = (view: EditorView) => {
        if (view.state.doc.eq(doc)) view.dispatch({ changes, userEvent: "input.fix" });
      };
      return { name: title, apply };
    });
    const severity = fault.severity === 1 ? "error" : "warning";
    return { from: from ?? 0, to: Math.max(from ?? 0, to ?? 0), severity, message: fault.message, actions };
  }
}

const isSame = (a: Fault, b: Fault) =>
  a.message === b.message && JSON.stringify(a.range) === JSON.stringify(b.range);

function offset(state: EditorState, { line, character }: Range["start"]): number {
  const of = state.doc.line(Math.min(line + 1, state.doc.lines));
  return Math.min(of.from + character, of.to);
}

/** The classes of the tokens, by their place in the legend that the server states. */
const KINDS = ["comment", "function", "keyword", "number", "string", "name"];

/** The colors of a script, from the numbers of its tokens, five for each. */
function colored(data: number[], at: (place: Range["start"]) => number): Placed<Decoration>[] {
  const found: Placed<Decoration>[] = [];
  let [line, character] = [0, 0];
  for (let i = 0; i + 4 < data.length; i += 5) {
    const [lines = 0, start = 0, length = 0, kind = 0, isConstant = 0] = data.slice(i, i + 5);
    character = lines === 0 ? character + start : start;
    line += lines;
    const [from, to] = [at({ line, character }), at({ line, character: character + length })];
    // A constant, such as `true`, has the color of a number, as at r8's prompt.
    const name = isConstant ? "number" : KINDS[kind];
    if (from < to) found.push(Decoration.mark({ class: `r8-code-${name}` }).range(from, to));
  }
  return found;
}

const TAGS = new Set("P PRE CODE EM STRONG UL OL LI HR BR H1 H2 H3 H4 SPAN TABLE THEAD TBODY TR TH TD".split(" "));

/** `html` without its attributes, and with the text alone of an element that is no text of a
 * help: a help can hold the name of a column, which a file states. */
function plainHTML(html: string): string {
  const template = document.createElement("template");
  template.innerHTML = html;
  for (const element of [...template.content.querySelectorAll("*")]) {
    if (!TAGS.has(element.tagName)) {
      element.replaceWith(element.textContent ?? "");
      continue;
    }
    for (const { name } of [...element.attributes]) element.removeAttribute(name);
  }
  return template.innerHTML;
}

const color = (name: string, light: string, dark: string) => ({
  color: `var(--r8-${name}, light-dark(${light}, ${dark}))`,
});

/** The look of the editor, in the colors of r8's prompt where the page states no other. */
const look = EditorView.theme({
  "&": { height: "100%", background: "transparent", color: "inherit" },
  "&.cm-focused": { outline: "none" },
  ".cm-scroller": {
    font: "var(--r8-font-size, 13px) / 1.6 var(--r8-font, ui-monospace, Menlo, Consolas, monospace)",
  },
  ".cm-content": { caretColor: "currentColor" },
  ".cm-cursor": { borderLeftColor: "currentColor" },
  ".cm-gutters": {
    background: "transparent",
    border: "none",
    ...color("muted", "#8a8a8a", "#7a7a7a"),
  },
  ".cm-activeLine": { background: "color-mix(in srgb, currentColor 4%, transparent)" },
  ".cm-tooltip": {
    background: "var(--r8-background, Canvas)",
    color: "inherit",
    border: "1px solid var(--r8-line, light-dark(#ddd, #444))",
    borderRadius: "6px",
  },
  ".cm-tooltip-autocomplete > ul > li[aria-selected]": {
    background: "color-mix(in srgb, currentColor 12%, transparent)",
    color: "inherit",
  },
  ".r8-type": { marginLeft: "1.5em", ...color("muted", "#8a8a8a", "#7a7a7a") },
  ".r8-code-comment": color("muted", "#767676", "#8f8f8f"),
  ".r8-code-function": color("function", "#006BB9", "#69AAEA"),
  ".r8-code-keyword": color("keyword", "#7550D1", "#A696EB"),
  ".r8-code-number": color("number", "#00757A", "#00BDC5"),
  ".r8-code-string": color("string", "#00784A", "#45BF82"),
  ".r8-code-name": color("name", "#9C5400", "#FDB808"),
});
