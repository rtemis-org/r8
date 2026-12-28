/** An editor of a script, whose answers come from the language server of a session. */

import { closeBrackets, closeBracketsKeymap } from "@codemirror/autocomplete";
import { defaultKeymap, history, historyKeymap, isolateHistory, toggleComment } from "@codemirror/commands";
import { bracketMatching, indentUnit } from "@codemirror/language";
import { search, searchKeymap } from "@codemirror/search";
import { type Diagnostic, setDiagnostics } from "@codemirror/lint";
import {
  formatKeymap,
  LSPClient,
  LSPPlugin,
  serverCompletion,
  serverDiagnostics,
  signatureHelp,
  type Transport,
  type WorkspaceMapping,
} from "@codemirror/lsp-client";
import { EditorState, type Range as Placed, RangeSet } from "@codemirror/state";
import {
  Decoration,
  drawSelection,
  EditorView,
  gutters,
  highlightActiveLine,
  keymap,
  lineNumbers,
  WidgetType,
} from "@codemirror/view";
import type { OutputDocument, Range } from "./documents.ts";
import { codeSpans, tokensOf } from "./code.ts";
import { insertKeys } from "./insert.ts";
import { colorOf, look, marks, offset, rootOf, setMarks, steadyCursor } from "./look.ts";
import type { LspMessage, Session } from "./session.ts";
import { type Outcome, suggest, type Suggestion, suggestions } from "./suggestion.ts";
import { tabInScript } from "./tab.ts";
import { tips } from "./tip.ts";

export { type CodeKind, type CodeSpan, codeSpans } from "./code.ts";
export { addInterruptKey, type InterruptOptions } from "./interrupt.ts";
export { Prompt, type PromptOptions } from "./prompt.ts";
export type { Outcome, Suggestion } from "./suggestion.ts";

/** What a run takes: the statement at the cursor, its cell, or the whole script. */
export type ScriptPart = "statement" | "cell" | "script";

export type ScriptOptions = {
  /** The session whose language server reads the script. */
  session: Session;
  /** The element that takes the editor, in a shadow root of its own. */
  parent: Element;
  text?: string;
  /** The name of the script beside the page's files, `script.r8` by default. */
  name?: string;
  /** Called by the keys of a run: Ctrl or Cmd with Enter, and Shift with Enter for the cell. */
  run?: (part: ScriptPart) => void;
  /** Shows the whole help of a function, for the button beside its short one at the pointer. */
  showHelp?: (topic: string) => void;
  /** Called with the script after each change of it. */
  onChange?: (text: string) => void;
};

/** The help of a function as HTML, whose links name other functions. */
export type HelpPage = { name?: string; html: string };

/** A part of a script that a run takes, with its first line, from 0. `ran` takes the documents of
 * the run, whose tables the script then shows with their rows beside its lines. */
export type Taken = { text: string; line: number; ran: (given: OutputDocument) => void };

/** What r8 tells of a script without a run. Lines count from 1. */
export type Checked = {
  faults: { line_number: number; is_error: boolean; message: string }[];
  statements: {
    first_line_number: number;
    last_line_number: number;
    name: string | null;
    /** `null` where only a run gives it. */
    type: string | null;
    /** The first 100 columns of a table, and the number of all. */
    columns?: { name: string; type: string }[];
    n_columns?: number;
  }[];
};

/** What r8 tells of a script whose values are hidden, for a reader that must not have them. No
 * message of the faults holds a value. */
export type CheckedHidden = Checked & {
  /** A statement with `is_withheld` has the type `null`, since its type depends on a value. */
  statements: (Checked["statements"][number] & { is_withheld?: true })[];
  /** The script with a mark, `"<hidden 1>"`, in the place of each value that the user typed:
   * each comment, each text in quotes but for r8's own words and the names of known columns,
   * and each number that a condition compares for equality. */
  text: string;
  /** The values of the marks in the order of their numbers, for the page alone. */
  values: string[];
};

/** The time that a question to the server waits for the statements that run. */
const PATIENCE = 24 * 60 * 60 * 1000;

/** The time without a further table after which the script shows the ones that a run gave. */
const PAUSE = 100;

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

/** An editor of one script. */
export class ScriptEditor {
  readonly view: EditorView;
  readonly #session: Session;
  readonly #client: LSPClient;
  readonly #uri: string;
  #handlers: ((message: string) => void)[] = [];
  /** The table that the last run of a statement gave, by the script up to the statement's end. */
  readonly #tables = new Map<string, string>();
  #faults: Fault[] = [];
  #later: ReturnType<typeof setTimeout> | undefined;
  /** Whether the session has gone, whose server then answers nothing. */
  #isClosed = false;

  constructor({ session, parent, text = "", name = "script.r8", run, showHelp, onChange }: ScriptOptions) {
    this.#session = session;
    this.#uri = `file:///files/${encodeURIComponent(name)}`;
    this.#client = new LSPClient({
      timeout: PATIENCE,
      initializationOptions: { readColumns: true },
      sanitizeHTML: plainHTML,
      extensions: [serverCompletion(), signatureHelp(), serverDiagnostics()],
      notificationHandlers: {
        "textDocument/publishDiagnostics": (_, { version, diagnostics }) => {
          if (version === this.#client.workspace.getFile(this.#uri)?.version) void this.#show(diagnostics);
          return true;
        },
      },
    });
    const runs = (part: ScriptPart) => () => {
      run?.(part);
      return run !== undefined;
    };
    const root = rootOf(parent);
    this.view = new EditorView({
      parent: root,
      root,
      state: EditorState.create({
        doc: text,
        extensions: [
          keymap.of([
            { key: "Mod-Enter", run: runs("statement") },
            { key: "Shift-Enter", run: runs("cell") },
            insertKeys,
            // A page can have the same key for its own use.
            { key: "Mod-/", run: toggleComment, stopPropagation: true },
          ]),
          lineNumbers(),
          // The numbers scroll with a long line, whose text shows through a gutter that stays.
          gutters({ fixed: false }),
          // A cursor at the start of a line brings its number back into sight.
          EditorView.scrollMargins.of(({ dom }) => ({
            // The cursor is as wide as 2 pixels.
            left: (dom.querySelector<HTMLElement>(".cm-gutters")?.offsetWidth ?? 0) + 2,
          })),
          EditorState.languageData.of(() => [{ commentTokens: { line: "#" } }]),
          history(),
          drawSelection(),
          highlightActiveLine(),
          bracketMatching(),
          closeBrackets(),
          indentUnit.of("  "),
          marks,
          steadyCursor,
          suggestions,
          this.#client.plugin(this.#uri, "r8"),
          search({ top: true }),
          tips({ session, showHelp }),
          keymap.of([...closeBracketsKeymap, ...searchKeymap, ...formatKeymap, ...defaultKeymap, ...historyKeymap, tabInScript]),
          EditorView.contentAttributes.of({ "aria-label": "Script", spellcheck: "false" }),
          EditorView.updateListener.of((u) => u.docChanged && onChange?.(this.text)),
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
    const changes = { from: 0, to: this.view.state.doc.length, insert };
    // One undo of its own, which keeps the text typed before it.
    this.view.dispatch({ changes, annotations: isolateHistory.of("full") });
  }

  /** Writes `text` after the script, on a line of its own, with the cursor after it. Gives it as
   * the part that a run takes. */
  append(text: string): Taken {
    const { doc } = this.view.state;
    const insert = doc.length > 0 && doc.line(doc.lines).length > 0 ? `\n${text}` : text;
    const end = doc.length + insert.length;
    this.view.dispatch({
      changes: { from: doc.length, insert },
      selection: { anchor: end },
      annotations: isolateHistory.of("full"),
      scrollIntoView: true,
    });
    return this.#taken(end - text.length, end);
  }

  /** Opens the script again in the server of a session that started r8 again. */
  restarted(): void {
    this.#tables.clear();
    this.#client.disconnect();
    this.#client.connect(this.#transport());
  }

  /**
   * The text that a run of `part` takes, with its first line, from 0: the selected text, or the
   * statement at the cursor, its cell, or the script. After a statement the cursor
   * goes to the next one, or to a new line where the statement ends the script.
   */
  async take(part: ScriptPart): Promise<Taken> {
    const { state } = this.view;
    const { from, to, empty, head } = state.selection.main;
    if (part === "script") this.#tables.clear();
    if (part === "script") return this.#taken(0, state.doc.length);
    if (part === "statement" && !empty) {
      return this.#taken(from, to);
    }
    this.#client.sync();
    const line = state.doc.lineAt(head);
    const params = {
      textDocument: { uri: this.#uri },
      positions: [{ line: line.number - 1, character: head - line.from }],
    };
    const [around] = await this.#ask<SelectionRange[]>("textDocument/selectionRange", params);
    if (!around) return this.#taken(0, 0);
    const { range } = part === "cell" && around.parent ? around.parent : around;
    const [start, end] = [offset(state, range.start), offset(state, range.end)];
    const taken = this.#taken(start, end, state);
    if (part === "statement" && state.doc.eq(this.view.state.doc)) {
      const { to } = state.doc.lineAt(end);
      const changes = to === state.doc.length ? { from: to, insert: "\n" } : undefined;
      this.view.dispatch({ changes, selection: { anchor: to + 1 }, scrollIntoView: true });
    }
    return taken;
  }

  /** The part of the script from `from` to `to`. */
  #taken(from: number, to: number, { doc } = this.view.state): Taken {
    const text = doc.sliceString(from, to);
    let end = from;
    const ran = (given: OutputDocument) => {
      if (given.kind === "started") {
        const lines = text.split("\n", given.at.end.line);
        end = from + lines.reduce((sum, line) => sum + line.length + 1, given.at.end.character);
      }
      if (given.kind !== "ended" || !given.table_line) return;
      this.#tables.set(doc.sliceString(0, end), given.table_line);
      clearTimeout(this.#later);
      this.#later = setTimeout(() => void this.#show(this.#faults).catch(() => {}), PAUSE);
    };
    return { text, line: doc.lineAt(from).number - 1, ran };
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

  /** The faults and the types of `text` as they would stand in the place of the script, which
   * stays as it is and does not run. No cell and no level of a factor is in the answer. */
  check(text = this.text): Promise<Checked> {
    return this.#ask("r8/check", { textDocument: { uri: this.#uri, languageId: "r8", version: 0, text } });
  }

  /** Checks `text` as {@link check()} does, with its values hidden. `values` are those of an
   * earlier answer, whose marks keep their numbers. */
  checkHidden(values: string[], text = this.text): Promise<CheckedHidden> {
    return this.#ask("r8/check", {
      textDocument: { uri: this.#uri, languageId: "r8", version: 0, text },
      values,
    });
  }

  /** `text`, which holds marks, with the `values` that they stand for; or `refused`, the reason
   * for the writer of `text`, where a mark stands for none. */
  restore(text: string, values: string[]): Promise<{ text: string } | { refused: string }> {
    return this.#ask("r8/restore", { text, values });
  }

  /** Shows `suggestion` in the script, which changes once the user accepts it. One suggestion
   * waits at a time. Gives what becomes of it. */
  async suggest(suggestion: Suggestion): Promise<{ decided: Promise<Outcome> } | null> {
    const { doc } = this.view.state;
    const parts = suggestion.text ? await codeSpans(this.#session, suggestion.text) : [];
    // The user typed while r8 answered.
    if (this.#isClosed || !doc.eq(this.view.state.doc)) return null;
    const decided = new Promise<Outcome>((resolve) => suggest(this.view, suggestion, parts, resolve));
    return { decided };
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
        const answered = this.#session.sendLspMessage(JSON.parse(message) as LspMessage);
        // A session that starts r8 again tells its page, which calls `restarted()`.
        const take = (given: LspMessage[]) => {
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
    this.#faults = faults;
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
      const types = (hints ?? []).map((hint) => {
        const { line, character } = hint.position;
        const label = this.#tables.get(doc.sliceString(0, doc.line(line + 1).from + character));
        const widget = new TypeWidget(label ? { ...hint, label } : hint);
        return Decoration.widget({ widget, side: 1 }).range(at(hint.position, 1));
      });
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

/** The colors of a script, from the server's numbers. */
function colored(data: number[], at: (place: Range["start"]) => number): Placed<Decoration>[] {
  return tokensOf(data).flatMap(({ line, character, length, kind }) => {
    const [from, to] = [at({ line, character }), at({ line, character: character + length })];
    return from < to ? [colorOf[kind].range(from, to)] : [];
  });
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
