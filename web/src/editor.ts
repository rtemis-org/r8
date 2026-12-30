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
import { type Annotation, EditorState, type Range as Placed, RangeSet, type Text, Transaction } from "@codemirror/state";
import {
  Decoration,
  drawSelection,
  EditorView,
  gutters,
  highlightActiveLine,
  keymap,
  lineNumbers,
} from "@codemirror/view";
import { type Badge, type BadgePlace, badges, columnOf, setBadges } from "./badges.ts";
import type { OutputDocument, Range, TypeLabel } from "./documents.ts";
import { codeSpans, tokensOf } from "./code.ts";
import { indentAsTyped, type TypedLine } from "./indent.ts";
import { insertKeys } from "./insert.ts";
import { type TableLinks, tableLinks } from "./links.ts";
import { colorOf, look, marks, offset, rootOf, setMarks, steadyCursor } from "./look.ts";
import { blocks, type MetadataValue, type ScriptArgument, type ScriptParts, setFolded } from "./parts.ts";
import { rationales, setRationales } from "./rationale.ts";
import type { LspMessage, Session } from "./session.ts";
import { type EditOutcome, propose, type ProposedEdit, suggestions } from "./suggestion.ts";
import { tabInScript } from "./tab.ts";
import { tips } from "./tip.ts";

export { type CodeKind, type CodeSpan, codeSpans } from "./code.ts";
export { addInterruptKey, type InterruptOptions } from "./interrupt.ts";
export type { TableLinks } from "./links.ts";
export { Prompt, type PromptOptions } from "./prompt.ts";
export type { MetadataValue, ScriptArgument, ScriptParts } from "./parts.ts";
export type { EditOutcome, ProposedEdit } from "./suggestion.ts";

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
  /** The tables that Cmd, or Ctrl outside macOS, with a click on their names opens. */
  tables?: TableLinks;
  /** Called with the script after each change of it. */
  onChange?: (text: string) => void;
  /** What the editor shows of the text; the whole text where absent. */
  display?: ScriptDisplay;
  /** Called with the blocks `metadata` and `args` once r8 has read the script, and after each change of
   * it. */
  onParts?: (parts: ScriptParts) => void;
};

/** What an editor shows of the text of its script, which stays as it is. */
export type ScriptDisplay = {
  /** Folds the lines of the blocks `metadata` and `args`, for a page that shows them beside the
   * text. A block with an error stays. */
  foldsBlocks?: boolean;
  /** Shows a line of `///` as a sentence, and its text where the cursor is. */
  formatsRationales?: boolean;
  /** Where the types of the statements stand: `code`, the default, for one column past the code,
   * and `edge` for the right edge. A type stands after the end of its line in both. */
  typesAt?: BadgePlace;
};

/** The help of a function as HTML, whose links name other functions. */
export type HelpPage = { name?: string; html: string };

/** A part of a script to run. */
export type PreparedRun = {
  text: string;
  /** The line of the script on which `text` begins, from 0. */
  lineIndex: number;
  /** Takes each document of the run, whose tables the script then shows with their rows beside its
   * lines. */
  onDocument: (given: OutputDocument) => void;
};

/** What r8 tells of a script without a run. A line has its number, from 1. */
export type ScriptAnalysis = {
  diagnostics: { line_number: number; severity: "error" | "warning"; message: string }[];
  statements: {
    first_line_number: number;
    last_line_number: number;
    name: string | null;
    /** The text of the lines of `///` above the statement: why the name is in this script. */
    rationale: string | null;
    /** `null` where only a run gives it. */
    type: string | null;
    /** The arguments that a run of the script takes, of its block `args` alone. */
    arguments?: ScriptArgument[];
    /** The first 100 columns of a table, and the number of all. */
    columns?: { name: string; type: string }[];
    n_columns?: number;
  }[];
};

/** What r8 tells of a script whose values are hidden, for a reader that must not have them. No
 * message of the diagnostics holds a value. */
export type AnalysisWithHiddenValues = ScriptAnalysis & {
  /** A statement with `is_withheld` has the type `null`, since its type depends on a value. */
  statements: (ScriptAnalysis["statements"][number] & { is_withheld?: true })[];
  /** The script with a mark, `"<hidden 1>"`, in the place of each value that the user typed:
   * each comment, each text in quotes but for r8's own words and the names of known columns,
   * and each number that a condition compares for equality. */
  text: string;
  /** The values that the marks stand for, in the order of the numbers, for the page alone. */
  hidden_values: string[];
};

/** The time that a question to the server waits for the statements that run. */
const PATIENCE = 24 * 60 * 60 * 1000;

/** The time without a further table after which the script shows the ones that a run gave. */
const PAUSE = 100;

type SelectionRange = { range: Range; parent?: SelectionRange };
type Tokens = { data: { deltaLine: number }[] | number[] };
type Hint = { position: Range["start"]; data: TypeLabel; tooltip?: string };
type Fault = { range: Range; severity?: number; message: string };
type Fix = { title: string; diagnostics?: Fault[]; edit?: { changes?: Record<string, Edit[]> } };
type Edit = { range: Range; newText: string };

/** The editor whose script the server of a session holds: the one that connected last. An edit of
 * another script reaches the server after a pause, and would change the text of this one. */
const connected = new WeakMap<Session, ScriptEditor>();

/** An editor of one script. */
export class ScriptEditor {
  readonly view: EditorView;
  readonly #session: Session;
  readonly #client: LSPClient;
  readonly #uri: string;
  #handlers: ((message: string) => void)[] = [];
  /** The type of what the last run of a statement gave, by the script up to the statement's end. */
  readonly #ran = new Map<string, TypeLabel>();
  #faults: Fault[] = [];
  #later: ReturnType<typeof setTimeout> | undefined;
  #display: ScriptDisplay;
  readonly #onParts: ((parts: ScriptParts) => void) | undefined;
  /** Whether the session has gone, whose server then answers nothing. */
  #isClosed = false;

  constructor(options: ScriptOptions) {
    const { session, parent, text = "", name = "script.r8", run, showHelp, onChange } = options;
    this.#session = session;
    this.#display = options.display ?? {};
    this.#onParts = options.onParts;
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
          EditorView.coveredMargins.of(({ scrollDOM }) => {
            const width = scrollDOM.querySelector<HTMLElement>(".cm-gutters")?.offsetWidth ?? 0;
            // The cursor is as wide as 2 pixels.
            return { left: scrollDOM.getBoundingClientRect().left + width + 2, elt: scrollDOM };
          }),
          EditorState.languageData.of(() => [{ commentTokens: { line: "#" } }]),
          history(),
          drawSelection(),
          highlightActiveLine(),
          bracketMatching(),
          closeBrackets(),
          indentUnit.of("  "),
          indentAsTyped((line) => this.#indentation(line)),
          marks,
          steadyCursor,
          suggestions,
          blocks,
          badges,
          rationales,
          this.#client.plugin(this.#uri, "r8"),
          search({ top: true }),
          tips({ session, showHelp }),
          options.tables ? tableLinks(options.tables) : [],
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
  append(text: string): PreparedRun {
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

  /** Connects the script to the server of a session that started r8 again, or that holds the
   * script of another editor. */
  reconnect(): void {
    this.#ran.clear();
    this.#client.disconnect();
    this.#client.connect(this.#transport());
  }

  /**
   * What a run of `part` takes: the selected text, or the statement at the cursor, its cell, or
   * the script. After a statement the cursor
   * goes to the next one, or to a new line where the statement ends the script.
   */
  async prepareRun(part: ScriptPart): Promise<PreparedRun> {
    const { state } = this.view;
    const { from, to, empty, head } = state.selection.main;
    if (part === "script") this.#ran.clear();
    if (part === "script") return this.#taken(0, state.doc.length);
    if (part === "statement" && !empty) {
      return this.#taken(from, to);
    }
    const around = await this.#around(head);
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

  /** Writes the statement `text` below the one at the cursor, with the cursor at its start. Nothing
   * runs. */
  async insertStatement(text: string): Promise<void> {
    const before = this.view.state;
    const { head } = before.selection.main;
    const found = await this.#around(head).catch(() => undefined);
    const { state } = this.view;
    const isSame = state.doc.eq(before.doc);
    const [start, end] = found && isSame ? [offset(state, found.range.start), offset(state, found.range.end)] : [0, 0];
    const cursor = state.selection.main.head;
    const line = state.doc.lineAt(start <= cursor && cursor <= end ? end : cursor);
    const isBlank = line.text.trim() === "";
    this.view.dispatch({
      changes: isBlank ? { from: line.from, to: line.to, insert: text } : { from: line.to, insert: `\n${text}` },
      selection: { anchor: isBlank ? line.from : line.to + 1 },
      annotations: isolateHistory.of("full"),
      scrollIntoView: true,
    });
  }

  /** The places of the statement at `head` and of its cell. */
  async #around(head: number): Promise<SelectionRange | undefined> {
    this.#client.sync();
    const line = this.view.state.doc.lineAt(head);
    const params = {
      textDocument: { uri: this.#uri },
      positions: [{ line: line.number - 1, character: head - line.from }],
    };
    return (await this.#ask<SelectionRange[]>("textDocument/selectionRange", params))[0];
  }

  /** The part of the script from `from` to `to`. */
  #taken(from: number, to: number, { doc } = this.view.state): PreparedRun {
    const text = doc.sliceString(from, to);
    let end = from;
    const ran = (given: OutputDocument) => {
      if (given.kind === "started") {
        const lines = text.split("\n", given.at.end.line);
        end = from + lines.reduce((sum, line) => sum + line.length + 1, given.at.end.character);
      }
      if (given.kind !== "ended" || !given.type_label) return;
      this.#ran.set(doc.sliceString(0, end), given.type_label);
      clearTimeout(this.#later);
      this.#later = setTimeout(() => void this.#show(this.#faults).catch(() => {}), PAUSE);
    };
    return { text, lineIndex: doc.lineAt(from).number - 1, onDocument: ran };
  }

  /**
   * The page of the help of `topic`, of the function at the cursor, or the index for an
   * empty text; `null` where no function has the name or stands there.
   */
  async functionHelpPage(topic?: string): Promise<HelpPage | null> {
    if (topic !== undefined) return this.#ask("r8/help", { function: topic });
    this.#client.sync();
    const plugin = LSPPlugin.get(this.view);
    const position = plugin?.toPosition(this.view.state.selection.main.head);
    return this.#ask("r8/help", { textDocument: { uri: this.#uri }, position });
  }

  /** The errors, the warnings, and the types of `text` as they would stand in the place of the
   * script, which stays as it is and does not run. No cell and no level of a factor is in the
   * answer. */
  analyze(text = this.text): Promise<ScriptAnalysis> {
    return this.#ask("r8/analyze", { textDocument: { uri: this.#uri, languageId: "r8", version: 0, text } });
  }

  /** Analyzes `text` as {@link analyze()} does, with its values hidden. `earlier` holds the
   * `hidden_values` of an earlier answer, whose marks keep their numbers. */
  analyzeWithHiddenValues(text = this.text, earlier: string[] = []): Promise<AnalysisWithHiddenValues> {
    return this.#ask("r8/analyze", {
      textDocument: { uri: this.#uri, languageId: "r8", version: 0, text },
      hidden_values: earlier,
    });
  }

  /** `text`, which holds marks, with the `hiddenValues` that they stand for; or `refused`, the
   * reason for the writer of `text`, where a mark stands for none. */
  restore(text: string, hiddenValues: string[]): Promise<{ text: string } | { refused: string }> {
    return this.#ask("r8/restore", { text, hidden_values: hiddenValues });
  }

  /** Shows `edit` in the script, which changes once the user accepts it. One edit waits at a
   * time. `outcome` is what becomes of it: `outdated` at once, and nothing is shown, where the user
   * typed while r8 read the text of the edit. */
  async proposeEdit(edit: ProposedEdit): Promise<{ outcome: Promise<EditOutcome> }> {
    const { doc } = this.view.state;
    const spans = edit.text ? await codeSpans(this.#session, edit.text) : [];
    if (this.#isClosed || !doc.eq(this.view.state.doc)) return { outcome: Promise.resolve("outdated") };
    return { outcome: new Promise((resolve) => propose(this.view, edit, spans, resolve)) };
  }

  /** Shows the text as `display` states, in place of what it showed before. */
  show(display: ScriptDisplay): void {
    this.#display = display;
    void this.#show(this.#faults).catch(() => {});
  }

  /** Gives the block `metadata` the `fields`, and removes a field of `null`. A script without the block
   * gets one. The rest of the text stays, and the change is one undo of its own. Gives the reason, for
   * the user, where r8 refuses a value, or `null`. */
  async editMetadata(fields: Record<string, MetadataValue | null>): Promise<string | null> {
    const answer = await this.#change("r8/editMetadata", { fields }, isolateHistory.of("full"));
    return answer?.refused ?? null;
  }

  /**
   * Writes the date `today`, such as `2026-12-29`, as the `date_updated` of `metadata`, for a save in place
   * of the text `savedText`. Nothing changes where the script has no such field, or where no statement
   * differs. The date is no step of undo. Gives whether r8 read the script: without that, the next
   * save compares with `savedText` again.
   */
  async writeDateUpdated(savedText: string, today: string): Promise<boolean> {
    const asked = { saved_text: savedText, today };
    return (await this.#change("r8/dateUpdated", asked, Transaction.addToHistory.of(false))) !== null;
  }

  /** Makes the edits that the server answers to `method`, at the places that the user's own changes
   * since then have moved. */
  async #change(
    method: string,
    params: object,
    annotations: Annotation<unknown>,
  ): Promise<{ edits?: Edit[]; refused?: string } | null> {
    this.#client.sync();
    return this.#client.withMapping(async (mapping) => {
      const textDocument = { uri: this.#uri };
      const answer = await this.#ask<{ edits?: Edit[]; refused?: string } | null>(method, { textDocument, ...params });
      const changes = (answer?.edits ?? []).map(({ range, newText }) => ({
        from: mapping.mapPosition(this.#uri, range.start, -1),
        to: mapping.mapPosition(this.#uri, range.end, 1),
        insert: newText,
      }));
      if (!this.#isClosed && changes.length > 0) this.view.dispatch({ changes, annotations });
      return answer;
    });
  }

  destroy(): void {
    this.#isClosed = true;
    this.view.destroy();
  }

  #transport(): Transport {
    this.#handlers = [];
    const handlers = this.#handlers;
    connected.set(this.#session, this);
    return {
      send: (message) => {
        if (connected.get(this.#session) !== this) return;
        const answered = this.#session.sendLspMessage(JSON.parse(message) as LspMessage);
        // A session that starts r8 again tells its page, which calls `reconnect()`.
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

  /** The spaces that the server gives a line that the user began, or a closing bracket on it. */
  async #indentation({ line, character, typed }: TypedLine): Promise<number | null> {
    this.#client.sync();
    const edits = await this.#ask<Edit[] | null>("textDocument/onTypeFormatting", {
      textDocument: { uri: this.#uri },
      position: { line, character },
      ch: typed,
      options: { tabSize: 2, insertSpaces: true },
    });
    return edits?.[0]?.newText.length ?? null;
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
      const [parts, tokens, hints, fixes] = await Promise.all([
        this.#ask<ScriptParts | null>("r8/scriptParts", { textDocument }),
        this.#ask<Tokens | null>("textDocument/semanticTokens/full", { textDocument }),
        this.#ask<Hint[] | null>("textDocument/inlayHint", { textDocument, range }),
        faults.length > 0
          ? this.#ask<Fix[] | null>("textDocument/codeAction", { textDocument, range, context })
          : null,
      ]);
      if (this.#isClosed) return;
      const at = (place: Range["start"], side?: number) => mapping.mapPosition(this.#uri, place, side);
      const colors = colored((tokens?.data ?? []) as number[], at);
      // `///` begins a comment as well.
      const comments = tokensOf((tokens?.data ?? []) as number[]).filter(({ kind }) => kind === "comment");
      const starts = comments.map(({ line, character }) => ({ line, character }));
      const isRationale = (place: Range["start"]) => doc.line(place.line + 1).text.startsWith("///", place.character);
      const said = this.#display.formatsRationales ? starts.filter(isRationale).map((place) => at(place, 1)) : [];
      const shown = faults.map((fault) => this.#fault(fault, fixes ?? [], mapping));
      const both = this.#display.foldsBlocks ? [parts?.metadata?.fields && parts.metadata, parts?.arguments?.arguments && parts.arguments] : [];
      const folded = both.flatMap((b) => (b ? [{ from: at(b.range.start, -1), to: at(b.range.end, 1) }] : []));
      const state = this.view.state;
      const isFolded = (at: number) => folded.some(({ from, to }) => from <= at && at <= to);
      const types = {
        badges: this.#badges(doc, hints ?? [], (place) => at(place, -1)),
        place: this.#display.typesAt ?? "code",
        column: columnOf(state.doc, isFolded),
      };
      this.view.dispatch(setDiagnostics(state, shown), {
        effects: [
          setMarks.of(RangeSet.of(colors, true)),
          setFolded.of(folded),
          setBadges.of(types),
          setRationales.of(said),
        ],
      });
      if (parts) this.#onParts?.(parts);
    });
  }

  /** The type of each statement of `doc`: that of its last run, and else what the text tells. */
  #badges(doc: Text, hints: Hint[], at: (place: Range["start"]) => number): Badge[] {
    const ends = new Map(hints.map((h) => [doc.line(h.position.line + 1).from + h.position.character, h]));
    const text = doc.toString();
    const labels = new Map([...ends].map(([end, { data }]) => [end, data]));
    for (const [before, label] of this.#ran) {
      // The user can have typed on after the end of the statement that ran.
      const isWhole = ends.has(before.length) || /^[ \t]*(#.*)?(\n|$)/.test(text.slice(before.length));
      if (text.startsWith(before) && isWhole) labels.set(before.length, label);
    }
    return [...labels].sort(([a], [b]) => a - b).map(([end, label]) => {
      const { number, from } = doc.lineAt(end);
      return { at: at({ line: number - 1, character: end - from }), label, tip: ends.get(end)?.tooltip };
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
