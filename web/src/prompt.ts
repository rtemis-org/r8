/** The prompt of a session: a line that runs at Enter, with the lines before it. */

import {
  acceptCompletion,
  autocompletion,
  closeBrackets,
  closeBracketsKeymap,
  type Completion,
  type CompletionContext,
  type CompletionResult,
  startCompletion,
} from "@codemirror/autocomplete";
import { defaultKeymap, history, historyKeymap, insertNewlineAndIndent } from "@codemirror/commands";
import { bracketMatching, indentUnit } from "@codemirror/language";
import { EditorState, RangeSet } from "@codemirror/state";
import { drawSelection, EditorView, gutter, GutterMarker, keymap } from "@codemirror/view";
import { codeTokens } from "./code.ts";
import { colorOf, look, marks, offset, rootOf, setMarks, steadyCursor } from "./look.ts";
import type { Session } from "./session.ts";

export type PromptOptions = {
  /** The session whose values complete a name. */
  session: Session;
  /** The element that takes the prompt, in a shadow root of its own. */
  parent: Element;
  /** Runs a text; `false` where the page cannot run it yet, and the text then stays. */
  run: (text: string) => boolean;
  /** Texts that ran before, the latest last, which the arrows give. */
  ran?: readonly string[];
  /** Called with the text and the place of the cursor, in UTF-16 units, where one changed. */
  changed?: (text: string, cursor: number) => void;
};

/** `r8>` beside the first line, and `>` beside each further one, as at r8's prompt. */
class Mark extends GutterMarker {
  readonly #text: string;

  constructor(text: string) {
    super();
    this.#text = text;
  }

  override toDOM(): Node {
    return document.createTextNode(this.#text);
  }
}
const FIRST = new Mark("r8>");
const FURTHER = new Mark(">");

/** A prompt over a session. Enter runs a whole text, and goes on in a new line of an open one. */
export class Prompt {
  readonly view: EditorView;
  readonly #session: Session;
  readonly #run: (text: string) => boolean;
  /** The texts that ran, the latest last. */
  readonly #ran: string[];
  /** The place among them of the text that the prompt shows, their count for a new text. */
  #shown: number;
  /** The new text, while the prompt shows an earlier one. */
  #draft = "";
  #isAsking = false;
  #isColoring = false;
  #isGone = false;

  constructor({ session, parent, run, ran = [], changed }: PromptOptions) {
    this.#session = session;
    this.#ran = [...ran];
    this.#shown = ran.length;
    this.#run = run;
    const root = rootOf(parent);
    this.view = new EditorView({
      parent: root,
      root,
      state: EditorState.create({
        extensions: [
          autocompletion({ override: [(context) => this.#complete(context)], aboveCursor: true }),
          keymap.of([
            { key: "Enter", run: () => this.#enter(), shift: insertNewlineAndIndent },
            { key: "Tab", run: (view) => acceptCompletion(view) || startCompletion(view) },
            { key: "ArrowUp", run: () => this.#turn(-1) },
            { key: "ArrowDown", run: () => this.#turn(1) },
            ...closeBracketsKeymap,
            ...defaultKeymap,
            ...historyKeymap,
          ]),
          gutter({ class: "r8-prompt", lineMarker: (_, line) => (line.from === 0 ? FIRST : FURTHER) }),
          history(),
          drawSelection(),
          bracketMatching(),
          closeBrackets(),
          indentUnit.of("  "),
          marks,
          steadyCursor,
          EditorView.updateListener.of((u) => {
            if (u.docChanged) void this.#color();
            if (u.docChanged || u.selectionSet) {
              changed?.(u.state.doc.toString(), u.state.selection.main.head);
            }
          }),
          EditorView.lineWrapping,
          EditorView.contentAttributes.of({ "aria-label": "Prompt", spellcheck: "false" }),
          look,
        ],
      }),
    });
  }

  destroy(): void {
    this.#isGone = true;
    this.view.destroy();
  }

  /** Empties the prompt. */
  clear(): void {
    this.#show("");
  }

  #show(insert: string): void {
    const { length } = this.view.state.doc;
    this.view.dispatch({
      changes: { from: 0, to: length, insert },
      selection: { anchor: insert.length },
      scrollIntoView: true,
    });
  }

  /** Gives the text its colors. One question waits for its answer, and then the latest text is
   * asked about, so that the texts between them ask nothing. */
  async #color(): Promise<void> {
    if (this.#isColoring) return;
    this.#isColoring = true;
    let isLatest = false;
    while (!isLatest && !this.#isGone) {
      const { state } = this.view;
      const tokens = await codeTokens(this.#session, state.doc.toString()).catch(() => []);
      isLatest = state.doc.eq(this.view.state.doc);
      if (!isLatest || this.#isGone) continue;
      const colors = tokens.map(({ line, character, length, kind }) => {
        const from = offset(state, { line, character });
        return colorOf[kind].range(from, from + length);
      });
      this.view.dispatch({ effects: setMarks.of(RangeSet.of(colors, true)) });
    }
    this.#isColoring = false;
  }

  #enter(): boolean {
    const { state } = this.view;
    const text = state.doc.toString();
    if (text.trim() === "" || this.#isAsking) return true;
    this.#isAsking = true;
    const answered = this.#session.isComplete(text).then((isWhole) => {
      // A text that changed since the key waits for the next one.
      if (!state.doc.eq(this.view.state.doc)) return;
      if (!isWhole) return void insertNewlineAndIndent(this.view);
      if (!this.#run(text)) return;
      if (this.#ran.at(-1) !== text) this.#ran.push(text);
      this.#shown = this.#ran.length;
      this.#show("");
    });
    void answered.catch(() => {}).finally(() => (this.#isAsking = false));
    return true;
  }

  /** Shows the text that ran before the one shown, or after it, from the first or last line. */
  #turn(by: -1 | 1): boolean {
    const { doc, selection } = this.view.state;
    const line = doc.lineAt(selection.main.head).number;
    const next = this.#shown + by;
    if (line !== (by < 0 ? 1 : doc.lines) || next < 0 || next > this.#ran.length) return false;
    if (this.#shown === this.#ran.length) this.#draft = doc.toString();
    this.#shown = next;
    this.#show(this.#ran[next] ?? this.#draft);
    return true;
  }

  async #complete({ state, pos, explicit }: CompletionContext): Promise<CompletionResult | null> {
    if (!explicit && !/[\p{L}\p{N}_:]$/u.test(state.sliceDoc(Math.max(0, pos - 2), pos))) return null;
    const line = state.doc.lineAt(pos);
    const at = { line: line.number - 1, character: pos - line.from };
    const { completions } = await this.#session.complete(state.doc.toString(), at);
    const [first] = completions;
    if (!first) return null;
    const options = completions.map(({ text, closing, about }): Completion => {
      const apply = (view: EditorView, _: Completion, from: number, to: number) =>
        view.dispatch({
          changes: { from, to, insert: text + closing },
          selection: { anchor: from + text.length },
          userEvent: "input.complete",
        });
      return { label: text, apply, ...(about ? { info: about } : {}) };
    });
    return { from: offset(state, first.at.start), options, filter: false };
  }
}
