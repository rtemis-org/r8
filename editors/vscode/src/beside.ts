// What stands beside the last line of each statement: the type of what it gives before it
// runs, and its result once it has run, both at one place.

import { normalize } from "node:path";
import * as vscode from "vscode";
import { InlayHintRefreshRequest, type LanguageClient, type Middleware } from "vscode-languageclient/node";
import type { Channel } from "./channel.ts";
import { besideOf, labelOf, Marks, type Shown } from "./marks.ts";
import type { Drawn } from "./results.ts";

/** The type of what a statement gives, beside its last line. */
type Typed = { line: number; label: string; columns?: string };

/** The part of an inlay hint of the protocol that r8's server gives. */
type Hint = { position: { line: number }; label: string; tooltip?: string };

export class Besides implements vscode.Disposable {
  readonly #marks = new Marks<vscode.Terminal>();
  // Both stand after the end of the line, the type first, since VS Code draws the texts at one
  // place in the order in which their decorations were made. A text before that end would lie
  // inside the box of a bracket there and inside a selection, and move the cursor behind it.
  readonly #type = vscode.window.createTextEditorDecorationType({
    after: { margin: "0 0 0 2em", fontWeight: "100", color: new vscode.ThemeColor("r8.typeForeground") },
  });
  readonly #result = vscode.window.createTextEditorDecorationType({ after: { margin: "0 0 0 2em" } });
  readonly #all: vscode.Disposable[];
  /** The types of each document, as its server gave them last. */
  readonly #types = new WeakMap<vscode.TextDocument, Typed[]>();
  readonly #client: () => LanguageClient | undefined;

  constructor(channel: Channel, client: () => LanguageClient | undefined) {
    this.#client = client;
    this.#all = [
      this.#type,
      this.#result,
      channel.onDidChange(({ terminal, input }) => {
        const open = new Map(vscode.workspace.textDocuments.map((d) => [d.uri.toString(), d]));
        this.#marks.take(terminal, input, (uri) => linesOf(open.get(uri)));
        this.#draw();
      }),
      channel.onDidReset((terminal) => {
        this.#marks.reset(terminal);
        this.#draw();
      }),
      vscode.window.onDidCloseTerminal((terminal) => {
        this.#marks.close(terminal);
        this.#draw();
      }),
      vscode.workspace.onDidChangeTextDocument(({ document, contentChanges }) => {
        if (document.languageId === "r8" && contentChanges.length > 0) {
          this.#marks.edit(document.uri.toString(), contentChanges, linesOf(document));
          void this.#read(document);
        }
      }),
      vscode.workspace.onDidOpenTextDocument((document) => {
        this.#marks.open(document.uri.toString(), linesOf(document));
      }),
      vscode.window.onDidChangeVisibleTextEditors(() => this.#readAll()),
      vscode.workspace.onDidChangeConfiguration((e) => {
        if (e.affectsConfiguration("r8.showTypes") || e.affectsConfiguration("r8.showResults")) {
          this.#readAll();
        }
      }),
      vscode.commands.registerCommand("r8.clearResults", () => {
        this.#marks.clear();
        this.#draw();
      }),
    ];
  }

  dispose(): void {
    for (const each of this.#all) {
      each.dispose();
    }
  }

  /** Keeps the place of a text that was sent to `terminal`, which stands at `range` of
   * `document`, with blank lines around it at most. */
  sent(terminal: vscode.Terminal, text: string, document: vscode.TextDocument, range?: vscode.Range): void {
    const all = document.getText(range);
    const line = (range?.start.line ?? 0) + (/^\s*/.exec(all)?.[0].split("\n").length ?? 1) - 1;
    const lines = linesOf(document).slice(line, line + text.split("\n").length);
    const isWhole = lines.join("\n").trim() === text;
    this.#marks.send(terminal, text, document.uri.toString(), isWhole ? line : undefined);
  }

  /** What tells the statement in `terminal` that drew a chart from other statements of
   * scripts. */
  drawer(terminal: vscode.Terminal, { lines, script, title = "" }: Drawn): string | undefined {
    if (script) {
      const uri = vscode.Uri.file(normalize(script.path)).toString();
      return this.#marks.drawerOfFile(uri, script.lines, title);
    }
    return this.#marks.drawer(terminal, lines, title);
  }

  /** Forgets the texts that wait for `terminal`, which do not run. */
  dropped(terminal: vscode.Terminal): void {
    this.#marks.drop(terminal);
  }

  /** VS Code itself draws no type. */
  readonly middleware: Middleware = { provideInlayHints: () => [] };

  /** Reads the types from the server of `client` when it starts and each time it knows more, and
   * takes them away where no server runs. */
  follow(client: LanguageClient | undefined): void {
    client?.onRequest(InlayHintRefreshRequest.type, () => this.#readAll());
    this.#readAll();
  }

  #readAll(): void {
    for (const document of new Set(vscode.window.visibleTextEditors.map((e) => e.document))) {
      if (document.languageId === "r8") {
        void this.#read(document);
      }
    }
  }

  /** Reads the types of `document` and draws. Until the answer comes, VS Code moves what
   * is drawn with the text; the answer to a text that has changed since is left out. */
  async #read(document: vscode.TextDocument): Promise<void> {
    const { version } = document;
    const client = isOn("showTypes") ? this.#client() : undefined;
    const end = document.lineAt(document.lineCount - 1).range.end;
    const asked = client?.sendRequest<Hint[] | null>("textDocument/inlayHint", {
      textDocument: { uri: client.code2ProtocolConverter.asUri(document.uri) },
      range: { start: { line: 0, character: 0 }, end: { line: end.line, character: end.character } },
    });
    // A server that has ended gives no types.
    const hints = await asked?.catch(() => null);
    if (document.version === version) {
      const typed = (h: Hint) => ({ line: h.position.line, label: h.label, columns: h.tooltip });
      this.#types.set(document, (hints ?? []).map(typed));
      this.#draw();
    }
  }

  #draw(): void {
    for (const editor of vscode.window.visibleTextEditors) {
      const { document } = editor;
      if (document.languageId !== "r8") {
        continue;
      }
      const results = isOn("showResults") ? this.#marks.shown(document.uri.toString()) : [];
      const beside = besideOf(this.#types.get(document) ?? [], results);
      const inside = beside.filter((b) => b.line < document.lineCount);
      const typed = inside.flatMap(({ line, type }) => (type === undefined ? [] : [typeAt(line, type, document)]));
      editor.setDecorations(this.#type, typed);
      const ran = inside.flatMap(({ line, result }) => (result === undefined ? [] : [resultAt(line, result, document)]));
      editor.setDecorations(this.#result, ran);
    }
  }
}

const isOn = (setting: string) => vscode.workspace.getConfiguration("r8").get(setting, true);

function typeAt(line: number, { label, columns }: Typed, document: vscode.TextDocument): vscode.DecorationOptions {
  return decorationAt(line, document, { contentText: label }, columns === undefined ? [] : [columns]);
}

function resultAt(line: number, result: Shown, document: vscode.TextDocument): vscode.DecorationOptions {
  const text = { contentText: labelOf(result), color: new vscode.ThemeColor(colorOf(result)) };
  return decorationAt(line, document, text, result.messages, result.cause);
}

/** `after` behind the end of `line`, with `cause` and then the texts `told` at the pointer. */
function decorationAt(
  line: number,
  document: vscode.TextDocument,
  after: vscode.ThemableDecorationAttachmentRenderOptions,
  told: readonly string[],
  cause = "",
): vscode.DecorationOptions {
  const { end } = document.lineAt(line).range;
  // A code block shows the messages as they are, without links and commands.
  const hover = new vscode.MarkdownString().appendText(cause);
  for (const text of told) {
    hover.appendCodeblock(text, "text");
  }
  return {
    range: new vscode.Range(end, end),
    hoverMessage: hover.value === "" ? undefined : hover,
    renderOptions: { after },
  };
}

function colorOf(result: Shown): string {
  if (result.cause !== undefined) {
    return "disabledForeground";
  }
  return result.state === "failed" ? "editorError.foreground" : "r8.resultForeground";
}

function linesOf(document: vscode.TextDocument): string[];
function linesOf(document: vscode.TextDocument | undefined): string[] | undefined;
function linesOf(document: vscode.TextDocument | undefined): string[] | undefined {
  return document?.getText().split(/\r?\n/);
}
