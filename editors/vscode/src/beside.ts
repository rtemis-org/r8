// The result of each statement, drawn beside its last line once it has run.

import * as vscode from "vscode";
import type { LanguageClient, Middleware } from "vscode-languageclient/node";
import type { Channel } from "./channel.ts";
import { labelOf, Marks, type Shown } from "./marks.ts";

const SETTING = "r8.showResults";

export class Results implements vscode.Disposable {
  readonly #marks = new Marks<vscode.Terminal>();
  readonly #beside = vscode.window.createTextEditorDecorationType({ after: { margin: "0 0 0 2em" } });
  readonly #all: vscode.Disposable[];
  /** The lines of each text whose types are left out, joined by commas. */
  readonly #covered = new Map<string, string>();
  readonly #client: () => LanguageClient | undefined;

  constructor(channel: Channel, client: () => LanguageClient | undefined) {
    this.#client = client;
    this.#all = [
      this.#beside,
      channel.onDidChange(({ terminal, input }) => {
        const open = new Map(vscode.workspace.textDocuments.map((d) => [d.uri.toString(), d]));
        this.#marks.take(terminal, input, (uri) => linesOf(open.get(uri)));
        this.#draw();
      }),
      vscode.window.onDidCloseTerminal((terminal) => {
        this.#marks.close(terminal);
        this.#draw();
      }),
      vscode.workspace.onDidChangeTextDocument(({ document, contentChanges }) => {
        if (document.languageId === "r8" && contentChanges.length > 0) {
          this.#marks.edit(document.uri.toString(), contentChanges, linesOf(document));
          this.#draw();
        }
      }),
      vscode.workspace.onDidOpenTextDocument((document) => {
        this.#marks.open(document.uri.toString(), linesOf(document));
      }),
      vscode.window.onDidChangeVisibleTextEditors(() => this.#draw()),
      vscode.workspace.onDidChangeConfiguration((e) => {
        if (e.affectsConfiguration(SETTING)) {
          this.#draw();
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

  /** Leaves out the type of a line whose result stands beside it. */
  readonly middleware: Middleware = {
    provideInlayHints: async (document, range, token, next) => {
      const hints = await next(document, range, token);
      const covered = new Set(this.#shown(document).filter(isCurrent).map((s) => s.line));
      return hints?.filter((h) => !covered.has(h.position.line));
    },
  };

  #shown(document: vscode.TextDocument): Shown[] {
    const isOn = vscode.workspace.getConfiguration("r8").get("showResults", true);
    return isOn ? this.#marks.shown(document.uri.toString()) : [];
  }

  #draw(): void {
    for (const editor of vscode.window.visibleTextEditors) {
      const { document } = editor;
      if (document.languageId !== "r8") {
        continue;
      }
      const shown = this.#shown(document).filter((s) => s.line < document.lineCount);
      editor.setDecorations(this.#beside, shown.map((s) => decorationOf(s, document)));
      const uri = document.uri.toString();
      const covered = shown.filter(isCurrent).map((s) => s.line).join();
      if ((this.#covered.get(uri) ?? "") !== covered) {
        this.#covered.set(uri, covered);
        const hints = this.#client()?.getFeature("textDocument/inlayHint").getProvider(document);
        hints?.onDidChangeInlayHints.fire();
      }
    }
  }
}

const isCurrent = (s: Shown) => s.cause === undefined;

function decorationOf(shown: Shown, document: vscode.TextDocument): vscode.DecorationOptions {
  const color = shown.cause !== undefined
    ? "disabledForeground"
    : shown.state === "failed"
      ? "editorError.foreground"
      : "editorCodeLens.foreground";
  const { end } = document.lineAt(shown.line).range;
  // A code block shows the messages as they are, without links and commands.
  const hover = new vscode.MarkdownString().appendText(shown.cause ?? "");
  for (const message of shown.messages) {
    hover.appendCodeblock(message, "text");
  }
  return {
    range: new vscode.Range(end, end),
    hoverMessage: hover.value === "" ? undefined : hover,
    renderOptions: { after: { contentText: labelOf(shown), color: new vscode.ThemeColor(color) } },
  };
}

function linesOf(document: vscode.TextDocument): string[];
function linesOf(document: vscode.TextDocument | undefined): string[] | undefined;
function linesOf(document: vscode.TextDocument | undefined): string[] | undefined {
  return document?.getText().split(/\r?\n/);
}
