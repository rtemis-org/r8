// The tables of r8 in tabs of the editor: `:view labs` opens one, and so do a table under
// Values and the command on a name of a script. A tab asks r8 for the cells in sight.

import * as vscode from "vscode";
import type { Channel } from "../channel.ts";
import { nameAt, nameOf } from "../text.ts";
import type { Condition, FromPage, Page, RoleStyles, Shown, ToPage } from "./messages.ts";

const VIEW = "r8.table";

/** Writes a statement into the script of the window. */
export type Write = (statement: string) => Promise<void>;

export function registerTables(context: vscode.ExtensionContext, channel: Channel, write: Write): void {
  const tables = new Tables(context.extensionUri, channel, write);
  context.subscriptions.push(
    tables,
    vscode.commands.registerCommand("r8.viewTable", (name?: unknown, terminal?: vscode.Terminal) =>
      typeof name === "string" ? tables.open(name, terminal) : tables.openAtCursor(),
    ),
  );
}

const ENDED =
  "The rows cannot be filtered or sorted, since r8 has ended. Start r8 again, run the script, and open the table with `:view`.";

type Tab = { panel: vscode.WebviewPanel; terminal: vscode.Terminal; shown: Shown };

class Tables implements vscode.Disposable {
  readonly #folder: vscode.Uri;
  readonly #channel: Channel;
  readonly #write: Write;
  readonly #tabs = new Set<Tab>();
  readonly #held: vscode.Disposable[];

  constructor(folder: vscode.Uri, channel: Channel, write: Write) {
    this.#folder = folder;
    this.#channel = channel;
    this.#write = write;
    this.#held = [
      channel.onDidView(({ terminal, output, text }) => this.#show(terminal, { output, text, note: "" })),
      channel.onDidArrange(({ terminal, output, arranged }) => {
        const tab = [...this.#tabs].find((t) => t.terminal === terminal && t.shown.output === output);
        void tab?.panel.webview.postMessage({ arranged } satisfies ToPage);
      }),
      channel.onDidChange(({ terminal, input }) => {
        if (input.hasEnded) {
          const names = new Set(input.statements.map((s) => s.name));
          for (const tab of this.#tabs) {
            const name = nameOf(tab.shown.text);
            if (tab.terminal === terminal && name !== undefined && names.has(name)) {
              void this.#renew(tab, name);
            }
          }
        }
      }),
    ];
  }

  dispose(): void {
    for (const each of [...this.#held, ...[...this.#tabs].map((t) => t.panel)]) {
      each.dispose();
    }
  }

  /** Shows the table that `name` holds in the r8 of `terminal`, or of the one in front. */
  async open(name: string, terminal = this.#front()): Promise<void> {
    if (terminal === undefined) {
      void vscode.window.showErrorMessage(
        `\`${name}\` has no value yet, since no r8 runs in this window. Run the statement that makes the table first.`,
      );
      return;
    }
    const output = await this.#take(terminal, name);
    if (output === undefined) {
      void vscode.window.showErrorMessage(
        `\`${name}\` must hold a table in r8's terminal. Run the statement that makes the table first.`,
      );
      return;
    }
    this.#show(terminal, { output, text: name, note: "" });
  }

  async openAtCursor(): Promise<void> {
    const editor = vscode.window.activeTextEditor;
    if (editor?.document.languageId !== "r8") {
      return;
    }
    const { line, character } = editor.selection.active;
    const name = nameAt(editor.document.lineAt(line).text, character);
    if (name === undefined) {
      void vscode.window.showErrorMessage("The cursor must stand on the name of a table, such as `labs`.");
      return;
    }
    await this.open(name);
  }

  #front(): vscode.Terminal | undefined {
    const { sessions } = this.#channel;
    return sessions.find((t) => t === vscode.window.activeTerminal) ?? sessions[0];
  }

  /** The number under which the r8 of `terminal` keeps the table of `name` for a tab. */
  async #take(terminal: vscode.Terminal, name: string): Promise<number | undefined> {
    const answer = await this.#channel.ask<{ output: number | null }>(terminal, "r8/open", { name });
    return answer?.output ?? undefined;
  }

  #release(terminal: vscode.Terminal, output: number): void {
    void this.#channel.ask(terminal, "r8/close", { output });
  }

  /** Gives `tab` the latest table of `name`, the one it shows. */
  async #renew(tab: Tab, name: string): Promise<void> {
    const output = await this.#take(tab.terminal, name);
    if (output === undefined) {
      const note = `\`${name}\` holds no table any more. This is its last one.`;
      void tab.panel.webview.postMessage({ note } satisfies ToPage);
    } else if (this.#tabs.has(tab)) {
      this.#fill(tab, { output, text: tab.shown.text, note: `\`${name}\` has a new table since the tab was opened.` });
    } else {
      this.#release(tab.terminal, output);
    }
  }

  /** Shows a table in the tab of its text, or in a new one. */
  #show(terminal: vscode.Terminal, shown: Shown): void {
    const open = [...this.#tabs].find((t) => t.terminal === terminal && isOne(t.shown.text, shown.text));
    if (open !== undefined) {
      open.panel.reveal(undefined, true);
      this.#fill(open, shown);
      return;
    }
    const place = { viewColumn: vscode.ViewColumn.Active, preserveFocus: true };
    const panel = vscode.window.createWebviewPanel(VIEW, shown.text, place, {
      enableScripts: true,
      localResourceRoots: [this.#folder],
      // A tab in the background keeps its place in the table.
      retainContextWhenHidden: true,
    });
    const tab: Tab = { panel, terminal, shown };
    this.#tabs.add(tab);
    let setting: vscode.Disposable | undefined;
    panel.onDidDispose(() => {
      setting?.dispose();
      this.#tabs.delete(tab);
      this.#release(terminal, tab.shown.output);
    });
    panel.webview.onDidReceiveMessage(async (message: FromPage) => {
      if ("ready" in message) {
        setting ??= followSetting(panel.webview);
        void panel.webview.postMessage({ show: tab.shown } satisfies ToPage);
        return;
      }
      if ("write" in message) {
        await this.#write(message.write);
        return;
      }
      await answer(panel.webview, message, tab.shown.output, ENDED, (method, params) =>
        this.#channel.ask(terminal, method, params),
      );
    });
    panel.webview.html = html(this.#folder, panel.webview);
  }

  #fill(tab: Tab, shown: Shown): void {
    const { output } = tab.shown;
    tab.shown = shown;
    void tab.panel.webview.postMessage({ show: shown } satisfies ToPage);
    this.#release(tab.terminal, output);
  }
}

/** Tells `page` whether the headers show the distribution of each column, by the setting, and
 * again after each change of the setting. */
export function followSetting(page: vscode.Webview): vscode.Disposable {
  const setting = "showDistributions";
  const tell = () => {
    const distributions = vscode.workspace.getConfiguration("r8").get(setting, false);
    void page.postMessage({ distributions } satisfies ToPage);
  };
  tell();
  return vscode.workspace.onDidChangeConfiguration((e) => {
    if (e.affectsConfiguration(`r8.${setting}`)) {
      tell();
    }
  });
}

/** Asks r8, by `ask`, for what the page of the table `output` asks for by `message`, and gives
 * it to the page, or `ended` where r8 cannot arrange the rows since it has ended. */
export async function answer(
  page: vscode.Webview,
  message: FromPage,
  output: number,
  ended: string,
  ask: <T>(method: string, params: object) => Promise<T | undefined>,
): Promise<void> {
  if ("arrange" in message) {
    // The rows come later, by a notification.
    if ((await ask("r8/arrange", { output, ...message.arrange })) === undefined) {
      const arranged = { ...message.arrange, rows: null, total: 0, message: ended, statement: null };
      void page.postMessage({ arranged } satisfies ToPage);
    }
  } else if ("styles" in message) {
    const styles = await ask<RoleStyles>("r8/role_styles", {});
    if (styles !== undefined) {
      void page.postMessage({ styles } satisfies ToPage);
    }
  } else if ("condition" in message) {
    const condition = (await ask<Condition>("r8/condition", { output, ...message.condition })) ?? null;
    void page.postMessage({ condition, number: message.number } satisfies ToPage);
  } else if ("ask" in message) {
    const found = (await ask<Page>("r8/page", message.ask)) ?? null;
    void page.postMessage({ page: found, id: message.id } satisfies ToPage);
  }
}

/** Whether two tabs would show one table: two texts of one name, or one text. */
function isOne(a: string, b: string): boolean {
  return (nameOf(a) ?? a) === (nameOf(b) ?? b);
}

/** The page of a table in `webview`, whose policy allows the script of the extension's
 * `folder` alone. */
export function html(folder: vscode.Uri, webview: vscode.Webview): string {
  const script = webview.asWebviewUri(vscode.Uri.joinPath(folder, "table.js"));
  const source = webview.cspSource;
  return `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src ${source}; style-src 'unsafe-inline'">
<title>Table</title>
<style id="roles"></style>
<style>
html, body { height: 100%; margin: 0; padding: 0; overflow: hidden; }
body { display: flex; flex-direction: column; background: var(--vscode-editor-background); color: var(--vscode-editor-foreground); font: var(--vscode-editor-font-size) var(--vscode-editor-font-family); font-variant-ligatures: none; }
#sample { position: absolute; visibility: hidden; }
#band { flex: none; padding: 4px 0; background: var(--vscode-editorWidget-background); border-bottom: 1px solid var(--vscode-editorWidget-border, var(--vscode-panel-border)); }
#title { padding: 4px 12px; overflow: hidden; text-overflow: ellipsis; white-space: pre; }
/* The title, the field, and a text take a third of the tab at most, and a low tab keeps a line
 * of the text. */
#note, #message { max-height: max(1.4em, 33vh - 7em); padding: 2px 12px 4px; overflow: auto; white-space: pre-wrap; }
#note { color: var(--vscode-descriptionForeground); }
#note:empty, #message:empty { display: none; }
#bar { display: flex; align-items: center; gap: 1ch; padding: 2px 12px 4px; }
#field { position: relative; flex: 0 1 60ch; min-width: 10ch; color: var(--vscode-input-foreground); }
/* The text of the field is drawn by the layer over it, in its colors. */
#filter { box-sizing: border-box; width: 100%; padding: 2px 6px; font: inherit; color: transparent; caret-color: var(--vscode-input-foreground); background: var(--vscode-input-background); border: 1px solid var(--vscode-input-border, var(--vscode-panel-border)); }
#filter::selection { color: transparent; background: var(--vscode-editor-selectionBackground); }
#layer { position: absolute; inset: 3px 7px; overflow: hidden; pointer-events: none; white-space: pre; }
#colors { width: max-content; }
/* The colors of the terminal, where r8's prompt has the same ones. */
.code-function { color: var(--vscode-terminal-ansiBlue); }
.code-string { color: var(--vscode-terminal-ansiGreen); }
.code-number, .code-constant { color: var(--vscode-terminal-ansiCyan); }
.code-word { color: var(--vscode-terminal-ansiMagenta); }
.code-session_value, .code-parameter { color: var(--vscode-terminal-ansiYellow); }
.code-unknown, .code-error { color: var(--vscode-terminal-ansiRed); }
.code-error { text-decoration: underline; }
.code-comment { color: var(--vscode-descriptionForeground); }
#completions { position: absolute; z-index: 3; top: 100%; min-width: 24ch; max-width: 90vw; max-height: min(20em, 50vh); overflow: auto; color: var(--vscode-editorSuggestWidget-foreground); background: var(--vscode-editorSuggestWidget-background); border: 1px solid var(--vscode-editorSuggestWidget-border, var(--vscode-panel-border)); }
#completions [role="option"] { display: flex; justify-content: space-between; gap: 3ch; padding: 1px 6px; white-space: pre; cursor: pointer; }
#completions [role="option"]:hover { background: var(--vscode-list-hoverBackground); }
#completions [aria-selected="true"], #completions [aria-selected="true"] .muted { color: var(--vscode-editorSuggestWidget-selectedForeground); background: var(--vscode-editorSuggestWidget-selectedBackground); }
#filter::placeholder { color: var(--vscode-input-placeholderForeground); }
#refusal { padding: 8px 12px; overflow: auto; white-space: pre-wrap; }
body:not(.refused) > #refusal, .refused > :not(#refusal), .empty > #band { display: none; }
#why { margin-bottom: 12px; }
#write, #open-text { padding: 2px 10px; font: inherit; white-space: nowrap; color: var(--vscode-button-secondaryForeground); background: var(--vscode-button-secondaryBackground); border: 1px solid var(--vscode-button-border, transparent); }
#write:enabled, #open-text { cursor: pointer; }
#write:enabled:hover, #open-text:hover { background: var(--vscode-button-secondaryHoverBackground); }
#write:disabled { opacity: 0.5; }
#filter:focus-visible, #write:focus-visible, #open-text:focus-visible { outline: 1px solid var(--vscode-focusBorder); outline-offset: -1px; }
#filter[aria-invalid="true"] { border-color: var(--vscode-errorForeground); outline-color: var(--vscode-errorForeground); }
#count { white-space: pre; }
#grid { flex: 1; margin-top: 10px; min-height: 0; overflow: auto; outline: none; }
#sight { position: sticky; top: 0; left: 0; overflow: hidden; }
.line, .cell, .corner, .row-number { position: absolute; top: 0; box-sizing: border-box; }
.line { height: var(--row); line-height: var(--row); }
.header, .corner { z-index: 1; background: var(--vscode-editor-background); }
.header .cell { cursor: pointer; }
.header { border: solid var(--vscode-panel-border); border-width: 1px 0; }
.cell { height: 100%; padding: 0 1ch; overflow: hidden; text-overflow: ellipsis; white-space: pre; }
.cell > div { overflow: hidden; text-overflow: ellipsis; }
.number { text-align: right; }
.name { font-weight: bold; }
/* The blocks of the two lines overlap, so the element is translucent and its color is not. */
.plot { position: absolute; bottom: 4px; left: 1ch; right: 1ch; line-height: 1; white-space: pre; opacity: 0.7; }
.muted, .row-number { color: color-mix(in srgb, var(--vscode-editor-foreground) 70%, transparent); }
.row-number { padding-right: 1ch; height: 100%; text-align: right; background: var(--vscode-editor-background); }
.corner { height: 100%; }
.line:not(.header):hover { background: var(--vscode-list-hoverBackground); }
#chosen { outline: 1px solid var(--vscode-focusBorder); outline-offset: -1px; }
</style>
</head>
<body class="empty">
<div id="sample" aria-hidden="true">${"0".repeat(100)}</div>
<div id="refusal"><div id="why" role="status"></div><button id="open-text" type="button">Open as Text</button></div>
<div id="band">
<div id="title"></div>
<div id="note" role="status"></div>
<div id="bar">
<label for="filter">Filter</label>
<div id="field">
<input id="filter" type="text" placeholder="age >= 18" spellcheck="false" autocomplete="off" aria-describedby="message" role="combobox" aria-autocomplete="list" aria-controls="completions" aria-expanded="false">
<div id="layer" aria-hidden="true"><div id="colors"></div></div>
<div id="completions" role="listbox" aria-label="Completions" hidden></div>
</div>
<button id="write" type="button" disabled title="Adds this filter and this order to the script as a statement, below the statement at the cursor. Nothing runs.">Write into Script</button>
<span id="count" role="status"></span>
</div>
<div id="message" role="status"></div>
</div>
<div id="grid" role="grid" tabindex="0" aria-activedescendant="chosen"><div id="space"><div id="sight"></div></div></div>
<script src="${script}"></script>
</body>
</html>`;
}
