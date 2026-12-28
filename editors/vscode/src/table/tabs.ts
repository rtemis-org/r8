// The tables of r8 in tabs of the editor: `:view labs` opens one, and so do a table under
// Values and the command on a name of a script. A tab asks r8 for the cells in sight.

import * as vscode from "vscode";
import type { Channel } from "../channel.ts";
import { nameAt, nameOf } from "../text.ts";
import { answer } from "./answer.ts";
import { pageOf } from "./html.ts";
import type { FromPage, Shown, ToPage } from "./messages.ts";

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
    let setting: vscode.Disposable | undefined;
    const panel = openTab(this.#folder, shown.text, vscode.ViewColumn.Active, async (message) => {
      if ("ready" in message) {
        setting ??= followSetting(panel.webview);
        void panel.webview.postMessage({ show: tab.shown } satisfies ToPage);
        return;
      }
      if ("write" in message) {
        await this.#write(message.write);
        return;
      }
      await answer((told) => void panel.webview.postMessage(told), message, tab.shown.output, ENDED, (method, params) =>
        this.#channel.ask(terminal, method, params),
      );
    });
    const tab: Tab = { panel, terminal, shown };
    this.#tabs.add(tab);
    panel.onDidDispose(() => {
      setting?.dispose();
      this.#tabs.delete(tab);
      this.#release(terminal, tab.shown.output);
    });
  }

  #fill(tab: Tab, shown: Shown): void {
    const { output } = tab.shown;
    tab.shown = shown;
    void tab.panel.webview.postMessage({ show: shown } satisfies ToPage);
    this.#release(tab.terminal, output);
  }
}

/** Opens a tab of a table with the title `title` in `column`, and leaves the cursor where it
 * is. `take` hears the page. */
export function openTab(
  folder: vscode.Uri,
  title: string,
  column: vscode.ViewColumn,
  take: (message: FromPage) => Promise<void>,
): vscode.WebviewPanel {
  const panel = vscode.window.createWebviewPanel(VIEW, title, { viewColumn: column, preserveFocus: true }, {
    enableScripts: true,
    localResourceRoots: [folder],
    // A tab in the background keeps its place in the table.
    retainContextWhenHidden: true,
  });
  panel.webview.onDidReceiveMessage(take);
  panel.webview.html = html(folder, panel.webview);
  return panel;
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

/** Whether two tabs would show one table: two texts of one name, or one text. */
function isOne(a: string, b: string): boolean {
  return (nameOf(a) ?? a) === (nameOf(b) ?? b);
}

/** The page of a table in `webview`, whose policy allows the script of the extension's
 * `folder` alone. */
export function html(folder: vscode.Uri, webview: vscode.Webview): string {
  const script = webview.asWebviewUri(vscode.Uri.joinPath(folder, "table.js"));
  const policy = `default-src 'none'; script-src ${webview.cspSource}; style-src 'unsafe-inline'`;
  return pageOf({
    head: `<meta http-equiv="Content-Security-Policy" content="${policy}">`,
    script: `<script src="${script}"></script>`,
  });
}
