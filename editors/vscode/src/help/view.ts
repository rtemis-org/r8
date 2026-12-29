// The help of r8's functions: the view "Functions", which lists them, and the page "Help",
// which shows one. The language server gives every text.

import * as vscode from "vscode";
import type { LanguageClient } from "vscode-languageclient/node";
import { type Place, SidePage } from "../side.ts";
import { EMPTY, pageOf, titled } from "./page.ts";

const OPEN = "r8.openHelp";
const FUNCTIONS = "r8.functions";

/** A function, and what it does. */
type About = { name: string; about: string };

export type Help = {
  /** Reads the list of functions again, from a server that has started or ended. */
  refresh: () => void;
  /** Shows a page that the r8 of a terminal wrote. */
  show: (html: string) => Promise<void>;
};

export function registerHelp(
  context: vscode.ExtensionContext,
  client: () => LanguageClient | undefined,
  start: () => Promise<void>,
): Help {
  const page = new HelpPage();
  const functions = new Functions(client);
  const open = async (named?: unknown) => {
    await start();
    const server = client();
    const of = server && asked(server, named);
    const help = of && (await server.sendRequest<{ html: string } | null>("r8/help", of));
    if (help) {
      await page.show(help.html);
    } else {
      await vscode.commands.executeCommand(`${FUNCTIONS}.focus`);
    }
  };
  context.subscriptions.push(
    page,
    functions,
    vscode.window.registerWebviewViewProvider("r8.help", page),
    vscode.window.registerTreeDataProvider(FUNCTIONS, functions),
    vscode.commands.registerCommand(OPEN, open),
    vscode.window.registerTerminalLinkProvider(new Titles(functions)),
  );
  return { refresh: () => functions.refresh(), show: (html) => page.show(html) };
}

/** What the server is asked for: the help of the function `named`, the list of all where it
 * is empty, or else of the one at
 * the cursor of a script. */
function asked(client: LanguageClient, named: unknown): object | undefined {
  if (typeof named === "string") {
    return { function: named };
  }
  const editor = vscode.window.activeTextEditor;
  if (editor?.document.languageId !== "r8") {
    return undefined;
  }
  const uri = client.code2ProtocolConverter.asUri(editor.document.uri);
  return { textDocument: { uri }, position: editor.selection.active };
}

class HelpPage extends SidePage {
  #help = EMPTY;
  #place: Place = "sideBar";

  constructor() {
    super({ view: "r8.help", title: "Help" });
  }

  /** Shows `help`, and leaves the cursor where it is. */
  async show(help: string): Promise<void> {
    this.#help = help;
    if (this.webview !== undefined) {
      this.fill(this.webview, this.#place);
    }
    await this.open(true);
  }

  protected fill(webview: vscode.Webview, place: Place): void {
    this.#place = place;
    webview.options = { enableScripts: false, enableCommandUris: [OPEN], localResourceRoots: [] };
    webview.html = pageOf(this.#help, place);
  }
}

type TitleLink = vscode.TerminalLink & { named: string };

/** The titles of functions in a terminal, whose names open the help. */
class Titles implements vscode.TerminalLinkProvider<TitleLink> {
  readonly #functions: Functions;

  constructor(functions: Functions) {
    this.#functions = functions;
  }

  async provideTerminalLinks({ line }: vscode.TerminalLinkContext): Promise<TitleLink[]> {
    // The server is asked for no line that has another form.
    const named = /^\w+  \S/.test(line) && titled(line, await this.#functions.getChildren());
    return named ? [{ startIndex: 0, length: named.length, tooltip: "Open Help", named }] : [];
  }

  async handleTerminalLink({ named }: TitleLink): Promise<void> {
    await vscode.commands.executeCommand(OPEN, named);
  }
}

class Functions implements vscode.TreeDataProvider<About>, vscode.Disposable {
  readonly #client: () => LanguageClient | undefined;
  readonly #changed = new vscode.EventEmitter<void>();
  readonly onDidChangeTreeData = this.#changed.event;

  constructor(client: () => LanguageClient | undefined) {
    this.#client = client;
  }

  dispose(): void {
    this.#changed.dispose();
  }

  refresh(): void {
    this.#changed.fire();
  }

  getTreeItem({ name, about }: About): vscode.TreeItem {
    const item = new vscode.TreeItem(name);
    item.id = name;
    item.description = about;
    item.tooltip = `${name} ${about}`;
    item.command = { command: OPEN, title: "Open Help", arguments: [name] };
    return item;
  }

  async getChildren(): Promise<About[]> {
    const answer = await this.#client()?.sendRequest<{ functions: About[] }>("r8/help", {});
    return answer?.functions ?? [];
  }
}
