// The editor "r8 Table": the table of a CSV, TSV, Parquet, or `.r8d` file in a tab. An r8 of
// the tab's own reads the file, again after each change, and ends with the tab.

import { type ChildProcess, spawn } from "node:child_process";
import * as path from "node:path";
import * as vscode from "vscode";
import { createMessageConnection, type MessageConnection, StreamMessageReader, StreamMessageWriter } from "vscode-jsonrpc/node";
import type { Runnable } from "../extension.ts";
import { pathInScript } from "../text.ts";
import { answer } from "./answer.ts";
import type { Arranged, FromPage, Shown, ToPage } from "./messages.ts";
import { followSetting, html } from "./tabs.ts";

/** The editors of files, one that VS Code offers beside its text editor, and one that it
 * opens for files that hold no text. */
const EDITORS = ["r8.table", "r8.binaryTable"];
/** How long a file rests after a change before it is read again, in milliseconds. */
const REST = 500;

const ENDED = "r8 has ended. Close this tab and open the file again.";
const READS = "r8 reads the file…";
const NO_FILE =
  "This file must be saved on this computer's disk before r8 can show it. Save a copy of it in a folder, and open the copy.";
const NO_TRUST =
  "r8 reads the file once you trust this folder. Run the command `Workspaces: Manage Workspace Trust` to trust it.";
const CHANGED = "The file has changed, and the tab shows its new rows.";
const KEPT =
  "The file has changed, and r8 could not read it. The tab shows the rows from before, and r8 reads the file again at its next change.";
const UNSAVED = "Another tab holds changes of this file that are not saved. This tab shows the saved file.";

/** What r8 gave of the file: its table, or `null` and why. */
type Read = { output: number | null; message: string; statement: string };

/** Registers the editors, whose r8 is the program that `find` gives. */
export function registerFiles(context: vscode.ExtensionContext, find: () => Promise<Runnable>): void {
  const provider: vscode.CustomReadonlyEditorProvider = {
    openCustomDocument: (uri) => ({ uri, dispose: () => {} }),
    resolveCustomEditor: ({ uri }, panel) => {
      new FileTab(uri, panel, context.extensionUri, find);
    },
  };
  const options = { webviewOptions: { retainContextWhenHidden: true } };
  context.subscriptions.push(
    ...EDITORS.map((id) => vscode.window.registerCustomEditorProvider(id, provider, options)),
  );
}

class FileTab {
  readonly #uri: vscode.Uri;
  readonly #page: vscode.Webview;
  readonly #find: () => Promise<Runnable>;
  readonly #held: vscode.Disposable[] = [];
  #process: ChildProcess | undefined;
  #connection: MessageConnection | undefined;
  #shown: Shown | undefined;
  #rest: NodeJS.Timeout | undefined;
  /** Whether r8 reads the file, and whether the file has changed since that read began. */
  #isRead = false;
  #isLate = false;
  #isClosed = false;

  constructor(uri: vscode.Uri, panel: vscode.WebviewPanel, folder: vscode.Uri, find: () => Promise<Runnable>) {
    this.#uri = uri;
    this.#page = panel.webview;
    this.#find = find;
    panel.onDidDispose(() => this.#close());
    this.#page.options = { enableScripts: true, localResourceRoots: [folder] };
    this.#held.push(this.#page.onDidReceiveMessage((message: FromPage) => this.#take(message)));
    this.#page.html = html(folder, this.#page);
  }

  #close(): void {
    this.#isClosed = true;
    clearTimeout(this.#rest);
    this.#held.forEach((each) => each.dispose());
    this.#connection?.dispose();
    this.#process?.kill();
  }

  async #take(message: FromPage): Promise<void> {
    if ("ready" in message) {
      this.#held.push(followSetting(this.#page));
      await this.#start();
    } else if ("openText" in message) {
      await vscode.commands.executeCommand("vscode.openWith", this.#uri, "default");
    } else if ("write" in message) {
      const content = `${message.write}\n`;
      await vscode.window.showTextDocument(await vscode.workspace.openTextDocument({ language: "r8", content }));
    } else if (this.#shown !== undefined) {
      await answer((told) => this.#tell(told), message, this.#shown.output, ENDED, (method, params) =>
        this.#ask(method, params),
      );
    }
  }

  #tell(message: ToPage): void {
    if (!this.#isClosed) {
      void this.#page.postMessage(message);
    }
  }

  #refuse(refused: string): void {
    this.#tell({ refused, isText: /\.(csv|tsv)$/i.test(this.#uri.path) });
  }

  async #ask<T>(method: string, params: object): Promise<T | undefined> {
    try {
      return (await this.#connection?.sendRequest<T | null>(method, params)) ?? undefined;
    } catch {
      return undefined;
    }
  }

  async #start(): Promise<void> {
    if (this.#uri.scheme !== "file") {
      this.#refuse(NO_FILE);
      return;
    }
    if (!vscode.workspace.isTrusted) {
      this.#refuse(NO_TRUST);
      this.#held.push(vscode.workspace.onDidGrantWorkspaceTrust(() => this.#start()));
      return;
    }
    const { program, fault } = await this.#find();
    if (this.#isClosed) {
      return;
    }
    if (program === undefined) {
      this.#refuse(fault);
      return;
    }
    const file = this.#uri.fsPath;
    // The folder in which a new script runs.
    const folder = vscode.workspace.workspaceFolders?.[0]?.uri.fsPath;
    const started = spawn(program, ["table-server", pathInScript(file, folder)], {
      cwd: folder ?? path.dirname(file),
      stdio: ["pipe", "pipe", "ignore"],
    });
    const connection = createMessageConnection(
      new StreamMessageReader(started.stdout),
      new StreamMessageWriter(started.stdin),
    );
    [this.#process, this.#connection] = [started, connection];
    const end = () => {
      connection.dispose();
      this.#connection = undefined;
      if (this.#shown === undefined) {
        this.#refuse(ENDED);
      } else {
        this.#tell({ note: ENDED });
      }
    };
    started.on("error", end);
    connection.onClose(end);
    connection.onError(() => started.kill());
    connection.onNotification("r8/arranged", ({ output, ...arranged }: Arranged & { output: number }) => {
      if (output === this.#shown?.output) {
        this.#tell({ arranged });
      }
    });
    connection.listen();
    this.#watch();
    await this.#read();
  }

  /** Reads the file again once it has rested after a change. */
  #watch(): void {
    // The file's own name could hold the characters of a pattern.
    const beside = new vscode.RelativePattern(vscode.Uri.joinPath(this.#uri, ".."), "*");
    const watcher = vscode.workspace.createFileSystemWatcher(beside);
    const follow = (changed: vscode.Uri) => {
      if (changed.fsPath === this.#uri.fsPath) {
        clearTimeout(this.#rest);
        this.#rest = setTimeout(() => void this.#read(), REST);
      }
    };
    this.#held.push(watcher, watcher.onDidChange(follow), watcher.onDidCreate(follow), watcher.onDidDelete(follow));
  }

  async #read(): Promise<void> {
    if (this.#isRead) {
      this.#isLate = true;
      return;
    }
    this.#isRead = true;
    const slow = setTimeout(() => this.#shown === undefined && this.#tell({ note: READS }), 300);
    const read = await this.#ask<Read>("r8/read", {});
    clearTimeout(slow);
    this.#isRead = false;
    if (read !== undefined) {
      this.#show(read);
    }
    if (this.#isLate) {
      this.#isLate = false;
      await this.#read();
    }
  }

  #show({ output, message, statement }: Read): void {
    const last = this.#shown;
    if (output === null) {
      if (last === undefined) {
        this.#refuse(message);
      } else {
        this.#tell({ note: `${KEPT}\n${message}` });
      }
      return;
    }
    const isUnsaved = vscode.workspace.textDocuments.some((d) => d.isDirty && d.uri.toString() === this.#uri.toString());
    const notes = [last && CHANGED, isUnsaved && UNSAVED, message].filter(Boolean);
    this.#shown = { output, text: path.basename(this.#uri.fsPath), note: notes.join("\n"), reads: statement };
    this.#tell({ show: this.#shown });
    if (last !== undefined) {
      void this.#ask("r8/close", { output: last.output });
    }
  }
}
