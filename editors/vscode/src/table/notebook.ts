// The tables of a notebook in tabs beside it: "Open viewer" in the status bar of a cell opens
// one, and so do `:view labs` in a cell of r8 and `labs.view()` in one of Python. A tab asks the
// session of the notebook for the cells in sight,
// through the extension Jupyter, which sends each question once the cells before it have run.

import * as vscode from "vscode";
import { answer } from "./answer.ts";
import type { Arranged, FromPage, Shown, ToPage } from "./messages.ts";
import { ENDED, NOT_RUNNING, type OfTable, PATIENCE, questionOf, tableOf, titleOf, WAITS } from "./outputs.ts";
import { followSetting, openTab } from "./tabs.ts";

const COMMAND = "r8.openViewer";
/** The parts of the extension Jupyter that a tab uses. */
type Kernel = {
  executeCode(code: string, token: vscode.CancellationToken): AsyncIterable<{ items: vscode.NotebookCellOutputItem[] }>;
};
type Jupyter = { kernels: { getKernel(notebook: vscode.Uri): Thenable<Kernel | undefined> } };

type Of = { name: string } | { output: number };
type Opened = { output: number; text: string; plain_filter?: string } | { message: string };

export function registerNotebooks(context: vscode.ExtensionContext): void {
  const tabs = new Map<string, Tab>();
  const open = (notebook: vscode.NotebookDocument, label: string, of: Of) => {
    const key = `${notebook.uri}\n${label}`;
    let tab = tabs.get(key);
    if (tab === undefined) {
      tab = new Tab(context.extensionUri, notebook, label, () => tabs.delete(key));
      tabs.set(key, tab);
    }
    void tab.open(of);
  };
  const changed = new vscode.EventEmitter<void>();
  context.subscriptions.push(
    changed,
    vscode.commands.registerCommand(COMMAND, (notebook: vscode.NotebookDocument, name: string) => open(notebook, name, { name })),
    vscode.notebooks.registerNotebookCellStatusBarItemProvider("jupyter-notebook", {
      onDidChangeCellStatusBarItems: changed.event,
      provideCellStatusBarItems: (cell) => {
        const names = new Set(tablesOf(cell).flatMap(({ table }) => table ?? []));
        return [...names].map((name) => {
          const title = names.size === 1 ? "Open viewer" : `Open viewer of ${name}`;
          const item = new vscode.NotebookCellStatusBarItem(`$(table) ${title}`, vscode.NotebookCellStatusBarAlignment.Left);
          item.tooltip = `Opens ${name} in a tab, where it can be sorted and filtered`;
          item.command = { command: COMMAND, title, arguments: [cell.notebook, name] };
          return item;
        });
      },
    }),
    vscode.workspace.onDidChangeNotebookDocument(({ notebook, cellChanges }) => {
      const cells = cellChanges.filter((c) => c.outputs !== undefined).map((c) => c.cell);
      for (const cell of cells) {
        for (const of of tablesOf(cell)) {
          if (of.view !== undefined) {
            open(notebook, titleOf(of, cell.document.getText()), { output: of.view });
          }
        }
      }
      if (cells.length > 0) {
        changed.fire();
      }
    }),
  );
}

/** What r8 says of the outputs of `cell` that are tables. */
function tablesOf(cell: vscode.NotebookCell): OfTable[] {
  return cell.outputs.flatMap(({ metadata }) => tableOf(metadata) ?? []);
}

/** A tab with a table of `notebook`, which another one can take the place of. */
class Tab {
  readonly #notebook: vscode.NotebookDocument;
  /** The language of the notebook's cells: `r8`, or `python`. */
  readonly #language: string;
  readonly #panel: vscode.WebviewPanel;
  #isClosed = false;
  #kernel: Kernel | undefined;
  #shown: Shown | undefined;
  readonly #isReady: Promise<void>;

  constructor(folder: vscode.Uri, notebook: vscode.NotebookDocument, label: string, onClose: () => void) {
    this.#notebook = notebook;
    const cells = notebook.getCells().filter((c) => c.kind === vscode.NotebookCellKind.Code);
    this.#language = cells.some((c) => c.document.languageId === "python") ? "python" : "r8";
    let setting: vscode.Disposable | undefined;
    let ready = () => {};
    this.#isReady = new Promise((resolve) => (ready = resolve));
    this.#panel = openTab(folder, label, vscode.ViewColumn.Beside, async (message: FromPage) => {
      if ("ready" in message) {
        setting ??= followSetting(this.#panel.webview);
        ready();
      } else if ("write" in message) {
        await this.#write(message.write);
      } else if (this.#shown !== undefined) {
        await answer((told) => this.#tell(told), message, this.#shown.output, ENDED, (method, params) => this.#ask(method, params));
      }
    });
    this.#panel.onDidDispose(() => {
      this.#isClosed = true;
      setting?.dispose();
      onClose();
      void this.#release();
    });
  }

  /** Shows the table that `of` names to the kernel of the notebook. */
  async open(of: Of): Promise<void> {
    this.#panel.reveal(undefined, true);
    await this.#isReady;
    const jupyter = await vscode.extensions.getExtension<Jupyter>("ms-toolsai.jupyter")?.activate();
    this.#kernel = await jupyter?.kernels.getKernel(this.#notebook.uri);
    const opened = await this.#ask<Opened>("r8/open", of);
    if (opened === undefined || "message" in opened) {
      this.#tell({ refused: opened?.message ?? NOT_RUNNING, isText: false });
      return;
    }
    this.#shown = { ...opened, note: "", ofNotebook: true };
    this.#tell({ show: this.#shown });
  }

  #tell(told: ToPage): void {
    if (!this.#isClosed) {
      void this.#panel.webview.postMessage(told);
    }
  }

  async #release(): Promise<void> {
    if (this.#shown !== undefined) {
      await this.#ask("r8/close", { output: this.#shown.output });
    }
  }

  /** The kernel's answer, or `undefined` where no kernel gives one. */
  async #ask<T>(method: string, params: object): Promise<T | undefined> {
    let hasNote = false;
    const slow = setTimeout(() => {
      hasNote = true;
      this.#tell({ note: WAITS });
    }, PATIENCE);
    const { token } = new vscode.CancellationTokenSource();
    try {
      const code = questionOf(this.#language, method, params);
      for await (const { items } of this.#kernel?.executeCode(code, token) ?? []) {
        const item = items.find(({ mime }) => mime === "application/json");
        if (item !== undefined) {
          const result = JSON.parse(new TextDecoder().decode(item.data)) as T | null;
          if (method === "r8/arrange" && result !== null) {
            this.#tell({ arranged: result as unknown as Arranged });
          }
          return result ?? undefined;
        }
      }
    } catch {
      // The kernel has ended, or the user has not let r8 ask it.
    } finally {
      clearTimeout(slow);
      if (hasNote) {
        this.#tell({ note: "" });
      }
    }
    return undefined;
  }

  /** Writes `statement` into a new cell below the one that the cursor is in. Nothing runs. */
  async #write(statement: string): Promise<void> {
    const { uri } = this.#notebook;
    const shown = vscode.window.visibleNotebookEditors.find((e) => e.notebook === this.#notebook);
    const editor = await vscode.window.showNotebookDocument(this.#notebook, { viewColumn: shown?.viewColumn });
    const at = editor.selection.end;
    const cell = new vscode.NotebookCellData(vscode.NotebookCellKind.Code, statement, this.#language);
    const edit = new vscode.WorkspaceEdit();
    edit.set(uri, [vscode.NotebookEdit.insertCells(at, [cell])]);
    if (await vscode.workspace.applyEdit(edit)) {
      editor.selection = new vscode.NotebookRange(at, at + 1);
      editor.revealRange(editor.selection);
    }
  }
}
