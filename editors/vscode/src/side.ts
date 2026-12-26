// A page of the extension: a view at the right of the window, or a tab beside the script
// in an editor that keeps that place for itself, as Cursor does.

import * as vscode from "vscode";

/** Where a page stands, by the name that VS Code's theme gives the colors of that place. */
export type Place = "sideBar" | "editor";

type Shown = vscode.WebviewView | vscode.WebviewPanel;

/** The names of a page. */
export type PageNames = {
  /** Its view, and the kind of its tab. */
  view: string;
  /** The title of its tab. */
  title: string;
};

let hasPanes: Promise<boolean> | undefined;

/** Whether the editor took the container of the views, `r8-panes`, whose command it then has. The
 * views show where the context `r8.hasPanes` holds, or where the container is the open one at the
 * right: a reloaded window draws it before r8 starts, and draws no view that comes later. */
function takesPanes(): Promise<boolean> {
  hasPanes ??= Promise.resolve(vscode.commands.getCommands()).then(async (all) => {
    const has = all.includes("workbench.view.extension.r8-panes");
    await vscode.commands.executeCommand("setContext", "r8.hasPanes", has);
    return has;
  });
  return hasPanes;
}

export abstract class SidePage implements vscode.WebviewViewProvider, vscode.Disposable {
  readonly #names: PageNames;
  #shown: Shown | undefined;

  constructor(names: PageNames) {
    this.#names = names;
    void takesPanes();
  }

  /** The page, where it is open. */
  protected get webview(): vscode.Webview | undefined {
    return this.#shown?.webview;
  }

  /** Writes the page into `webview`, that of a new view or tab. */
  protected abstract fill(webview: vscode.Webview, place: Place): void;

  /** The view or the tab has closed. */
  protected closed(): void {}

  dispose(): void {
    if (this.#shown !== undefined && "reveal" in this.#shown) {
      this.#shown.dispose();
    }
  }

  async open(preserveFocus: boolean): Promise<void> {
    const { view, title } = this.#names;
    if (await takesPanes()) {
      // The focus of a view opens it, and leaves the other views of the container as they are.
      await vscode.commands.executeCommand(`${view}.focus`, { preserveFocus });
    } else if (this.#shown !== undefined && "reveal" in this.#shown) {
      this.#shown.reveal(undefined, preserveFocus);
    } else {
      const place = { viewColumn: vscode.ViewColumn.Beside, preserveFocus };
      this.#take(vscode.window.createWebviewPanel(view, title, place), "editor");
    }
  }

  resolveWebviewView(view: vscode.WebviewView): void {
    this.#take(view, "sideBar");
  }

  #take(shown: Shown, place: Place): void {
    this.#shown = shown;
    shown.onDidDispose(() => {
      this.closed();
      if (this.#shown === shown) {
        this.#shown = undefined;
      }
    });
    this.fill(shown.webview, place);
  }
}
