// The pane of charts: a view at the right of the window, or a tab beside the script in an
// editor that keeps that place for itself, as Cursor does. Its page holds the library that
// draws, opens no connection, and takes each chart as a document.

import * as vscode from "vscode";
import { type Chart, History } from "./history.ts";
import type { Format, FromPage, ToPage } from "./messages.ts";

/** The view's name, and the tab's. */
const VIEW = "r8.charts";
/** The command that an editor makes for a view container of an extension that it takes. */
const OPEN_CONTAINER = "workbench.view.extension.r8-charts";

/** Shows a chart by its document, the JSON text that `@rtemis/draw` takes, and leaves the
 * cursor where it is. */
export type ShowChart = (document: string, from?: Omit<Chart, "document">) => Promise<void>;

export function registerCharts(context: vscode.ExtensionContext): ShowChart {
  const pane = new Pane(context.extensionUri);
  const command = (name: string, run: () => unknown) =>
    vscode.commands.registerCommand(name, run);
  context.subscriptions.push(
    pane,
    vscode.window.registerWebviewViewProvider(VIEW, pane),
    command("r8.showCharts", () => pane.open(false)),
    command("r8.previousChart", () => pane.move(-1)),
    command("r8.nextChart", () => pane.move(1)),
    command("r8.saveChart", () => pane.save()),
  );
  return (document, from) => pane.add({ ...from, document });
}

class Pane implements vscode.WebviewViewProvider, vscode.Disposable {
  readonly #folder: vscode.Uri;
  readonly #history = new History();
  /** Whether the editor took the view container. */
  readonly #hasView: Promise<boolean>;
  #shown: vscode.WebviewView | vscode.WebviewPanel | undefined;
  /** Takes the page's answer to a request to save. */
  #saved: ((answer: FromPage | undefined) => void) | undefined;

  constructor(folder: vscode.Uri) {
    this.#folder = folder;
    this.#hasView = Promise.resolve(vscode.commands.getCommands()).then(async (names) => {
      const hasView = names.includes(OPEN_CONTAINER);
      await vscode.commands.executeCommand("setContext", "r8.hasChartView", hasView);
      return hasView;
    });
  }

  dispose(): void {
    if (this.#shown !== undefined && "reveal" in this.#shown) {
      this.#shown.dispose();
    }
  }

  async add(chart: Chart): Promise<void> {
    this.#history.add(chart);
    await this.#update();
    await this.open(true);
  }

  async move(step: -1 | 1): Promise<void> {
    this.#history.move(step);
    await this.#update();
  }

  async open(preserveFocus: boolean): Promise<void> {
    if (await this.#hasView) {
      await vscode.commands.executeCommand(`${VIEW}.focus`, { preserveFocus });
    } else if (this.#shown !== undefined && "reveal" in this.#shown) {
      this.#shown.reveal(undefined, preserveFocus);
    } else {
      const place = { viewColumn: vscode.ViewColumn.Beside, preserveFocus };
      this.#fill(vscode.window.createWebviewPanel(VIEW, "Charts", place), "editor");
    }
  }

  resolveWebviewView(view: vscode.WebviewView): void {
    this.#fill(view, "sideBar");
  }

  /** Writes the shown chart into a file that the user names. */
  async save(): Promise<void> {
    const chart = this.#history.current;
    const page = this.#shown?.webview;
    if (chart === undefined || page === undefined) {
      return;
    }
    // The first format is the dialog's default. An SVG holds each point as a text.
    const formats = { "SVG image": ["svg"], "PNG image": ["png"] };
    const isLong = chart.document.length > 200_000;
    const folder = vscode.workspace.workspaceFolders?.[0]?.uri;
    const name = `chart.${isLong ? "png" : "svg"}`;
    const file = await vscode.window.showSaveDialog({
      ...(folder && { defaultUri: vscode.Uri.joinPath(folder, name) }),
      filters: isLong ? Object.fromEntries(Object.entries(formats).reverse()) : formats,
    });
    if (file === undefined) {
      return;
    }
    const format: Format = file.path.toLowerCase().endsWith(".png") ? "png" : "svg";
    this.#saved?.(undefined);
    const answer = await new Promise<FromPage | undefined>((resolve) => {
      this.#saved = resolve;
      void page.postMessage({ save: format } satisfies ToPage);
    });
    if (answer !== undefined && "saved" in answer) {
      const bytes = Buffer.from(answer.saved, format === "png" ? "base64" : "utf8");
      await vscode.workspace.fs.writeFile(file, bytes);
    } else if (answer !== undefined && "fault" in answer) {
      void vscode.window.showErrorMessage(`The chart was not saved. ${answer.fault}`);
    }
  }

  /** Puts the page into `shown`, a new view or tab. */
  #fill(shown: vscode.WebviewView | vscode.WebviewPanel, place: "sideBar" | "editor"): void {
    this.#shown = shown;
    const { webview } = shown;
    webview.options = { enableScripts: true, localResourceRoots: [this.#folder] };
    webview.onDidReceiveMessage((message: FromPage) => {
      if ("ready" in message) {
        void this.#update();
      } else {
        this.#saved?.(message);
      }
    });
    shown.onDidDispose(() => {
      this.#saved?.(undefined);
      if (this.#shown === shown) {
        this.#shown = undefined;
      }
    });
    const script = webview.asWebviewUri(vscode.Uri.joinPath(this.#folder, "chart.js"));
    webview.html = html(script.toString(), webview.cspSource, place);
  }

  /** Gives the page the chart to show, and the buttons their state. */
  async #update(): Promise<void> {
    const { current, hasPrevious, hasNext, place } = this.#history;
    if (this.#shown !== undefined) {
      const show = current ? { document: current.document, title: current.title, place } : null;
      void this.#shown.webview.postMessage({ show } satisfies ToPage);
    }
    const states = { hasChart: current !== undefined, hasPrevious, hasNext };
    for (const [name, state] of Object.entries(states)) {
      await vscode.commands.executeCommand("setContext", `r8.${name}`, state);
    }
  }
}

/** The page, whose policy allows the extension's own script alone. The library writes the
 * styles of its tooltips into the page, so styles are open. */
function html(script: string, source: string, place: string): string {
  return `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src ${source}; style-src 'unsafe-inline'">
<title>Charts</title>
<style>
html, body { height: 100%; margin: 0; padding: 0; overflow: hidden; }
body { display: flex; flex-direction: column; background: var(--vscode-${place}-background); }
#title { padding: 4px 12px; color: var(--vscode-descriptionForeground); font: 12px var(--vscode-editor-font-family); overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
#text { padding: 8px 12px; overflow-wrap: anywhere; }
#chart { flex: 1; min-height: 0; }
[hidden] { display: none; }
</style>
</head>
<body data-place="${place}">
<div id="title" hidden></div>
<div id="text" role="status"></div>
<div id="chart" role="img" aria-label="Chart" hidden></div>
<script src="${script}"></script>
</body>
</html>`;
}
