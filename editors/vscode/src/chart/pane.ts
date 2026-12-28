// The view of charts: a view at the right of the window, or a tab beside the script in an
// editor that keeps that place for itself, as Cursor does. Its page holds the library that
// draws, opens no connection, shows every pane, and takes each chart as a document.

import * as vscode from "vscode";
import { type Place, SidePage } from "../side.ts";
import type { Chart } from "./history.ts";
import type { Format, FromPage, Shown, ToPage } from "./messages.ts";
import { Panes, SIDES } from "./panes.ts";

/** The view's name, and the tab's. */
const VIEW = "r8.charts";

const FULL =
  "The chart is not drawn, since every pane is locked and none has room for another one. Unlock or close a pane, and run the statement again.";

/** Shows a chart, and leaves the cursor where it is. */
export type ShowChart = (chart: Chart) => Promise<void>;

export function registerCharts(context: vscode.ExtensionContext): ShowChart {
  const page = new ChartsPage(context.extensionUri);
  const command = (name: string, run: () => unknown) =>
    vscode.commands.registerCommand(name, run);
  context.subscriptions.push(
    page,
    vscode.window.registerWebviewViewProvider(VIEW, page),
    command("r8.showCharts", () => page.open(false)),
    command("r8.previousChart", () => page.change((panes) => panes.history.move(-1))),
    command("r8.nextChart", () => page.change((panes) => panes.history.move(1))),
    command("r8.saveChart", () => page.save()),
    command("r8.splitChartsBelow", () => page.change((panes) => panes.split("below"))),
    command("r8.splitChartsRight", () => page.change((panes) => panes.split("right"))),
    command("r8.moveChartBelow", () => page.change((panes) => panes.send("below"))),
    command("r8.moveChartRight", () => page.change((panes) => panes.send("right"))),
    command("r8.deleteChart", () => page.change((panes) => panes.delete())),
    command("r8.lockChart", () => page.change((panes) => panes.lock(true))),
    command("r8.unlockChart", () => page.change((panes) => panes.lock(false))),
    command("r8.closeChartPane", () => page.change((panes) => panes.close())),
  );
  return (chart) => page.add(chart);
}

class ChartsPage extends SidePage {
  readonly #folder: vscode.Uri;
  readonly #panes = new Panes();
  /** The chart that the page draws in each pane. */
  #drawn = new Map<number, Chart | undefined>();
  /** What the page says over the panes, until the next chart or act of the user. */
  #note: string | undefined;
  /** The states of the buttons that the editor holds. */
  readonly #states = new Map<string, boolean>();
  /** Takes the page's answer to a request to save. */
  #saved: ((answer: FromPage | undefined) => void) | undefined;

  constructor(folder: vscode.Uri) {
    super({ view: VIEW, title: "Charts" });
    this.#folder = folder;
  }

  async add(chart: Chart): Promise<void> {
    this.#note = this.#panes.add(chart) === undefined ? FULL : undefined;
    await this.#update();
    await this.open(true);
  }

  /** Changes the panes as the user asked, and shows them. */
  async change(act: (panes: Panes) => void): Promise<void> {
    this.#note = undefined;
    act(this.#panes);
    await this.#update();
  }

  /** Writes the chart of the active pane into a file that the user names. */
  async save(): Promise<void> {
    const { active: pane, history } = this.#panes;
    const chart = history.current;
    const page = this.webview;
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
      void page.postMessage({ save: format, pane } satisfies ToPage);
    });
    if (answer !== undefined && "saved" in answer) {
      const bytes = Buffer.from(answer.saved, format === "png" ? "base64" : "utf8");
      await vscode.workspace.fs.writeFile(file, bytes);
    } else if (answer !== undefined && "fault" in answer) {
      void vscode.window.showErrorMessage(`The chart was not saved. ${answer.fault}`);
    }
  }

  protected fill(webview: vscode.Webview, place: Place): void {
    webview.options = { enableScripts: true, localResourceRoots: [this.#folder] };
    webview.onDidReceiveMessage((message: FromPage) => {
      if ("saved" in message || "fault" in message) {
        this.#saved?.(message);
      } else if ("copy" in message) {
        const { history } = this.#panes.all.find(({ pane }) => pane === message.copy) ?? this.#panes;
        void vscode.env.clipboard.writeText(history.current?.code ?? "");
      } else {
        this.#take(message);
      }
    });
    const script = webview.asWebviewUri(vscode.Uri.joinPath(this.#folder, "chart.js"));
    webview.html = html(script.toString(), webview.cspSource, place);
  }

  protected override closed(): void {
    this.#saved?.(undefined);
  }

  /** Takes what the page tells of itself, or what the user did in it. */
  #take(message: Exclude<FromPage, { saved: string } | { fault: string } | { copy: number }>): void {
    if ("ready" in message || "size" in message) {
      if ("size" in message) {
        this.#panes.size = message.size;
      } else {
        this.#drawn.clear();
      }
      void this.#update();
      return;
    }
    void this.change((panes) => {
      if ("move" in message) {
        panes.move(message.move, message.share);
      } else if ("activate" in message) {
        panes.activate(message.activate);
      } else if ("lock" in message) {
        panes.activate(message.lock);
        panes.lock(message.isLocked);
      } else if ("send" in message) {
        panes.activate(message.send);
        panes.send(message.side);
      } else if ("delete" in message) {
        panes.activate(message.delete);
        panes.delete();
      } else {
        panes.activate(message.close);
        panes.close();
      }
    });
  }

  /** Gives the page the panes to show, and the buttons their state. */
  async #update(): Promise<void> {
    const { layout, active, all, history } = this.#panes;
    if (this.webview !== undefined) {
      const panes = all.map(({ pane, history: { current, place }, isLocked }): Shown => {
        const isDrawn = this.#drawn.has(pane) && this.#drawn.get(pane) === current;
        const sides = SIDES.filter((side) => this.#panes.canSplit(side, pane));
        const shown = { pane, title: current?.title, code: current?.code, place, isLocked, sides };
        return isDrawn ? shown : { ...shown, document: current?.document ?? null };
      });
      this.#drawn = new Map(all.map(({ pane, history: { current } }) => [pane, current]));
      void this.webview.postMessage({ layout, active, panes, note: this.#note } satisfies ToPage);
    }
    const { current, hasPrevious, hasNext } = history;
    const states = {
      hasChart: current !== undefined,
      hasPrevious,
      hasNext,
      hasChartPanes: all.length > 1,
      isChartLocked: this.#panes.isLocked,
      canSplitChartsBelow: this.#panes.canSplit("below"),
      canSplitChartsRight: this.#panes.canSplit("right"),
    };
    for (const [name, state] of Object.entries(states)) {
      if (this.#states.get(name) !== state) {
        this.#states.set(name, state);
        await vscode.commands.executeCommand("setContext", `r8.${name}`, state);
      }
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
body { background: var(--vscode-${place}-background); }
#panes { position: relative; height: 100%; }
.pane { position: absolute; box-sizing: border-box; display: flex; flex-direction: column; border: 1px solid transparent; outline: none; overflow: hidden; }
.pane:focus-visible { border-color: var(--vscode-focusBorder); }
header { display: flex; align-items: center; min-height: 24px; padding: 0 4px 0 11px; color: var(--vscode-descriptionForeground); }
/* Among several panes, the active one alone shows its buttons. Another shows them under the
 * pointer and the focus, and a closed lock always. */
.active header { color: var(--vscode-foreground); outline: 1px solid var(--vscode-contrastActiveBorder, transparent); outline-offset: -1px; }
.inactive header:not(:hover, :focus-within) button:not([aria-pressed="true"]) { opacity: 0; }
.place { flex: 1; min-width: 0; font-size: 12px; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
button { padding: 2px; border: 0; border-radius: 4px; color: var(--vscode-icon-foreground); background: none; cursor: pointer; }
button:disabled { opacity: 0.4; cursor: default; }
button:hover:enabled { background: var(--vscode-toolbar-hoverBackground); }
button[aria-expanded="true"] { background: var(--vscode-toolbar-activeBackground); }
button:focus-visible { outline: 1px solid var(--vscode-focusBorder); }
svg { display: block; width: 16px; height: 16px; fill: none; stroke: currentColor; stroke-width: 1.1; }
.text { padding: 8px 11px; overflow-wrap: anywhere; }
.empty { color: var(--vscode-descriptionForeground); }
.code { position: absolute; inset: 24px 0 0 0; background: var(--vscode-${place}-background); }
.code pre { box-sizing: border-box; height: 100%; margin: 0 32px 0 0; padding: 8px 0 8px 11px; overflow: auto; color: var(--vscode-editor-foreground); font: var(--vscode-editor-font-size, 12px) / 1.5 var(--vscode-editor-font-family); user-select: text; }
.code button { position: absolute; top: 6px; right: 6px; }
.chart { flex: 1; min-height: 0; }
.border { position: absolute; background: var(--vscode-widget-border, var(--vscode-editorGroup-border, transparent)) content-box; box-sizing: border-box; outline: none; touch-action: none; }
.border.right { padding: 0 2px; cursor: ew-resize; }
.border.below { padding: 2px 0; cursor: ns-resize; }
.border:hover, .border:focus-visible { background-color: var(--vscode-sash-hoverBorder, var(--vscode-focusBorder)); }
#note { position: absolute; inset: auto 0 0 0; padding: 8px 12px; color: var(--vscode-notifications-foreground); background: var(--vscode-notifications-background); border-top: 1px solid var(--vscode-focusBorder); }
[hidden] { display: none; }
</style>
</head>
<body data-place="${place}">
<div id="panes"></div>
<div id="note" role="status" hidden></div>
<script src="${script}"></script>
</body>
</html>`;
}
