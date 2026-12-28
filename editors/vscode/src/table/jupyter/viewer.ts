// The viewer of tables for JupyterLab and Notebook, an extension of one file: a button on the
// output of a table opens the table in a tab beside the notebook, and so do `:view` and Python's `view()`. The tab
// asks r8's kernel for the cells in sight, over a comm.

import { answer } from "../answer.ts";
import { pageOf } from "../html.ts";
import type { Arranged, FromPage, ToPage } from "../messages.ts";
import { ENDED, NOT_RUNNING, type OfTable, PATIENCE, titleOf, WAITS } from "../outputs.ts";
import type { Actions, App, Cell, Modules, Panel, Tracker, Widget } from "./lab.ts";

/** The script of the page, which the build puts here. */
declare const PAGE: string;

/** The colors and the fonts of the page, each by the variable of JupyterLab that gives it. */
const LOOK = {
  "editor-background": "layout-color0",
  "editor-foreground": "content-font-color1",
  "editor-font-family": "code-font-family",
  "editor-font-size": "code-font-size",
  "editor-selectionBackground": "editor-selected-focused-background",
  "editorWidget-background": "layout-color1",
  "editorSuggestWidget-background": "layout-color1",
  "editorSuggestWidget-foreground": "content-font-color1",
  "editorSuggestWidget-selectedBackground": "brand-color1",
  "editorSuggestWidget-selectedForeground": "ui-inverse-font-color1",
  "panel-border": "border-color2",
  "input-background": "layout-color0",
  "input-foreground": "content-font-color1",
  "input-placeholderForeground": "content-font-color3",
  "list-hoverBackground": "layout-color2",
  "button-secondaryBackground": "layout-color2",
  "button-secondaryHoverBackground": "layout-color3",
  "button-secondaryForeground": "content-font-color1",
  descriptionForeground: "content-font-color2",
  errorForeground: "error-color1",
  focusBorder: "brand-color1",
  "terminal-ansiBlue": "mirror-editor-def-color",
  "terminal-ansiGreen": "mirror-editor-string-color",
  "terminal-ansiCyan": "mirror-editor-number-color",
  "terminal-ansiMagenta": "mirror-editor-keyword-color",
  "terminal-ansiYellow": "mirror-editor-variable-2-color",
  "terminal-ansiRed": "mirror-editor-error-color",
};

/** `document` in the theme of JupyterLab. */
function dress({ documentElement, body }: Document): void {
  const theme = getComputedStyle(document.body);
  for (const [name, of] of Object.entries(LOOK)) {
    documentElement.style.setProperty(`--vscode-${name}`, theme.getPropertyValue(`--jp-${of}`));
  }
  const isLight = document.body.dataset["jpThemeLight"] !== "false";
  body.classList.toggle("vscode-light", isLight);
  body.classList.toggle("vscode-dark", !isLight);
}

type Told = { opened: { output: number; text: string } } | { arranged: Arranged } | { id: number; result: never };

/** A tab with a table, which another one can take the place of. */
class Tab {
  readonly widget: Widget;
  readonly #frame = document.createElement("iframe");
  readonly #insert: (statement: string) => void;
  /** Ends the connection to the kernel. */
  #close = () => {};
  #ask = async <T>(_method: string, _params: object): Promise<T | undefined> => undefined;
  #shown: ToPage | undefined;
  #output = 0;
  #isReady = false;

  constructor(widget: Widget, insert: (statement: string) => void) {
    this.widget = widget;
    this.#insert = insert;
    this.#frame.style.cssText = "border: 0; width: 100%; height: 100%";
    const api = "function acquireVsCodeApi() { return { postMessage: (m) => parent.postMessage(m, '*') }; }";
    // A closing tag in the script's texts would end its element.
    const script = PAGE.replaceAll("</script", "<\\/script");
    this.#frame.srcdoc = pageOf({ head: "", script: `<script>${api}\n${script}</script>` });
    this.#frame.addEventListener("load", () => this.dress());
    widget.node.append(this.#frame);
    const take = ({ source, data }: MessageEvent<FromPage>) => {
      if (source === this.#frame.contentWindow) {
        void this.#take(data);
      }
    };
    window.addEventListener("message", take);
    widget.disposed.connect(() => {
      window.removeEventListener("message", take);
      this.#close();
    });
  }

  dress(): void {
    if (this.#frame.contentDocument !== null) {
      dress(this.#frame.contentDocument);
    }
  }

  /** Shows the table that `of` names to the kernel of `panel`. */
  open(panel: Panel, of: { name: string } | { output: number }): void {
    this.#close();
    const kernel = panel.sessionContext.session?.kernel;
    const comm = kernel?.createComm("r8.table");
    if (comm === undefined) {
      this.#show({ refused: NOT_RUNNING, isText: false });
      return;
    }
    const waiting = new Map<number, (result: never | undefined) => void>();
    let last = 0;
    this.#ask = (method, params) =>
      new Promise((resolve) => {
        if (comm.isDisposed) {
          resolve(undefined);
          return;
        }
        // r8's own kernel answers while a cell runs.
        const isLate = () => kernel?.name !== "r8" && this.#tell({ note: WAITS });
        const slow = setTimeout(isLate, PATIENCE);
        waiting.set(++last, (result) => {
          clearTimeout(slow);
          this.#tell({ note: "" });
          resolve(result);
        });
        comm.send({ id: last, method, params });
      });
    this.#close = () => {
      if (!comm.isDisposed) {
        comm.close();
      }
    };
    comm.onMsg = ({ content }) => {
      const told = content.data as Told;
      if ("opened" in told) {
        this.#output = told.opened.output;
        this.#show({ show: { ...told.opened, note: "", ofNotebook: true } });
      } else if ("arranged" in told) {
        this.#tell({ arranged: told.arranged });
      } else {
        waiting.get(told.id)?.(told.result ?? undefined);
        waiting.delete(told.id);
      }
    };
    comm.onClose = ({ content }) => {
      const { message } = (content.data ?? {}) as { message?: string };
      if (message !== undefined) {
        this.#show({ refused: message, isText: false });
      }
      waiting.forEach((resolve) => resolve(undefined));
    };
    comm.open(of);
  }

  /** Shows a table or a message, once the page is there. */
  #show(shown: ToPage): void {
    this.#shown = shown;
    if (this.#isReady) {
      this.#tell(shown);
    }
  }

  #tell(told: ToPage): void {
    this.#frame.contentWindow?.postMessage(told, "*");
  }

  async #take(message: FromPage): Promise<void> {
    if ("ready" in message) {
      this.#isReady = true;
      this.#tell({ distributions: true });
      if (this.#shown !== undefined) {
        this.#tell(this.#shown);
      }
    } else if ("write" in message) {
      this.#insert(message.write);
    } else {
      await answer((told) => this.#tell(told), message, this.#output, ENDED, this.#ask);
    }
  }
}

function activate(app: App, tracker: Tracker, { NotebookActions }: { NotebookActions: Actions }, make: () => Widget): void {
  const tabs = new Map<string, Tab>();
  const open = (panel: Panel, label: string, of: { name: string } | { output: number }) => {
    const key = `r8-table-${panel.id}-${label}`;
    let tab = tabs.get(key);
    if (tab === undefined) {
      const widget = make();
      Object.assign(widget, { id: key });
      Object.assign(widget.title, { label, caption: `${label}, a table of r8`, closable: true });
      tab = new Tab(widget, (statement) => {
        NotebookActions.insertBelow(panel.content);
        const { activeCell } = panel.content as unknown as { activeCell: { model: { sharedModel: { setSource(text: string): void } } } };
        activeCell.model.sharedModel.setSource(statement);
      });
      tabs.set(key, tab);
      widget.disposed.connect(() => tabs.delete(key));
      // The window of Notebook has one place for a document, and one below it.
      const isLab = app.name === "JupyterLab";
      const beside = [...tabs].find(([k, t]) => k !== key && k.startsWith(`r8-table-${panel.id}-`) && t.widget.isAttached)?.[1];
      const place = beside === undefined ? { mode: "split-right", ref: panel.id } : { mode: "tab-after", ref: beside.widget.id };
      app.shell.add(widget, isLab ? "main" : "down", place);
    }
    app.shell.activateById(key);
    app.shell.expandDown?.(key);
    tab.open(panel, of);
  };

  /** What r8 says of the output that holds `node`. */
  const ofNode = (panel: Panel, node: HTMLElement): OfTable | undefined => {
    const cell = panel.content.widgets.find((c) => c.node.contains(node));
    const at = cell?.outputArea?.widgets.findIndex((w) => w.node.contains(node)) ?? -1;
    return at < 0 ? undefined : cell?.model.outputs?.get(at)?.metadata.r8;
  };
  const addButtons = () => {
    for (const box of document.querySelectorAll<HTMLElement>(".jp-OutputArea-output pre.r8:not([data-viewer])")) {
      const panel = tracker.find((p) => p.content.widgets.some((c) => c.node.contains(box)));
      const name = panel && ofNode(panel, box)?.table;
      box.dataset["viewer"] = name ?? "";
      if (name !== undefined && panel !== undefined) {
        const button = document.createElement("button");
        button.type = "button";
        button.className = "jp-mod-styled jp-mod-minimal r8-open-viewer";
        button.textContent = "Open viewer";
        button.title = `Opens ${name} in a tab, where it can be sorted and filtered`;
        button.addEventListener("click", () => open(panel, name, { name }));
        box.before(button);
      }
    }
  };
  let frame = 0;
  new MutationObserver(() => {
    cancelAnimationFrame(frame);
    frame = requestAnimationFrame(addButtons);
  }).observe(document.body, { childList: true, subtree: true });
  new MutationObserver(() => tabs.forEach((tab) => tab.dress())).observe(document.body, {
    attributeFilter: ["data-jp-theme-name", "data-jp-theme-light"],
  });
  // An output of `:view` opens its table when the cell has run, and not when a notebook is read.
  NotebookActions.executed.connect((_, { notebook, cell }) => {
    const panel = tracker.find((p) => p.content === notebook);
    const { outputs } = (cell as Cell).model;
    for (let i = 0; panel !== undefined && i < (outputs?.length ?? 0); i++) {
      const of = outputs?.get(i).metadata.r8;
      if (of?.view !== undefined) {
        open(panel, titleOf(of, sourceOf(cell)), { output: of.view });
      }
    }
  });
}

function sourceOf(cell: Cell): string {
  const { sharedModel } = cell.model as unknown as { sharedModel: { source: string } };
  return sharedModel.source;
}

type Shared = Record<string, Record<string, { get(): Promise<() => unknown> }>>;

/** The container of the module federation, by which JupyterLab loads an extension. */
let shared: Shared = {};
const container = {
  init(of: Shared): void {
    shared = of;
  },
  async get(): Promise<() => object> {
    const need = async <K extends keyof Modules>(name: K): Promise<Modules[K]> => {
      const [version] = Object.values(shared[name] ?? {});
      if (version === undefined) {
        throw new Error(`JupyterLab does not share ${name}.`);
      }
      return (await version.get())() as Modules[K];
    };
    const [notebook, { Widget }] = await Promise.all([need("@jupyterlab/notebook"), need("@lumino/widgets")]);
    const plugin = {
      id: "@rtemis/r8-viewer:plugin",
      description: "Opens the tables of r8 in tabs.",
      autoStart: true,
      requires: [notebook.INotebookTracker],
      activate: (app: App, tracker: Tracker) => activate(app, tracker, notebook, () => new Widget()),
    };
    return () => ({ __esModule: true, default: plugin });
  },
};
const page = window as unknown as { _JUPYTERLAB?: Record<string, object> };
(page._JUPYTERLAB ??= {})["@rtemis/r8-viewer"] = container;
