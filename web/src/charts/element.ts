/** The panes of charts of a page, and the buttons over them. */

import type { ChartDocument, OutputDocument } from "../documents.ts";
import type { Chart } from "./history.ts";
import { drawChart } from "./load.ts";
import { Panes } from "./panes.ts";
import { apply, type Format, FULL, formatsFor, stateOf } from "./state.ts";
import { ChartsView, iconButton, type IconName } from "./view.ts";

/** A button over the panes: its icon, its words, what it does, and whether it can. */
type Tool = { icon: IconName; label: string; run: (panes: Panes) => void; can: (panes: Panes) => boolean };

const TOOLS: Tool[] = [
  { icon: "previous", label: "Previous Chart", run: ({ history }) => history.move(-1), can: ({ history }) => history.hasPrevious },
  { icon: "next", label: "Next Chart", run: ({ history }) => history.move(1), can: ({ history }) => history.hasNext },
  { icon: "splitBelow", label: "Split Charts Below", run: (panes) => panes.split("below"), can: (panes) => panes.canSplit("below") },
  { icon: "splitRight", label: "Split Charts Right", run: (panes) => panes.split("right"), can: (panes) => panes.canSplit("right") },
];

/**
 * The charts of the statements, in panes that the user splits, locks, and closes. The page
 * places `element`, which fills its place, and `tools`, the buttons of the active pane, and can
 * take both away and place them again.
 */
export class ChartPanes {
  readonly element = document.createElement("div");
  readonly tools = document.createElement("div");
  readonly #buttons: [HTMLButtonElement, Tool][];
  readonly #save: HTMLButtonElement;
  readonly #view: ChartsView;
  #panes = new Panes();
  /** The chart of each document that a pane took. */
  #charts = new WeakMap<ChartDocument, Chart>();
  /** What the view says over the panes, until the next chart or act of the user. */
  #note: string | undefined;
  /** The chart that each pane draws. */
  readonly #drawn = new Map<number, Chart | undefined>();

  constructor() {
    this.element.className = "r8-charts";
    this.tools.className = "r8-chart-tools";
    this.tools.setAttribute("role", "toolbar");
    this.tools.setAttribute("aria-label", "Charts");
    this.#buttons = TOOLS.map((tool) => [
      iconButton(this.tools, tool.icon, tool.label, () => this.#change(tool.run)),
      tool,
    ]);
    this.#save = iconButton(this.tools, "save", "Save Chart", () => this.#openFormats());
    this.#view = new ChartsView(
      this.element,
      (message) => {
        if ("size" in message) {
          this.#panes.size = message.size;
          this.#show(this.#note);
        } else if ("copy" in message) {
          const of = this.#panes.all.find(({ pane }) => pane === message.copy);
          void navigator.clipboard.writeText(of?.history.current?.code ?? "");
        } else {
          this.#change((panes) => apply(message, panes));
        }
      },
      (surface, text, say) => {
        // The script follows the size of the surface and the theme of the page itself.
        return { ...drawChart(surface, text, say), fit() {}, redraw() {} };
      },
    );
    this.#show();
  }

  /**
   * Takes the documents of a run of `text`, in their order, and shows its charts. A chart goes
   * to the pane that shows an earlier run of the same statement, or else to the active one.
   */
  beginRun(text: string): (given: OutputDocument) => void {
    const lines = text.split("\n");
    let statement = text;
    let drawn: Chart | undefined;
    return (given) => {
      if (given.kind === "started") {
        const { start, end } = given.at;
        statement = lines.slice(start.line, end.line + 1).join("\n");
      } else if (given.kind === "chart") {
        drawn = { document: given.chart_json, title: statement, statement };
        this.#charts.set(given, drawn);
        this.#add(drawn);
      } else if (given.kind === "ended") {
        if (drawn && given.code !== undefined) {
          drawn.code = given.code;
          this.#show(this.#note);
        }
        drawn = undefined;
      }
    };
  }

  /** Shows the chart of `given` in the pane that holds it, or again where none does. */
  reveal(given: ChartDocument): void {
    const chart = this.#charts.get(given);
    if (chart === undefined) return;
    if (this.#panes.show(chart)) this.#show();
    else this.#add(chart);
  }

  /** Leaves one empty pane. */
  clear(): void {
    const { size } = this.#panes;
    this.#panes = new Panes();
    this.#panes.size = size;
    this.#show();
  }

  /** Asks for the format of the image of the active pane's chart, under the button. */
  #openFormats(): void {
    const text = this.#panes.history.current?.document ?? "";
    const menu = this.tools.appendChild(document.createElement("div"));
    menu.className = "r8-formats";
    menu.popover = "auto";
    menu.ontoggle = (event) => {
      if (event.newState === "closed") menu.remove();
    };
    for (const format of formatsFor(text)) {
      const button = menu.appendChild(document.createElement("button"));
      button.type = "button";
      button.textContent = `${format.toUpperCase()} image`;
      button.onclick = () => {
        menu.hidePopover();
        this.#save.focus();
        this.#saveAs(format);
      };
    }
    const { right, bottom } = this.#save.getBoundingClientRect();
    menu.style.right = `${document.documentElement.clientWidth - right}px`;
    menu.style.top = `${bottom + 4}px`;
    menu.showPopover();
    menu.querySelector("button")?.focus();
  }

  #saveAs(format: Format): void {
    try {
      const image = this.#view.image(this.#panes.active, format);
      const link = document.createElement("a");
      const content = format === "svg" ? image : Uint8Array.from(atob(image), (c) => c.charCodeAt(0));
      link.href = URL.createObjectURL(new Blob([content], { type: format === "svg" ? "image/svg+xml" : "image/png" }));
      link.download = `chart.${format}`;
      link.click();
      setTimeout(() => URL.revokeObjectURL(link.href), 1000);
    } catch (error) {
      this.#show(`The chart was not saved. ${error instanceof Error ? error.message : String(error)}`);
    }
  }

  #add(chart: Chart): void {
    this.#show(this.#panes.add(chart) === undefined ? FULL : undefined);
  }

  #change(act: (panes: Panes) => void): void {
    act(this.#panes);
    this.#show();
  }

  #show(note?: string): void {
    this.#note = note;
    this.#view.show(stateOf(this.#panes, this.#drawn, note));
    for (const [button, { can }] of this.#buttons) button.disabled = !can(this.#panes);
    this.#save.disabled = this.#panes.history.current === undefined;
  }
}
