/** The panes beside a script: what its statements gave, the values, and the help. */

import type { BannerDocument, ChartDocument, OutputDocument } from "./documents.ts";
import type { HelpPage } from "./editor.ts";
import type { Session } from "./session.ts";
import { drawDocument } from "./view.ts";

type Charts = { add(element: HTMLElement, document: string): void; remove(element: HTMLElement): void };

/** The time in milliseconds after which a statement that still runs shows its time. */
const LONG = 500;

/** The columns that a table of the values lists. */
const COLUMNS = 200;

let charts: Promise<Charts> | undefined;

/** Loads `charts.js`, which stands beside this script, with the first chart. */
function loadCharts(): Promise<Charts> {
  const script = new URL("charts.js", import.meta.url).href;
  charts ??= import(script).then((module: { charts: Charts }) => module.charts);
  return charts;
}

function element(name: string, className = "", ...children: (Node | string)[]): HTMLElement {
  const made = document.createElement(name);
  made.className = className;
  made.append(...children);
  return made;
}

/** `milliseconds -> text`: a time that passed, such as `3 s` or `2 min 5 s`. */
function elapsed(milliseconds: number): string {
  const seconds = Math.floor(milliseconds / 1000);
  if (seconds < 1) return `${(milliseconds / 1000).toFixed(1)} s`;
  const minutes = Math.floor(seconds / 60);
  return minutes > 0 ? `${minutes} min ${seconds % 60} s` : `${seconds} s`;
}

/**
 * Times a statement from the call on. Once it runs long, `place` gets a line with a ring that
 * turns and the time that passed; the function that this one gives takes the line away. A
 * screen reader says once that the statement runs, and not each second.
 */
export function showElapsedTime(place: (line: HTMLElement) => void): () => void {
  const from = performance.now();
  const time = element("span", "r8-elapsed");
  const ring = element("span", "r8-ring");
  for (const part of [time, ring]) part.setAttribute("aria-hidden", "true");
  const line = element("div", "r8-progress", ring, time, element("span", "r8-spoken", "Running"));
  const timer = setInterval(() => {
    time.textContent = elapsed(performance.now() - from);
    if (!line.isConnected) place(line);
  }, LONG);
  return () => {
    clearInterval(timer);
    line.remove();
  };
}

const reason = (error: unknown) => (error instanceof Error ? error.message : String(error));

/** The statement that reads the file `name`, bound to a name after it. */
export function statementToRead(name: string): string {
  const stem = name.replace(/(\.(csv|tsv|parquet|r8d|gz))+$/i, "");
  const word = stem.replace(/[^\p{L}\p{N}]+/gu, "_").replace(/^_+|_+$/g, "").toLowerCase() || "data";
  const bound = /^\p{N}/u.test(word) ? `data_${word}` : word;
  const read = /\.r8d$/i.test(name) ? "read" : "read_table";
  return `${bound} = ${read}(${JSON.stringify(name)})`;
}

export type ResultsOptions = {
  session: Session;
  /** The text of the pane while it holds nothing. */
  empty?: string;
  /**
   * Shows a chart in another pane. A chart is then a line here, whose click calls this, and is
   * drawn in its place without it.
   */
  showChart?: (given: ChartDocument) => void;
  /** Shows a help in another pane, by its topic, in the same way. */
  showHelp?: (topic: string) => void;
  /** Whether the pane takes the charts alone, each with a button that deletes it. */
  chartsOnly?: boolean;
  /**
   * What a page does after the user deleted a chart of a pane of charts. It gets the chart, and
   * the earlier ones in whose place it stood; `showDeleted()` of the pane beside it takes them.
   */
  onDelete?: (charts: ChartDocument[]) => void;
};

/** The lines of a bin, in a square of 16. */
const BIN = "M2.5 4.5h11M6 4.5v-2h4v2M4 4.5l.6 9h6.8l.6-9M6.7 7v4M9.3 7v4";

/** The button with a bin that calls `remove`. */
function deleteButton(remove: () => void): HTMLElement {
  const button = element("button", "r8-delete") as HTMLButtonElement;
  button.type = "button";
  button.title = "Delete Chart";
  button.setAttribute("aria-label", "Delete Chart");
  const lines = `<path d="${BIN}" fill="none" stroke="currentColor" stroke-width="1.1"/>`;
  button.innerHTML = `<svg viewBox="0 0 16 16" width="16" height="16" aria-hidden="true">${lines}</svg>`;
  button.onclick = remove;
  return button;
}

/** Whether `text` holds a statement, and more than comments. */
const hasCode = (text: string) => text.split("\n").some((line) => /^\s*[^#\s]/.test(line));

/**
 * What the statements gave, each under its own text, the newest last. The page places
 * `element`, and can take it away and place it again: the charts are then drawn anew.
 */
export class Results {
  readonly element = element("div", "r8-results");
  readonly #session: Session;
  readonly #empty: string;
  readonly #showChart: ResultsOptions["showChart"];
  readonly #showHelp: ResultsOptions["showHelp"];
  readonly #chartsOnly: boolean;
  readonly #onDelete: ResultsOptions["onDelete"];
  /** The place of each document, with its statement around it. */
  readonly #places = new Map<OutputDocument, HTMLElement>();
  /** The statement of each chart, in a pane of charts. */
  readonly #sources = new Map<OutputDocument, string>();
  /** Ends the line of the statement that runs. */
  #endProgress = () => {};
  /** The chart that took the place of an earlier one of the same statement. */
  readonly #newer = new WeakMap<OutputDocument, OutputDocument>();
  /** The charts whose place a chart took. */
  readonly #older = new WeakMap<OutputDocument, ChartDocument[]>();

  constructor({ session, empty = "", showChart, showHelp, chartsOnly = false, onDelete }: ResultsOptions) {
    this.#session = session;
    this.#empty = empty;
    this.#showChart = showChart;
    this.#showHelp = showHelp;
    this.#chartsOnly = chartsOnly;
    this.#onDelete = onDelete;
    this.clear();
  }

  /**
   * Takes the documents of a run of `text`, in their order. The statements that wait stand
   * under the one that runs, until the run ends. In a pane of charts, the chart of a statement
   * takes the place of the ones that an earlier run of the same text gave. A statement that
   * runs long has a line with its time, until it ends or the page calls `endRun()`.
   */
  beginRun(text: string): (given: OutputDocument) => void {
    const lines = text.split("\n");
    let source = text;
    let statement: HTMLElement | undefined;
    let waiting: HTMLElement | undefined;
    const earlier = this.#chartsOnly ? [...this.#sources] : [];
    const wait = (left: string) => {
      waiting?.remove();
      waiting = !this.#chartsOnly && hasCode(left) ? this.#add(element("pre", "r8-source r8-waiting", left)) : undefined;
    };
    const begin = () => this.#add(element("div", "r8-statement", element("pre", "r8-source", source)));
    wait(text);
    this.#toEnd();
    return (given) => {
      if (given.kind === "started") {
        const { start, end } = given.at;
        source = lines.slice(start.line, end.line + 1).join("\n");
        wait("");
        statement = this.#chartsOnly ? undefined : begin();
        this.endRun();
        if (statement) {
          this.#endProgress = showElapsedTime((line) => {
            statement?.append(line);
            this.#toEnd();
          });
        }
        wait(lines.slice(end.line + 1).join("\n"));
      } else if (!this.#chartsOnly || given.kind === "chart") {
        const made = this.#drawn(given);
        // `clear()` takes out the statement that runs, whose further outputs start another.
        if (statement && !this.element.contains(statement)) statement = undefined;
        // A command, and a text with a mistake of syntax, start no statement.
        if (made && !statement) wait("");
        if (made) {
          statement ??= begin();
          const line = statement.querySelector(":scope > .r8-progress");
          if (line) line.before(made);
          else statement.append(made);
        }
        if (made && this.#chartsOnly) {
          this.#sources.set(given, source);
          for (const [chart, of] of earlier) if (of === source) this.#replace(chart, given);
        }
      }
      if (given.kind === "ended") {
        this.endRun();
        statement = undefined;
        if (given.state !== "value") wait("");
      }
      this.#toEnd();
    };
  }

  /** Ends the line with the time of a statement. A page calls it where a run fails. */
  endRun(): void {
    this.#endProgress();
    this.#endProgress = () => {};
  }

  /** Takes out `chart`, in whose place `newer` stands. */
  #replace(chart: OutputDocument, newer: OutputDocument): void {
    if (!this.#places.has(chart)) return;
    this.#newer.set(chart, newer);
    this.#older.set(newer, [...(this.#older.get(newer) ?? []), ...this.#standsFor(chart)]);
    this.remove(chart);
  }

  /** `chart`, and the charts whose place it took. */
  #standsFor(chart: OutputDocument): ChartDocument[] {
    return chart.kind === "chart" ? [chart, ...(this.#older.get(chart) ?? [])] : [];
  }

  /** Takes out `chart`, as its button asks. The focus goes to the chart that stands next. */
  #delete(chart: ChartDocument): void {
    const buttons = [...this.element.querySelectorAll<HTMLElement>(".r8-delete")];
    const at = buttons.findIndex((button) => this.#places.get(chart)?.contains(button));
    const next = buttons[at + 1] ?? buttons[at - 1];
    this.remove(chart);
    next?.focus({ preventScroll: true });
    this.#onDelete?.(this.#standsFor(chart));
  }

  /** Says in the place of each of `charts` that it was deleted, where a line led to it. */
  showDeleted(charts: ChartDocument[]): void {
    const told = "This chart was deleted. Run the statement again to draw it.";
    for (const chart of charts) this.#places.get(chart)?.replaceChildren(element("pre", "r8-lines r8-deleted", told));
  }

  /** The element of `given`, which the pane keeps until `remove()`. */
  #drawn(given: OutputDocument): HTMLElement | null {
    const made = drawDocument(given, { turn: (...of) => this.#session.page(...of) });
    if (!made) return null;
    this.#places.set(given, made);
    const link = (title: string, show: () => void, ...line: (Node | string)[]) => {
      const button = element("button", "r8-show", ...line) as HTMLButtonElement;
      button.type = "button";
      button.title = title;
      button.onclick = show;
      made.replaceChildren(button);
    };
    const { chart, help } = { chart: this.#showChart, help: this.#showHelp };
    if (given.kind === "chart") {
      if (chart) link("Show the chart", () => chart(given), ...made.childNodes);
      else void this.#draw(given.chart_json, made);
      if (this.#chartsOnly) made.append(deleteButton(() => this.#delete(given)));
    } else if (given.kind === "help" && help) {
      link("Show the help", () => help(given.topic), element("pre", "r8-lines", given.title));
    } else if (given.kind === "title" && help) {
      // The name of the function or the type leads to its help, in its color.
      const name = made.querySelector(".r8-role-function, .r8-role-type");
      const button = element("button", "r8-name", name?.textContent ?? given.topic) as HTMLButtonElement;
      button.type = "button";
      button.title = "Show the help";
      button.onclick = () => help(given.topic);
      name?.replaceChildren(button);
    }
    return made;
  }

  /** Shows the start of r8, from `Session.banner()`, until `clear()`. */
  showBanner(given: BannerDocument): void {
    const made = drawDocument(given);
    if (made) this.#add(made);
    this.#toEnd();
  }

  /** Shows a line that no statement gave. */
  showNote(text: string): void {
    this.#add(element("pre", "r8-lines", text));
    this.#toEnd();
  }

  /** Brings the place of `given` into sight, or that of the chart that took its place. */
  reveal(given: OutputDocument): void {
    const newer = this.#newer.get(given);
    if (newer) return this.reveal(newer);
    this.#places.get(given)?.parentElement?.scrollIntoView({ block: "start" });
  }

  /** Takes `given` out of the pane, and its statement with the last of its documents. The
   * session lets go of a table. */
  remove(given: OutputDocument): void {
    const place = this.#places.get(given);
    if (!place) return;
    this.#places.delete(given);
    this.#sources.delete(given);
    if (given.kind === "table") this.#session.release(given.output_id).catch(() => {});
    const chart = place.querySelector<HTMLElement>(".r8-chart");
    if (chart) void charts?.then((of) => of.remove(chart));
    const statement = place.parentElement;
    place.remove();
    if (!statement?.querySelector(".r8-document")) statement?.remove();
    if (this.element.childElementCount === 0) this.#showEmpty();
  }

  clear(): void {
    const places = [...this.#places.keys()];
    this.element.replaceChildren();
    for (const given of places) this.remove(given);
    this.#showEmpty();
  }

  #showEmpty(): void {
    this.element.replaceChildren(element("p", "r8-empty", this.#empty));
  }

  #add(made: HTMLElement): HTMLElement {
    this.element.querySelector(":scope > .r8-empty")?.remove();
    this.element.append(made);
    return made;
  }

  /** Shows the end; in a pane of charts, the latest chart from its top, which can be higher than
   * the pane. */
  #toEnd(): void {
    const { element } = this;
    const latest = this.#chartsOnly ? element.lastElementChild : null;
    element.scrollTop = latest
      ? element.scrollTop + latest.getBoundingClientRect().top - element.getBoundingClientRect().top
      : element.scrollHeight;
  }

  async #draw(text: string, place: HTMLElement): Promise<void> {
    const chart = element("div", "r8-chart");
    place.append(chart);
    try {
      (await loadCharts()).add(chart, text);
      this.#toEnd();
    } catch (error) {
      // The next chart loads the script again.
      charts = undefined;
      const what = "The chart was not drawn, because a part of this page did not load.";
      chart.textContent = `${what} Check your connection, and run the statement again. (${reason(error)})`;
    }
  }
}

/** The values of a session, each with its line. A table has its columns, and is shown by a
 * click. */
export class Values {
  readonly element = element("div", "r8-values");
  readonly #session: Session;
  readonly #show: (name: string) => void;

  /** `show` takes the name of the table that the user clicks. */
  constructor({ session, show }: { session: Session; show: (name: string) => void }) {
    this.#session = session;
    this.#show = show;
  }

  /** Reads the values anew. */
  async update(): Promise<void> {
    const { values, message } = await this.#session.values();
    const rows = values.map(({ name, line, n_columns }) => {
      const label = `${name}: ${line}`;
      if (n_columns === null) return element("p", "", label);
      const show = element("button", "", label) as HTMLButtonElement;
      show.type = "button";
      show.title = `Show the first rows of ${name} in the results`;
      show.onclick = () => this.#show(name);
      return element("div", "", show, this.#columns(name));
    });
    this.element.replaceChildren(...(message ? [element("p", "r8-empty", message)] : rows));
  }

  /** The columns of the table `name`, read when the user unfolds them. */
  #columns(name: string): HTMLElement {
    const list = element("dl");
    const made = element("details", "", element("summary", "", "Columns"), list) as HTMLDetailsElement;
    made.ontoggle = async () => {
      if (!made.open || list.childElementCount > 0) return;
      const { columns, n_columns } = await this.#session.columns(name, 0, COLUMNS);
      list.replaceChildren(...columns.flatMap((c) => [element("dt", "", c.name), element("dd", "", c.type)]));
      const left = n_columns - columns.length;
      if (left > 0) list.append(element("dt", "", `${left.toLocaleString("en-US")} more columns`));
    };
    return made;
  }
}

/** The pages of the help that a way back leads to. */
const EARLIER = 50;

/** A field that shows the functions and the topics of `list` whose name or line has each word of its text, and
 * the groups that hold them. Enter opens the first one. */
function finder(list: readonly Element[]): HTMLElement {
  const field = element("input") as HTMLInputElement;
  field.type = "search";
  field.placeholder = "Search the index";
  field.setAttribute("aria-label", "Search the index");
  const none = element("p", "r8-empty");
  none.setAttribute("role", "status");
  field.oninput = () => {
    const words = field.value.toLowerCase().split(/\s+/);
    let group: HTMLElement | undefined;
    let count = 0;
    for (const part of list as readonly HTMLElement[]) {
      if (part.matches("h2")) {
        group = part;
        part.hidden = true;
      }
      if (!part.matches("p")) continue;
      const text = part.textContent.toLowerCase();
      part.hidden = !words.every((word) => text.includes(word));
      if (part.hidden) continue;
      count += 1;
      if (group) group.hidden = false;
    }
    none.textContent = count === 0 ? `No function matches \u201c${field.value.trim()}\u201d.` : "";
  };
  field.onkeydown = ({ key }) => {
    if (key === "Enter") list.find((p) => p.matches("p:not([hidden])"))?.querySelector("a")?.click();
  };
  return element("div", "r8-find", field, none);
}

/** The help of r8's functions, whose links open further pages in the same pane. */
export class Help {
  readonly element = element("div", "r8-help");
  /** The pages before the one that shows, the latest last, each with its place. */
  readonly #earlier: { html: string; parts: Node[]; top: number }[] = [];
  /** The page that shows, as r8 wrote it. */
  #shown = "";
  readonly #ask: (topic?: string) => Promise<HelpPage | null>;

  /** `ask` gives a page as `ScriptEditor.help()` does. */
  constructor({ ask }: { ask: (topic?: string) => Promise<HelpPage | null> }) {
    this.#ask = ask;
  }

  /** Shows the help of `topic`, of the function at the cursor where none is given, or the index
   * where there is no such help. */
  async open(topic?: string): Promise<void> {
    const found = await this.#ask(topic);
    const page = found ?? (await this.#ask(""));
    if (!page || page.html === this.#shown) return;
    // A page's security policy can refuse a style that the text of an element states, and takes
    // the same one from a script.
    const html = page.html.replace(/ style="color:var\(--vscode-([\w-]+)\);"/g, ' data-color="$1"');
    const { body } = new DOMParser().parseFromString(html, "text/html");
    for (const colored of body.querySelectorAll<HTMLElement>("[data-color]")) {
      colored.style.color = `var(--vscode-${colored.dataset["color"]})`;
    }
    for (const link of body.querySelectorAll("a")) this.#link(link);
    if (topic === "" || !found) body.querySelector("h1")?.after(finder([...body.children]));
    if (this.#shown) {
      const { childNodes, scrollTop } = this.element;
      this.#earlier.push({ html: this.#shown, parts: [...childNodes], top: scrollTop });
      if (this.#earlier.length > EARLIER) this.#earlier.shift();
      const back = element("button", "r8-back", "\u2190 Back") as HTMLButtonElement;
      back.type = "button";
      back.onclick = () => this.#back();
      body.querySelector("header")?.prepend(back);
    }
    this.#shown = page.html;
    this.element.replaceChildren(...body.childNodes);
    this.element.scrollTop = 0;
  }

  /** Shows the page before, as it stood. */
  #back(): void {
    const earlier = this.#earlier.pop();
    if (!earlier) return;
    this.#shown = earlier.html;
    this.element.replaceChildren(...earlier.parts);
    this.element.scrollTop = earlier.top;
  }

  #link(link: HTMLAnchorElement): void {
    const [command, argument] = (link.getAttribute("href") ?? "").split("?");
    if (command !== "command:r8.openHelp") {
      link.target = "_blank";
      link.rel = "noreferrer";
      return;
    }
    const [of] = JSON.parse(decodeURIComponent(argument ?? "%5B%22%22%5D")) as [string];
    link.href = "#help";
    link.onclick = (event) => {
      event.preventDefault();
      void this.open(of);
    };
  }
}
