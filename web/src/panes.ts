/** The panes beside a script: what its statements gave, the values, and the help. */

import type { OutputDocument, Range } from "./documents.ts";
import type { HelpPage } from "./editor.ts";
import type { Session } from "./session.ts";
import { drawDocument } from "./view.ts";

type Charts = { add(element: HTMLElement, document: string): void; remove(element: HTMLElement): void };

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

const reason = (error: unknown) => (error instanceof Error ? error.message : String(error));

/** The statement that reads the file `name`, bound to a name after it. */
export function readingOf(name: string): string {
  const stem = name.replace(/(\.(csv|tsv|parquet|r8d|gz))+$/i, "");
  const word = stem.replace(/[^\p{L}\p{N}]+/gu, "_").replace(/^_+|_+$/g, "").toLowerCase() || "data";
  const bound = /^\p{N}/u.test(word) ? `data_${word}` : word;
  const read = /\.r8d$/i.test(name) ? "read" : "read_table";
  return `${bound} = ${read}(${JSON.stringify(name)})`;
}

/**
 * What the statements gave, each under its own text, the newest last. The page places
 * `element`, and can take it away and place it again: the charts are then drawn anew.
 */
export class Results {
  readonly element = element("div", "r8-results");
  readonly #session: Session;
  readonly #empty: string;
  /** The place of each document, with its statement around it. */
  readonly #places = new Map<OutputDocument, HTMLElement>();

  /** `empty` stands in the pane while it holds nothing. */
  constructor({ session, empty = "" }: { session: Session; empty?: string }) {
    this.#session = session;
    this.#empty = empty;
    this.clear();
  }

  /** Takes the documents of a run of `text`, in their order. */
  taking(text: string): (given: OutputDocument) => void {
    const lines = text.split("\n");
    let statement: HTMLElement | undefined;
    const source = ({ start, end }: Range) => lines.slice(start.line, end.line + 1).join("\n");
    return (given) => {
      const made = drawDocument(given, { turn: (...of) => this.#session.page(...of) });
      if (made) {
        statement ??= this.#add(element("div", "r8-statement"));
        statement.append(made);
        this.#places.set(given, made);
        if (given.kind === "chart") void this.#draw(given.chart, made);
      }
      if (given.kind === "ended") {
        if (given.at) statement?.prepend(element("pre", "r8-source", source(given.at)));
        statement = undefined;
      }
      this.#toEnd();
    };
  }

  /** Shows a line that no statement gave. */
  note(text: string): void {
    this.#add(element("pre", "r8-lines", text));
    this.#toEnd();
  }

  /** Brings the place of `given` into sight. */
  reveal(given: OutputDocument): void {
    this.#places.get(given)?.parentElement?.scrollIntoView({ block: "start" });
  }

  /** Takes `given` out of the pane, and its statement with the last of its documents. The
   * session lets go of a table. */
  remove(given: OutputDocument): void {
    const place = this.#places.get(given);
    if (!place) return;
    this.#places.delete(given);
    if (given.kind === "table") this.#session.release(given.output).catch(() => {});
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

  #toEnd(): void {
    this.element.scrollTop = this.element.scrollHeight;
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
    const rows = values.map(({ name, line, columns }) => {
      const label = `${name}: ${line}`;
      if (columns === null) return element("p", "", label);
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
      const { columns, count } = await this.#session.columns(name, 0, COLUMNS);
      list.replaceChildren(...columns.flatMap((c) => [element("dt", "", c.name), element("dd", "", c.type)]));
      const left = count - columns.length;
      if (left > 0) list.append(element("dt", "", `${left.toLocaleString("en-US")} more columns`));
    };
    return made;
  }
}

/** The pages of the help that a way back leads to. */
const EARLIER = 50;

/** A field that shows the functions of `list` whose name or line has each word of its text, and
 * the groups that hold them. Enter opens the first one. */
function finder(list: readonly Element[]): HTMLElement {
  const field = element("input") as HTMLInputElement;
  field.type = "search";
  field.placeholder = "Find a function";
  field.setAttribute("aria-label", "Find a function");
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

  /** Shows the help of `topic`, of the function at the cursor where none is given, or the list
   * of all functions where there is no such help. */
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
