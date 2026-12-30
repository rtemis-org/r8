/** The tables that the user views, each in a tab, where it is sorted and filtered. */

import type { OutputDocument, ViewDocument } from "../documents.ts";
import type { Session, TableViewer } from "../session.ts";
import { type Arrangement, type Face, facesOf, type FromPage, frameOf, loadTables, type Look, type ToPage, variablesOf } from "./load.ts";

/** The time in milliseconds after which a table says what it waits for, and the page hears that r8
 * sorts or filters. */
const PATIENCE = 400;

const EMPTY = "Click a table under Values to sort and filter it here, or write `:view` with its name at the prompt.";
const WAITS = "A statement is running. This table shows its rows after that statement ends.";
const ENDED = "This table was not filtered or sorted, because r8 let it go. Run the script, and open the table again.";
/** The words of the core for a stop that comes before r8 has the question, or that ends r8. */
const STOPPED = "You stopped this filter or sort. The table keeps the rows that it showed before.";
const NOT_LOADED = "The table was not opened, because a part of this page did not load. Check your connection, and open it again.";

export type TablesOptions = {
  session: Session;
  /** Shows the pane, where a table opens. */
  show: () => void;
  /** Writes the statement of a filter and an order into the script. */
  write: (statement: string) => void;
  /** Hears that r8 sorts or filters a table for long, which `Session.interrupt()` ends, and that it has
   * ended. */
  onBusy?: (isBusy: boolean) => void;
};

type Tab = {
  /** What gave the table: a name, or an expression. */
  text: string;
  viewer: TableViewer;
  note: string;
  arrangement?: Arrangement;
  frame: HTMLIFrameElement;
  item: HTMLElement;
  button: HTMLButtonElement;
};

const button = (label: string, className: string) => {
  const made = document.createElement("button");
  [made.type, made.className, made.textContent] = ["button", className, label];
  return made;
};

/** The name that `text` is, without its backticks; nothing for another expression. */
const nameOf = (text: string) => /^(?:`([^`]+)`|([\p{L}_][\p{L}\p{N}_.]*))$/u.exec(text)?.slice(1).find(Boolean);

/**
 * A pane of tables. The page places `element`, and can take it away and place it again: a table then
 * keeps its filter and its order. The table of a name that takes another value stands in the same tab.
 *
 * Each table is drawn in an `iframe` without the origin of the page, which reaches no server. A page
 * whose security policy refuses inline scripts and styles refuses them there too.
 */
export class Tables {
  readonly element = document.createElement("div");
  readonly #options: TablesOptions;
  readonly #list = document.createElement("div");
  readonly #said = document.createElement("p");
  readonly #tabs: Tab[] = [];
  #shown: Tab | undefined;
  #isRunning = false;
  #variables = new Set<string>();
  #faces: Promise<Face[]> | undefined;
  readonly #dress = () => this.#tabs.forEach((tab) => this.#tell(tab, { look: this.#look() }));
  readonly #themes = new MutationObserver(this.#dress);
  readonly #scheme = matchMedia("(prefers-color-scheme: dark)");
  readonly #take = ({ source, data }: MessageEvent<FromPage>) => {
    const tab = this.#tabs.find(({ frame }) => frame.contentWindow === source);
    if (tab && source) void this.#hear(tab, data);
  };

  constructor(options: TablesOptions) {
    this.#options = options;
    this.element.className = "r8-tables";
    this.#list.className = "r8-table-tabs";
    this.#list.setAttribute("role", "tablist");
    this.#list.setAttribute("aria-label", "Tables");
    this.#list.onkeydown = ({ key }) => {
      const step = ({ ArrowLeft: -1, ArrowRight: 1 } as Record<string, number>)[key];
      const next = step && this.#shown && this.#tabs[this.#tabs.indexOf(this.#shown) + step];
      if (!next) return;
      this.#select(next);
      next.button.focus();
    };
    this.#said.className = "r8-empty";
    this.#said.setAttribute("role", "status");
    this.element.append(this.#list, this.#said);
    this.#say(EMPTY);
    addEventListener("message", this.#take);
    this.#themes.observe(document.documentElement, { attributeFilter: ["class", "style", "data-theme"] });
    this.#scheme.addEventListener("change", this.#dress);
  }

  /** Opens the table that a name holds, or that of an output with the text of its statement. */
  async open(of: { name: string } | { output: number; text: string } | ViewDocument): Promise<void> {
    const text = "name" in of ? of.name : of.text.trim();
    const slow = setTimeout(() => {
      this.#say(`The statement that you ran is not finished. \`${text}\` opens here when it ends or you stop it.`);
      this.#options.show();
    }, PATIENCE);
    const viewer = await this.#options.session.viewer(of).finally(() => clearTimeout(slow));
    if (!viewer) {
      const what = "name" in of ? `\`${text}\` must hold a table.` : "This table is gone.";
      this.#say(`${what} Run the statement that makes it, and open it again.`);
      return this.#options.show();
    }
    const isSame = (tab: Tab) => (nameOf(tab.text) ?? tab.text) === (nameOf(text) ?? text);
    const same = this.#tabs.find(isSame);
    if (same) this.#fill(same, viewer, "");
    else if (!(await this.#add(text, viewer))) return this.#options.show();
    const tab = same ?? this.#tabs.at(-1);
    if (tab) this.#select(tab);
    this.#options.show();
  }

  /** Takes the documents of a run: `:view` opens a tab, and a name that takes another table gives it to
   * its tab. */
  beginRun(): (given: OutputDocument) => void {
    return (given) => {
      if (given.kind === "started") this.#isRunning = true;
      if (given.kind === "view") void this.open(given);
      if (given.kind !== "ended") return;
      this.#isRunning = false;
      void this.update(given.names ?? []);
    };
  }

  /** Gives the tabs of `names` the tables that these hold, and those of every name without `names`,
   * as after a restart of r8. */
  async update(names?: string[]): Promise<void> {
    for (const tab of [...this.#tabs]) {
      const name = nameOf(tab.text);
      if (!name || (names && !names.includes(name))) continue;
      const viewer = await this.#options.session.viewer({ name });
      if (!this.#tabs.includes(tab)) void viewer?.close();
      else if (viewer) this.#fill(tab, viewer, `\`${name}\` has a new table since the tab was opened.`);
      else this.#note(tab, `\`${name}\` holds no table now. This tab still shows the last one that it held.`);
    }
  }

  /** Closes the tables, for a page whose session ends. */
  destroy(): void {
    for (const tab of [...this.#tabs]) this.#close(tab);
    removeEventListener("message", this.#take);
    this.#themes.disconnect();
    this.#scheme.removeEventListener("change", this.#dress);
  }

  /** Whether the table has a tab: a page without the scripts of the tables says so. */
  async #add(text: string, viewer: TableViewer): Promise<boolean> {
    const loaded = await loadTables().catch(() => undefined);
    if (!loaded) {
      void viewer.close();
      this.#say(NOT_LOADED);
      return false;
    }
    const { scheme } = this.#look();
    const page = frameOf(loaded, scheme);
    this.#variables = variablesOf(page);
    const label = text.replace(/\s+/g, " ");
    const frame = document.createElement("iframe");
    frame.title = `Table ${label}`;
    frame.setAttribute("sandbox", "allow-scripts");
    frame.srcdoc = page;
    const item = document.createElement("span");
    const tab: Tab = { text, viewer, note: "", frame, item, button: button(label, "r8-table-tab") };
    tab.button.setAttribute("role", "tab");
    tab.button.title = label;
    tab.button.onclick = () => this.#select(tab);
    const close = button("\u00d7", "r8-table-close");
    close.setAttribute("aria-label", `Close ${label}`);
    close.onclick = () => this.#close(tab);
    item.append(tab.button, close);
    this.#tabs.push(tab);
    this.#list.append(item);
    this.element.append(frame);
    return true;
  }

  #select(tab: Tab): void {
    this.#shown = tab;
    this.#say("");
    for (const each of this.#tabs) {
      const isShown = each === tab;
      each.frame.hidden = !isShown;
      each.button.setAttribute("aria-selected", String(isShown));
      each.button.tabIndex = isShown ? 0 : -1;
    }
    tab.item.scrollIntoView?.({ block: "nearest", inline: "nearest" });
  }

  #close(tab: Tab): void {
    const at = this.#tabs.indexOf(tab);
    this.#tabs.splice(at, 1);
    tab.frame.remove();
    tab.item.remove();
    void tab.viewer.close().catch(() => {});
    if (this.#shown !== tab) return;
    this.#shown = undefined;
    const next = this.#tabs[Math.min(at, this.#tabs.length - 1)];
    if (next) this.#select(next);
    else this.#say(EMPTY);
  }

  #say(text: string): void {
    this.#said.textContent = text;
    this.#said.hidden = text === "";
    this.#list.hidden = this.#tabs.length === 0;
  }

  /** Gives `tab` another table, which takes what it can of its filter and its order. */
  #fill(tab: Tab, viewer: TableViewer, note: string): void {
    void tab.viewer.close().catch(() => {});
    Object.assign(tab, { viewer, note });
    this.#show(tab);
  }

  #show({ text, note, arrangement, ...tab }: Tab): void {
    this.#tell(tab, { show: { output: 0, text, note, ...(arrangement ? { arrangement } : {}) } });
  }

  #note(tab: Tab, note: string): void {
    tab.note = note;
    this.#tell(tab, { note });
  }

  #tell({ frame }: Pick<Tab, "frame">, told: ToPage): void {
    // The frame has no origin that a message could name.
    frame.contentWindow?.postMessage(told, "*");
  }

  async #hear(tab: Tab, message: FromPage): Promise<void> {
    if ("ready" in message) {
      this.#tell(tab, { look: this.#look() });
      this.#faces ??= facesOf(this.#look().values["--vscode-editor-font-family"] ?? "");
      void this.#faces.then((faces) => this.#tell(tab, { faces }));
      this.#tell(tab, { distributions: true });
      return this.#show(tab);
    }
    if ("write" in message) return this.#options.write(message.write);
    const { answer } = await loadTables();
    const tell = (told: ToPage) => this.#tell(tab, told);
    await answer(tell, message, 0, ENDED, (method, params) => this.#ask(tab, method, params));
  }

  /** Asks r8, and gives the page the rows that a filter and an order found. */
  async #ask<T>(tab: Tab, method: string, params: object): Promise<T | undefined> {
    const { viewer } = tab;
    const isLong = method === "r8/arrange";
    let isBusy = false;
    const slow = setTimeout(() => {
      if (this.#isRunning) return this.#tell(tab, { note: WAITS });
      isBusy = isLong;
      if (isBusy) this.#options.onBusy?.(true);
    }, PATIENCE);
    try {
      const answer = await viewer.ask<T>(method, params);
      if (isLong && answer && tab.viewer === viewer) this.#arranged(tab, answer as never);
      return answer;
    } catch (error) {
      if (!isLong) return undefined;
      const { name, message: why } = error instanceof Error ? error : new Error(String(error));
      const message = name === "InterruptedError" ? STOPPED : why;
      const refused = { ...(params as Arrangement), rows: null, total: 0, message, statement: null };
      this.#arranged(tab, refused);
      return refused as T;
    } finally {
      clearTimeout(slow);
      this.#tell(tab, { note: tab.note });
      if (isBusy) this.#options.onBusy?.(false);
    }
  }

  #arranged(tab: Tab, arranged: Arrangement & { rows: number | null; message: string }): void {
    const { rows, condition, by } = arranged;
    if (rows !== null) tab.arrangement = { condition, by };
    this.#tell(tab, { arranged });
  }

  #look(): Look {
    const { element } = this;
    const style = getComputedStyle(element);
    const valueOf = (name: string) => style.getPropertyValue(name).trim().replace(/currentcolor/gi, style.color);
    const values = [...this.#variables].map((name) => [name, valueOf(name)]);
    // The color of a probe tells the scheme that the element has.
    const probe = document.createElement("span");
    probe.style.color = "light-dark(#000000, #ffffff)";
    element.append(probe);
    const scheme = getComputedStyle(probe).color === "rgb(255, 255, 255)" ? "dark" : "light";
    probe.remove();
    const features = valueOf("--r8-font-features") || "normal";
    return { scheme, features, values: { ...Object.fromEntries(values), "--vscode-editor-font-size": style.fontSize } };
  }
}
