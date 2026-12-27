/** The page of the IDE: a script, what its statements give, the values, and the help. */

import type { OutputDocument, Range } from "../src/documents.ts";
import { type Part, Prompt, ScriptEditor } from "../src/editor.ts";
import { Session } from "../src/session.ts";
import { drawDocument, styleRoles } from "../src/view.ts";
import { labs, SCRIPT } from "./example.ts";

type Charts = { add(element: HTMLElement, document: string): void; remove(element: HTMLElement): void };

const at = <T extends HTMLElement = HTMLElement>(id: string) => document.getElementById(id) as T;
const buttons = { run: at<HTMLButtonElement>("run"), cell: at<HTMLButtonElement>("cell") };
const stop = at<HTMLButtonElement>("stop");
const [state, results, values, help] = [at("state"), at("results"), at("values"), at("help")];

/** The place where the browser keeps the script between two visits. */
const DRAFT = "r8-script";
/** The columns that a table of the values lists. */
const COLUMNS = 200;

function element(name: string, className = "", ...children: (Node | string)[]): HTMLElement {
  const made = document.createElement(name);
  made.className = className;
  made.append(...children);
  return made;
}

function tell(text: string, isError = false): void {
  state.textContent = text;
  state.className = isError ? "r8-error" : "";
}

const reason = (error: unknown) => (error instanceof Error ? error.message : String(error));

/** Shows one of the panes beside the script. */
function show(pane: "results" | "values" | "help"): void {
  for (const tab of document.querySelectorAll<HTMLElement>('[role="tab"]')) {
    const own = tab.getAttribute("aria-controls") as string;
    tab.setAttribute("aria-selected", String(own === pane));
    at(own).hidden = own !== pane;
  }
}

// The results.

/** The numbers of the tables that the results show, and the elements of the charts. */
const tables: number[] = [];
const drawn: HTMLElement[] = [];
let charts: Promise<Charts> | undefined;

/** Loads the script of the charts with the first chart. */
function loadCharts(): Promise<Charts> {
  const script = new URL("charts.js", import.meta.url).href;
  charts ??= import(script).then((module: { charts: Charts }) => module.charts);
  return charts;
}

async function chart(text: string, place: HTMLElement): Promise<void> {
  try {
    (await loadCharts()).add(place, text);
    results.scrollTop = results.scrollHeight;
  } catch (error) {
    // The next chart loads the script again.
    charts = undefined;
    const what = "The chart was not drawn, because a part of this page did not load.";
    place.textContent = `${what} Check your connection, and run the statement again. (${reason(error)})`;
  }
}

/** Takes the documents of the statements of `text` into the results, each statement under its
 * own text. */
function taking(session: Session, text: string): (given: OutputDocument) => void {
  const lines = text.split("\n");
  let block: HTMLElement | undefined;
  const ofStatement = () => {
    if (!block) results.append((block = element("div", "statement")));
    return block;
  };
  const source = ({ start, end }: Range) => lines.slice(start.line, end.line + 1).join("\n");
  return (given) => {
    if (given.kind === "table") tables.push(given.output);
    const made = drawDocument(given, { turn: (...of) => session.page(...of) });
    if (made) ofStatement().append(made);
    if (given.kind === "chart") {
      const place = element("div");
      ofStatement().append(place);
      drawn.push(place);
      void chart(given.chart, place);
    }
    if (given.kind === "ended") {
      if (block && given.at) block.prepend(element("pre", "source", source(given.at)));
      block = undefined;
    }
    results.scrollTop = results.scrollHeight;
  };
}

function clear(session: Session): void {
  for (const place of drawn.splice(0)) void charts?.then((of) => of.remove(place));
  for (const output of tables.splice(0)) void session.release(output);
  results.replaceChildren(element("p", "empty", "The results of your script show here. Press Run to run it."));
}

// The values.

async function listValues(session: Session): Promise<void> {
  const { values: held, message } = await session.values();
  const rows = held.map(({ name, line, columns }) => {
    const label = `${name}: ${line}`;
    if (columns === null) return element("p", "", label);
    const list = element("dl");
    const made = element("details", "", element("summary", "", label), list) as HTMLDetailsElement;
    made.ontoggle = async () => {
      if (!made.open || list.childElementCount > 0) return;
      const { columns: of, count } = await session.columns(name, 0, COLUMNS);
      list.append(...of.flatMap((c) => [element("dt", "", c.name), element("dd", "", c.type)]));
      const left = count - of.length;
      if (left > 0) list.append(element("dt", "", `${left.toLocaleString("en-US")} more columns`));
    };
    return made;
  });
  values.replaceChildren(...(message ? [element("p", "empty", message)] : rows));
}

// The help.

/** Shows the help of `topic`, or of the function at the cursor. */
async function openHelp(editor: ScriptEditor, topic?: string): Promise<void> {
  const page = (await editor.help(topic)) ?? (await editor.help(""));
  if (!page) return;
  // The page's security policy refuses a style that the text of an element states, and takes
  // the same one from a script.
  const html = page.html.replace(/ style="color:var\(--vscode-([\w-]+)\);"/g, ' data-color="$1"');
  const { body } = new DOMParser().parseFromString(html, "text/html");
  for (const colored of body.querySelectorAll<HTMLElement>("[data-color]")) {
    colored.style.color = `var(--vscode-${colored.dataset["color"]})`;
  }
  for (const link of body.querySelectorAll("a")) {
    const [command, argument] = (link.getAttribute("href") ?? "").split("?");
    if (command !== "command:r8.openHelp") {
      link.target = "_blank";
      link.rel = "noreferrer";
      continue;
    }
    const [of] = JSON.parse(decodeURIComponent(argument ?? "%5B%22%22%5D")) as [string];
    link.href = "#help";
    link.onclick = (event) => {
      event.preventDefault();
      void openHelp(editor, of);
    };
  }
  help.replaceChildren(...body.childNodes);
  help.scrollTop = 0;
  show("help");
}

// The files.

/** The statement that reads the file `name`, bound to a name after it. */
function reading(name: string): string {
  const stem = name.replace(/(\.(csv|tsv|parquet|r8d|gz))+$/i, "");
  const word = stem.replace(/[^\p{L}\p{N}]+/gu, "_").replace(/^_+|_+$/g, "").toLowerCase() || "data";
  const bound = /^\p{N}/u.test(word) ? `data_${word}` : word;
  const read = /\.r8d$/i.test(name) ? "read" : "read_table";
  return `${bound} = ${read}(${JSON.stringify(name)})`;
}

/** Takes the files of the user: a script into the editor, and any other for its statements. */
async function takeFiles(session: Session, editor: ScriptEditor, files: Iterable<File>): Promise<void> {
  for (const file of files) {
    if (/\.r8$/i.test(file.name)) {
      editor.text = await file.text();
      continue;
    }
    await session.addFile(file.name, file);
    editor.append(`${reading(file.name)}\n`);
  }
}

function save(name: string, content: Blob): void {
  const link = document.createElement("a");
  link.href = URL.createObjectURL(content);
  link.download = name;
  link.click();
  URL.revokeObjectURL(link.href);
}

// The start.

/** A browser that keeps nothing for the page, as in a private window, starts with the example. */
function draft(text?: string): string | null {
  try {
    if (text !== undefined) localStorage.setItem(DRAFT, text);
    return localStorage.getItem(DRAFT);
  } catch {
    return null;
  }
}

async function start(): Promise<void> {
  let editor: ScriptEditor | undefined;
  const session = await Session.start({
    restoring: () => tell("r8 started again and is running your statements again. Press Stop to skip the rest"),
    restarted: (dropped) => {
      const what = "The session lacks the statements and files below, and their names have no value. Run them again";
      const left = dropped.length ? ` ${what}:\n${dropped.join("\n")}` : "";
      results.append(element("pre", "r8-lines", `r8 started again.${left}`));
      editor?.restarted();
    },
  });
  styleRoles(await session.roleStyles());
  await session.addFile("labs.csv", new Blob([labs()]));

  /** Does `work`, during which nothing else starts. */
  let isBusy = false;
  const busy = async (label: string, work: () => Promise<unknown>) => {
    if (isBusy) return;
    isBusy = true;
    buttons.run.disabled = buttons.cell.disabled = true;
    tell(label);
    try {
      await work();
      await listValues(session);
      tell("Ready");
    } catch (error) {
      tell(reason(error), true);
    }
    isBusy = false;
    buttons.run.disabled = buttons.cell.disabled = false;
  };
  const runText = (given: () => Promise<string>) =>
    busy("Running", async () => {
      const text = await given();
      if (text.trim() === "") return;
      show("results");
      if (tables.length + drawn.length === 0) results.querySelector(".empty")?.remove();
      stop.disabled = false;
      await session.run(text, taking(session, text)).finally(() => (stop.disabled = true));
    });
  const run = (part: Part) => runText(async () => (await made.take(part)).text);
  const made = new ScriptEditor({
    session,
    parent: at("script"),
    text: draft() ?? SCRIPT,
    run: (part) => void run(part),
    changed: draft,
  });
  editor = made;
  new Prompt({
    session,
    parent: at("prompt"),
    run: (text) => {
      if (isBusy) return false;
      void runText(async () => text);
      return true;
    },
  });

  buttons.run.onclick = () => run("script");
  buttons.cell.onclick = () => run("cell");
  stop.onclick = () => session.stop();
  at("clear").onclick = () => clear(session);
  at("save").onclick = () => save("script.r8", new Blob([made.text], { type: "text/plain" }));
  const take = (files: Iterable<File>) => busy("Opening", () => takeFiles(session, made, files));
  const open = at<HTMLInputElement>("open");
  open.onchange = async () => {
    await take([...(open.files ?? [])]);
    open.value = "";
  };
  document.ondragover = (event) => {
    if (!event.dataTransfer?.types.includes("Files")) return;
    event.preventDefault();
    document.body.classList.add("dropping");
  };
  document.ondragleave = (event) => {
    if (event.relatedTarget === null) document.body.classList.remove("dropping");
  };
  document.ondrop = (event) => {
    document.body.classList.remove("dropping");
    const files = [...(event.dataTransfer?.files ?? [])];
    if (files.length === 0) return;
    event.preventDefault();
    void take(files);
  };
  document.onkeydown = (event) => {
    if (event.key !== "F1") return;
    event.preventDefault();
    void openHelp(made);
  };
  for (const tab of document.querySelectorAll<HTMLElement>('[role="tab"]')) {
    const pane = tab.getAttribute("aria-controls") as "results" | "values" | "help";
    tab.onclick = () => {
      if (pane === "help" && help.childElementCount === 0) void openHelp(made, "");
      show(pane);
    };
  }
  clear(session);
  await busy("Loading r8", async () => {});
  made.view.focus();
}

start().catch((error: unknown) => tell(reason(error), true));
