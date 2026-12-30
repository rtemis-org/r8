/** The page of the IDE: a script, what its statements give, the values, and the help. */

import { addInterruptKey, type ScriptPart, Prompt, ScriptEditor, type PreparedRun } from "../src/editor.ts";
import type { BannerDocument, OutputDocument } from "../src/documents.ts";
import { ChartPanes, Help, statementToRead, Results, Values } from "../src/panes.ts";
import { Session } from "../src/session.ts";
import { styleRoles } from "../src/view.ts";
import { labs, SCRIPT } from "./example.ts";

const at = <T extends HTMLElement = HTMLElement>(id: string) => document.getElementById(id) as T;
const buttons = { run: at<HTMLButtonElement>("run"), cell: at<HTMLButtonElement>("cell") };
const stop = at<HTMLButtonElement>("stop");
const state = at("state");

/** The place where the browser keeps the script between two visits. */
const DRAFT = "r8-script";

function tell(text: string, isError = false): void {
  state.textContent = text;
  state.className = isError ? "r8-error" : "";
}

const reason = (error: unknown) => (error instanceof Error ? error.message : String(error));

/** Shows one of the panes beside the script. */
function show(pane: "charts" | "values" | "help"): void {
  for (const tab of document.querySelectorAll<HTMLElement>('[role="tab"]')) {
    const own = tab.getAttribute("aria-controls") as string;
    tab.setAttribute("aria-selected", String(own === pane));
    at(own).hidden = own !== pane;
  }
  at("chart-tools").hidden = pane !== "charts";
}

/** Puts the cursor in `prompt` after a click beside its text, as in a terminal. A click that
 * ends a selection of text leaves the selection. */
function focusPrompt({ target }: MouseEvent, prompt: Prompt): void {
  if (target instanceof Element && target.closest("a, button, input, summary")) return;
  if (getSelection()?.isCollapsed !== false) prompt.view.focus();
}

// The files.

/** Takes the files of the user: a script into the editor, and any other with the statement that reads it, which runs. */
async function takeFiles(
  session: Session,
  editor: ScriptEditor,
  files: Iterable<File>,
  run: (part: PreparedRun) => Promise<unknown>,
): Promise<void> {
  for (const file of files) {
    if (/\.r8$/i.test(file.name)) {
      editor.text = await file.text();
      continue;
    }
    await session.addFile(file.name, file);
    await run(editor.append(`${statementToRead(file.name)}\n`));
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
  let results: Results | undefined;
  let banner: BannerDocument | undefined;
  const session = await Session.start({
    onRestoring: () => tell("r8 started again and is running your statements again. Press Stop to skip the rest"),
    onRestored: (notRestored) => {
      const what = "The session lacks the statements and files below, and their names have no value. Run them again";
      const left = notRestored.length ? ` ${what}:\n${notRestored.join("\n")}` : "";
      if (banner) results?.showBanner(banner);
      results?.showNote(`r8 started again.${left}`);
      editor?.reconnect();
    },
  });
  styleRoles(await session.roleStyles());
  await session.addFile("labs.csv", new Blob([labs()]));
  const charts = new ChartPanes();
  const shown = new Results({
    session,
    empty: "Your statements and their results show here. Press Run to run the script, or write a line of r8 below.",
    showChart: (given) => {
      show("charts");
      charts.reveal(given);
    },
    showHelp: (topic) => void openHelp(topic),
  });
  results = shown;
  banner = await session.banner();
  shown.showBanner(banner);
  const values = new Values({ session, show: (name) => void runText(name) });
  const help = new Help({ ask: (topic) => made.functionHelpPage(topic) });
  at("results").append(shown.element);
  at("charts").append(charts.element);
  at("chart-tools").append(charts.tools);
  at("values").append(values.element);
  at("help").append(help.element);

  /** Does `work`, during which nothing else starts. */
  let isBusy = false;
  /** The files that open after the work that keeps the page busy. A stop ends the statement alone. */
  const waiting: File[] = [];
  const busy = async (label: string, work: () => Promise<unknown>) => {
    if (isBusy) return;
    isBusy = true;
    buttons.run.disabled = buttons.cell.disabled = true;
    tell(label);
    try {
      await work();
      await values.update();
      tell("Ready");
    } catch (error) {
      tell(reason(error), true);
    }
    isBusy = false;
    buttons.run.disabled = buttons.cell.disabled = false;
    const files = waiting.splice(0);
    if (files.length > 0) void take(files);
  };
  const runNow = async ({ text, onDocument }: Pick<PreparedRun, "text"> & Partial<PreparedRun>) => {
    if (text.trim() === "") return;
    stop.disabled = false;
    const takers = [shown.beginRun(text), charts.beginRun(text), ...(onDocument ? [onDocument] : [])];
    const take = (given: OutputDocument) => {
      if (given.kind === "chart") show("charts");
      if (given.kind === "help") void openHelp(given.topic);
      for (const taker of takers) taker(given);
    };
    await session.run(text, take).finally(() => {
      shown.endRun();
      stop.disabled = true;
    });
  };
  const runText = (text: string) => busy("Running", () => runNow({ text }));
  const run = (part: ScriptPart) => busy("Running", async () => runNow(await made.prepareRun(part)));
  const made = new ScriptEditor({
    session,
    parent: at("script"),
    text: draft() ?? SCRIPT,
    run: (part) => void run(part),
    showHelp: (topic) => void openHelp(topic),
    onChange: draft,
  });
  editor = made;
  const prompt = new Prompt({
    session,
    parent: at("prompt"),
    run: (text) => {
      if (isBusy) return false;
      void runText(text);
      return true;
    },
  });
  addInterruptKey(document.body, {
    prompt,
    script: made.view,
    isRunning: () => !stop.disabled,
    interrupt: () => session.interrupt(),
  });
  at("console").onclick = (event) => focusPrompt(event, prompt);

  buttons.run.onclick = () => run("script");
  buttons.cell.onclick = () => run("cell");
  stop.onclick = () => session.interrupt();
  at("clear").onclick = () => {
    shown.clear();
    charts.clear();
  };
  const openHelp = async (topic?: string) => {
    await help.open(topic);
    show("help");
  };
  at("save").onclick = () => save("script.r8", new Blob([made.text], { type: "text/plain" }));
  const take = async (files: File[]) => {
    if (!isBusy) return busy("Opening", () => takeFiles(session, made, files, runNow));
    waiting.push(...files);
    if (stop.disabled) return;
    for (const { name } of files) {
      shown.showNote(`r8 is still running a statement. \`${name}\` opens when the statement ends or you stop it.`);
    }
  };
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
    void openHelp();
  };
  for (const tab of document.querySelectorAll<HTMLElement>('[role="tab"]')) {
    const pane = tab.getAttribute("aria-controls") as "charts" | "values" | "help";
    tab.onclick = () => {
      if (pane === "help" && help.element.childElementCount === 0) void openHelp("");
      show(pane);
    };
  }
  await busy("Loading r8", async () => {});
  made.view.focus();
}

start().catch((error: unknown) => tell(reason(error), true));
