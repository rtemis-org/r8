/** The test page: it opens files, runs statements, and draws what they give. */

import type { OutputDocument } from "../src/documents.ts";
import { Session } from "../src/session.ts";
import { drawDocument, styleRoles } from "../src/view.ts";

const at = <T extends HTMLElement>(id: string) => document.getElementById(id) as T;
const [open, text] = [at<HTMLInputElement>("open"), at<HTMLTextAreaElement>("text")];
const [run, stop] = [at<HTMLButtonElement>("run"), at<HTMLButtonElement>("stop")];
const [outputs, state] = [at("outputs"), at("state")];

/** The numbers of the tables on the page. */
const tables: number[] = [];

type Child = Node | string;

function element(name: string, className = "", ...children: Child[]): HTMLElement {
  const made = document.createElement(name);
  made.className = className;
  made.append(...children);
  return made;
}

function button(label: string, isOff: boolean, press: () => void): HTMLElement {
  const made = element("button", "", label) as HTMLButtonElement;
  made.disabled = isOff;
  made.onclick = press;
  return made;
}

function add(child: HTMLElement): void {
  outputs.append(element("div", "output", child));
}

function draw(session: Session, given: OutputDocument): void {
  if (given.kind === "table") tables.push(given.output_id);
  const drawn = drawDocument(given, { turn: (...of) => session.page(...of) });
  if (drawn) add(drawn);
}

const named = (v: { name: string; line: string }) => `${v.name}: ${v.line}`;

/** Draws the values of the session, and its files, each of which the user can save. */
async function update(session: Session): Promise<void> {
  const { values } = await session.values();
  at("values").replaceChildren(...values.map((v) => element("div", "", named(v))));
  const save = async (name: string) => {
    const link = document.createElement("a");
    link.href = URL.createObjectURL(await session.readFile(name));
    link.download = name;
    link.click();
    URL.revokeObjectURL(link.href);
  };
  const files = await session.files();
  at("files").replaceChildren(...files.map((f) => button(`Save ${f.name}`, false, () => save(f.name))));
}

function show(error: unknown): void {
  state.textContent = String(error);
  state.className = "r8-error r8-role-error_code";
}

const session = await Session.start({
  onRestoring: () => {
    state.textContent = "r8 started again and restores the session. Stop leaves out the rest";
  },
  onRestored: (dropped) => {
    const left = dropped.length ? ` It could not restore:\n${dropped.join("\n")}` : "";
    add(element("pre", "", `r8 started again.${left}`));
  },
}).catch((error: unknown) => {
  show(error);
  throw error;
});

/** Does `work`, during which nothing else starts. */
async function busy(label: string, work: () => Promise<unknown>): Promise<void> {
  state.textContent = label;
  state.className = "";
  run.disabled = open.disabled = true;
  try {
    await work();
    await update(session);
    state.textContent = "Ready";
  } catch (error) {
    show(error);
  }
  run.disabled = open.disabled = false;
}

open.onchange = () =>
  busy("Opening", async () => {
    for (const file of open.files ?? []) await session.addFile(file.name, file);
  });
run.onclick = () =>
  busy("Running", async () => {
    stop.disabled = false;
    await session.run(text.value, (given) => draw(session, given)).finally(() => {
      stop.disabled = true;
    });
  });
stop.onclick = () => session.interrupt();
text.onkeydown = (event) => {
  if (event.key !== "Enter" || !(event.metaKey || event.ctrlKey)) return;
  event.preventDefault();
  if (!run.disabled) run.click();
};
at("clear").onclick = () => {
  outputs.replaceChildren();
  for (const output of tables.splice(0)) void session.release(output);
};
await busy("Loading r8", async () => styleRoles(await session.roleStyles()));
