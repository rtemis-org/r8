/** The test page: it opens files, runs statements, and draws what they give. */

import type { OutputDocument, Span, TableDocument } from "../src/documents.ts";
import { Session } from "../src/session.ts";

/** The rows and the columns of a page of a table. */
const ROWS = 50;
const COLUMNS = 20;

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

const spans = (line: Span[]) => line.map(([text, role]) => element("span", `role-${role}`, text));

function lines(of: Span[][], className = ""): HTMLElement {
  return element("pre", className, ...of.flatMap((line) => [...spans(line), "\n"]));
}

function table(t: TableDocument, turn: (row: number, column: number) => void): HTMLElement {
  const heads = t.page.map((c) => {
    const about = [c.type, c.qualifier, c.missing ? `${c.missing} ${t.missing_word}` : null];
    const head = element("th", c.is_number ? "number" : "", c.name);
    head.append(element("small", "", about.filter(Boolean).join(", ")));
    head.title = c.description ?? "";
    return head;
  });
  const count = Math.max(0, Math.min(ROWS, t.rows - t.first_row));
  const rows = Array.from({ length: count }, (_, i) => {
    const cells = t.page.map((c) => {
      const cell = c.cells?.[i];
      const isMissing = cell === null;
      const names = [c.is_number ? "number" : "", isMissing ? "missing" : ""];
      const made = element("td", names.join(" ").trim(), isMissing ? c.missing_text : (cell ?? ""));
      made.title = c.exact?.[i] ?? "";
      return made;
    });
    return element("tr", "", element("td", "row", `${t.first_number + t.first_row + i}`), ...cells);
  });
  const { first_row: row, first_column: column } = t;
  return element(
    "div",
    "",
    element("div", "", ...spans(t.header)),
    element(
      "div",
      "scroll",
      element(
        "table",
        "",
        element("thead", "", element("tr", "", element("th"), ...heads)),
        element("tbody", "", ...rows),
      ),
    ),
    lines(t.rules),
    button("Rows before", row === 0, () => turn(Math.max(0, row - ROWS), column)),
    button("Rows after", row + ROWS >= t.rows, () => turn(row + ROWS, column)),
    button("Columns before", column === 0, () => turn(row, Math.max(0, column - COLUMNS))),
    button("Columns after", column + COLUMNS >= t.columns, () => turn(row, column + COLUMNS)),
  );
}

function add(child: HTMLElement): void {
  outputs.append(element("div", "output", child));
}

function draw(session: Session, given: OutputDocument): void {
  switch (given.kind) {
    case "table": {
      const { output } = given;
      tables.push(output);
      const turn = async (row: number, column: number) => {
        const rows = { first: row, count: ROWS };
        const page = await session.page(output, rows, { first: column, count: COLUMNS });
        const next = page.kind === "table" ? table(page, turn) : lines(page.lines, "error");
        drawn.replaceWith(next);
        drawn = next;
      };
      let drawn = table(given, turn);
      return add(drawn);
    }
    case "values":
      return add(element("pre", "", given.message ?? given.values.map(named).join("\n")));
    case "log":
      return add(element("pre", "", given.message ?? given.entries.map((e) => e.text).join("\n")));
    case "ended":
      return given.lines && add(lines(given.lines, "error"));
    case "value":
    case "binding":
    case "message":
    case "error":
    case "help":
      return add(lines(given.lines, given.severity === "error" ? "error" : ""));
  }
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
  state.className = "error";
}

const session = await Session.start({
  restoring: () => {
    state.textContent = "r8 started again and restores the session. Stop leaves out the rest";
  },
  restarted: (dropped) => {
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
stop.onclick = () => session.stop();
text.onkeydown = (event) => {
  if (event.key !== "Enter" || !(event.metaKey || event.ctrlKey)) return;
  event.preventDefault();
  if (!run.disabled) run.click();
};
at("clear").onclick = () => {
  outputs.replaceChildren();
  for (const output of tables.splice(0)) void session.release(output);
};
await busy("Loading r8", async () => {});
