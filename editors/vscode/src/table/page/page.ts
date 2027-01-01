// The page of a table's tab: it draws the cells in sight, asks for the parts of the table
// that it lacks, and moves by the scrollbar, the wheel, and the keys.

import type { Arranged, Arrangement, FromPage, Page, Shown, ToPage } from "../messages.ts";
import { Field } from "./field.ts";
import { cell, headerOf, markOf, ordered, qualifierOf, sheetOf, TILE, Tiles, Way, widest, Widths, within } from "./grid.ts";

declare function acquireVsCodeApi(): { postMessage(message: FromPage): void };

const editor = acquireVsCodeApi();
const element = (id: string) => document.getElementById(id) as HTMLElement;
const [title, note, grid] = [element("title"), element("note"), element("grid")];
const [filter, write] = [element("filter") as HTMLInputElement, element("write") as HTMLButtonElement];
const [count, message] = [element("count"), element("message")];
const [why, openText] = [element("why"), element("open-text")];
const [space, sight, sample] = [element("space"), element("sight"), element("sample")];

/** The characters of a column at most, and before its cells are known, and those beside its
 * texts. */
const [WIDEST, FIRST, BESIDE] = [60, 14, 2];
/** The cells of the columns of a page at most of which r8 counts the missing ones. */
const COUNTED = 1_000_000_000;
/** The lines of a column's header, the height of its plot in lines, whose own two are lower, and
 * the characters of a plot. */
const [HEADER_LINES, PLOT_LINES, PLOT_WIDTH] = [3, 1.75, 16];

let shown: Shown | undefined;
let hasStyles = false;
/** Whether the headers show the distributions. */
let hasPlots = false;
/** The rows shown, and those of the whole table. */
let rows = 0;
let total = 0;
/** The rows where the condition is missing. */
let undecided = 0;
let columns = 0;
/** The number that r8 gives the first row. */
let first = 1;
let tiles = new Tiles();
let widths = new Widths(0, 0);
/** The columns whose cells gave their widths, and those whose missing cells and whose plots were
 * asked for. */
let measured = new Set<number>();
let counted = new Set<number>();
let plotted = new Set<number>();
/** The cell with the focus. */
let chosen = { row: 0, column: 0 };
const [down, across] = [new Way(), new Way()];

/** The question that r8 has not answered. A new table takes no answer to an earlier one. */
let waiting: { id: number; ofHeader: boolean } | undefined;
let id = 0;
/** Whether r8 answered the last question. */
let isAnswered = true;

const NONE: Arrangement = { condition: null, by: [] };
const isNone = ({ condition, by }: Arrangement) => condition === null && by.length === 0;
/** The arrangement of the rows shown, with its number, which the table as it is lacks. */
let arranged: { of: Arrangement; request?: number } = { of: NONE };
/** The arrangement that r8 has not answered. */
let wanted: { of: Arrangement; request: number } | undefined;
let request = 0;
/** The condition that the user entered last. */
let entered: string | null = null;
/** The condition in the field, or `null` for none. */
const written = () => filter.value.trim() || null;

/** The size of a character and of a row, by the editor's font. */
let unit = { width: 8, height: 22 };
let isAsked = false;

const numbers = () => (String(first + total).length + 2) * unit.width;
const header = () => Math.round((HEADER_LINES + (hasPlots ? PLOT_LINES : 0)) * unit.height);
const start = (column: number) => widths.start(column) * unit.width;
const width = (column: number) => widths.width(column) * unit.width;

/** Takes the size of a character, which changes with the editor's font and its zoom. */
function measure(): void {
  const box = sample.getBoundingClientRect();
  unit = { width: box.width / 100 || 8, height: Math.round(box.height * 1.25) || 22 };
  document.body.style.setProperty("--row", `${unit.height}px`);
}

function show(next: Shown): void {
  const isOther = next.text !== shown?.text;
  shown = next;
  if (!hasStyles) {
    editor.postMessage({ styles: true });
  }
  document.body.classList.remove("empty");
  if (document.body.classList.contains("refused")) {
    document.body.classList.remove("refused");
    if (document.hasFocus()) {
      grid.focus();
    }
  }
  tellLines(note, next.note);
  const { plain_filter } = next;
  field.isPlain = plain_filter !== undefined;
  document.body.classList.toggle("plain-filter", field.isPlain);
  filter.placeholder = plain_filter ?? filter.placeholder;
  if (next.reads !== undefined) {
    write.textContent = "New Script";
    write.title = "Opens a new script that reads this file, with this filter and this order. Nothing runs.";
  } else if (next.ofNotebook) {
    write.textContent = "New Cell";
    write.title = "Adds this filter and this order to the notebook in a new cell, below the cell at the cursor. Nothing runs.";
  }
  tiles = new Tiles();
  measured = new Set();
  counted = new Set();
  plotted = new Set();
  waiting = undefined;
  isAnswered = true;
  const last = (wanted ?? arranged).of;
  wanted = undefined;
  arranged = { of: NONE };
  if (isOther) {
    [rows, total, undecided, columns] = [0, 0, 0, 0];
    chosen = { row: 0, column: 0 };
    [down.offset, across.offset] = [0, 0];
    const { arrangement = NONE } = next;
    field.write(arrangement.condition ?? "");
    if (!isNone(arrangement)) {
      entered = arrangement.condition;
      arrange(arrangement);
      return;
    }
  } else if (!isNone(last)) {
    // The new table takes the arrangement of the last one before it is shown.
    arrange(last, true);
    return;
  }
  // A condition that an earlier table turned off is no fault of this one.
  entered = null;
  tell("", null);
  askFirst();
}

function askFirst(): void {
  ask({ rows: [0, TILE.rows], columns: [0, TILE.columns] });
}

/** Asks r8 for a part of the table, or `ofHeader`, for the missing cells of its columns and for
 * their plots. */
function ask(
  part: { rows: [number, number]; columns: [number, number] },
  ofHeader: { missing: boolean; plots: boolean } | undefined = undefined,
): void {
  if (shown !== undefined) {
    id += 1;
    waiting = { id, ofHeader: ofHeader !== undefined };
    const decimals = tiles.decimals(part.columns);
    const [count_missing, distributions] = [ofHeader?.missing ?? false, ofHeader?.plots ?? false];
    const question = { ...part, output: shown.output, decimals, count_missing, distributions };
    editor.postMessage({ ask: question, id });
  }
}

/** Asks r8 for the rows of `of`. Those shown stay until it answers. */
function arrange(of: Arrangement, is_new = false): void {
  request += 1;
  wanted = { of, request };
  editor.postMessage({ arrange: { ...of, request, is_new } });
  const asked = request;
  setTimeout(() => {
    if (wanted?.request === asked) {
      count.textContent = "Filtering and sorting…";
    }
  }, 300);
}

/** Takes the rows that r8 arranged, or its refusal, which leaves those shown. */
function takeRows(of: Arranged): void {
  if (of.request !== wanted?.request) {
    return;
  }
  wanted = undefined;
  if (of.rows === null) {
    // A new table that r8 cannot arrange is shown as it is.
    const isNew = tiles.isEmpty;
    tell(of.message, isNew ? null : statement);
    if (isNew) {
      askFirst();
    }
    return;
  }
  const { condition, by } = of;
  const found = { condition, by };
  arranged = isNone(found) ? { of: found } : { of: found, request: of.request };
  ({ rows, total, undecided } = { rows: of.rows, total: of.total, undecided: of.undecided });
  tiles.clear();
  waiting = undefined;
  isAnswered = true;
  chosen = { row: 0, column: chosen.column };
  down.offset = 0;
  tell(of.message, of.statement);
  if (columns === 0) {
    askFirst();
  }
  draw();
}

let statement: string | null = null;

/** Shows in `at` what r8 says. A line that r8 indents, such as a suggestion, is muted, and it
 * wraps two characters after its text, which follows a label such as `Suggestion:`. */
function tellLines(at: HTMLElement, text: string): void {
  const lines = text === "" ? [] : text.split("\n");
  at.replaceChildren(
    ...lines.map((line) => {
      const made = document.createElement("div");
      made.textContent = line;
      const indent = /^\s+(\w+: )?/.exec(line)?.[0].length ?? 0;
      if (indent > 0) {
        made.className = "muted";
        made.style.paddingLeft = `${indent + 2}ch`;
        made.style.textIndent = `-${indent + 2}ch`;
      }
      return made;
    }),
  );
}

/** Shows what r8 said of the rows shown, their number, and whether a statement gives them. */
function tell(text: string, gives: string | null): void {
  tellLines(message, text);
  statement = gives;
  markField();
}

/** Marks the field where r8 refused the condition in it, which leaves the rows of the last one,
 * as the count then says, and offers no statement for the script meanwhile. */
function markField(): void {
  const isOther = entered !== arranged.of.condition && written() === entered;
  filter.setAttribute("aria-invalid", String(isOther));
  write.disabled = isOther || (statement === null && shown?.reads === undefined);
  if (wanted === undefined) {
    const [some, all, missing] = [rows, total, undecided].map((n) => n.toLocaleString("en-US"));
    const beside = undecided === 0 ? "" : `, ${missing} undecided`;
    const of = isOther ? ", still of the last filter" : "";
    count.textContent = arranged.of.condition === null ? "" : `${some} of ${all} rows${beside}${of}`;
  }
}

/** Sorts by the column at `column`, whose order goes on by one, beside the others where
 * the user `adds` it. */
function sort(column: number, adds: boolean): void {
  const name = tiles.header(column)?.name;
  if (name !== undefined) {
    const { condition, by } = (wanted ?? arranged).of;
    arrange({ condition, by: ordered(by, name, adds) });
  }
}

function take(page: Page | null): void {
  const isOfHeader = waiting?.ofHeader === true;
  waiting = undefined;
  isAnswered = page !== null;
  if (page === null) {
    note.textContent = "r8 gives no more of this table: its session has ended, or it let the table go.";
    return;
  }
  if (isOfHeader) {
    tiles.count(page);
    fit(page);
  } else if (page.request !== arranged.request) {
    // The rows changed meanwhile. Those of a later arrangement come once r8 told of it.
    isAnswered = (page.request ?? 0) <= (arranged.request ?? 0) || wanted === undefined;
  } else {
    tiles.add(page);
    if (page.n_rows !== rows || page.n_columns !== columns) {
      if (page.n_columns !== columns) {
        widths = new Widths(page.n_columns, FIRST + BESIDE);
      }
      ({ n_rows: rows, n_columns: columns } = page);
      chosen = { row: within(chosen.row, 0, rows - 1), column: within(chosen.column, 0, columns - 1) };
    }
    if (page.request === undefined) {
      first = page.first_row_number - page.row_offset;
      total = rows;
    }
    const name = document.createElement("span");
    name.className = "name";
    name.textContent = shown?.text ?? "";
    title.replaceChildren(name, `  ${page.line}`);
    fit(page);
  }
  draw();
}

/** Gives the columns of `page` the widths of their texts. A column grows with the cells of a
 * later page, and never shrinks. */
function fit(page: Page): void {
  const given = page.columns.map((column, i) => {
    const at = page.column_offset + i;
    const plot = tiles.plot(at)?.join("") ? PLOT_WIDTH : 0;
    const width = Math.max(Math.min(widest(column), WIDEST), plot) + BESIDE;
    const last = measured.has(at) ? widths.width(at) : 0;
    measured.add(at);
    return Math.max(width, last);
  });
  widths.set(page.column_offset, given);
}

/** Draws the page before the next frame, once for all that has changed. */
function draw(): void {
  if (!isAsked) {
    isAsked = true;
    requestAnimationFrame(() => {
      isAsked = false;
      paint();
    });
  }
}

function paint(): void {
  const [wide, high] = [grid.clientWidth, grid.clientHeight];
  // A hidden page has no size, and is drawn once it has one.
  if (wide === 0 || high === 0 || shown === undefined) {
    return;
  }
  down.resize(rows * unit.height + header(), high);
  across.resize(widths.total * unit.width + numbers(), wide);
  space.style.width = `${across.length}px`;
  space.style.height = `${down.length}px`;
  sight.style.width = `${wide}px`;
  sight.style.height = `${high}px`;
  grid.setAttribute("aria-rowcount", String(rows + 1));
  grid.setAttribute("aria-colcount", String(columns));
  if (Math.abs(grid.scrollTop - down.bar) >= 1) {
    grid.scrollTop = down.bar;
  }
  if (Math.abs(grid.scrollLeft - across.bar) >= 1) {
    grid.scrollLeft = across.bar;
  }

  const inRows: [number, number] = [
    Math.floor(down.offset / unit.height),
    Math.min(rows, Math.ceil((down.offset + high - header()) / unit.height)),
  ];
  const inColumns: [number, number] = [
    widths.at(across.offset / unit.width),
    columns === 0 ? 0 : widths.at((across.offset + wide - numbers()) / unit.width) + 1,
  ];
  const lines = [headerLine(inRows[0], inColumns)];
  for (let row = inRows[0]; row < inRows[1]; row++) {
    lines.push(line(row, inColumns));
  }
  sight.replaceChildren(...lines);

  if (waiting === undefined && isAnswered) {
    // The columns of a table without a row have their headers.
    const some: [number, number] = [inRows[0], Math.max(inRows[1], 1)];
    const next = columns === 0 ? undefined : tiles.next(some, inColumns);
    if (next !== undefined) {
      ask(next);
    } else {
      askHeaders(inColumns);
    }
  }
}

/** Asks for the missing cells and the plots of the columns in sight, once for each column. A plot
 * reads some of the rows alone, so that no table is too large for it. */
function askHeaders([from, to]: [number, number]): void {
  const counts = total * TILE.columns <= COUNTED || total * columns <= COUNTED;
  for (let i = from; i < to; i++) {
    const missing = counts && !counted.has(i) && tiles.missing(i) === undefined;
    const plots = hasPlots && !plotted.has(i);
    if (missing || plots) {
      const start = i - (i % TILE.columns);
      for (let c = start; c < start + TILE.columns; c++) {
        if (missing) {
          counted.add(c);
        }
        if (plots) {
          plotted.add(c);
        }
      }
      ask({ rows: [0, 0], columns: [start, start + TILE.columns] }, { missing, plots });
      return;
    }
  }
}

function box(kind: string, left: number, wide: number, role: string): HTMLElement {
  const made = document.createElement("div");
  made.className = kind;
  made.setAttribute("role", role);
  made.style.left = `${left}px`;
  made.style.width = `${wide}px`;
  return made;
}

function headerLine(row: number, [from, to]: [number, number]): HTMLElement {
  const made = box("line header", 0, sight.clientWidth, "row");
  made.style.height = `${header()}px`;
  for (let i = from; i < to; i++) {
    const at = box("cell", numbers() + start(i) - across.offset, width(i), "columnheader");
    at.setAttribute("aria-colindex", String(i + 1));
    at.dataset["sorts"] = String(i);
    const found = tiles.at(row, i)?.column ?? tiles.header(i);
    if (found !== undefined) {
      const texts = headerOf(found, tiles.missing(i));
      at.classList.toggle("number", found.is_number);
      const { by } = arranged.of;
      const order = by.find((o) => o.name === found.name);
      if (order !== undefined) {
        at.setAttribute("aria-sort", order.descending ? "descending" : "ascending");
      }
      at.title = [texts[0], [texts[1], qualifierOf(found)].filter(Boolean).join(" "), found.description].filter(Boolean).join("\n");
      at.append(
        ...texts.map((text, place) => {
          const part = document.createElement("div");
          part.className = ["name", `r8-role-${found.role}`, "r8-role-missing"][place] ?? "";
          part.textContent = place === 0 ? markOf(by, found.name) + text : text;
          if (place === 1 && qualifierOf(found) !== "") {
            const unit = document.createElement("span");
            unit.className = "muted";
            unit.textContent = ` ${qualifierOf(found)}`;
            part.append(unit);
          }
          return part;
        }),
      );
      const plot = hasPlots ? tiles.plot(i) : undefined;
      if (plot !== undefined) {
        const part = document.createElement("div");
        [part.className, part.textContent] = ["plot", plot.join("\n")];
        part.title =
          "The distribution of the whole column, also while a filter is on. It is drawn from at most 10,000 rows.";
        part.setAttribute("aria-hidden", "true");
        at.append(part);
      }
    }
    made.append(at);
  }
  made.append(box("corner", 0, numbers(), "presentation"));
  return made;
}

function line(row: number, [from, to]: [number, number]): HTMLElement {
  const made = box("line", 0, sight.clientWidth, "row");
  made.style.top = `${header() + row * unit.height - down.offset}px`;
  made.setAttribute("aria-rowindex", String(row + 2));
  let known = arranged.request === undefined ? first + row : undefined;
  for (let i = from; i < to; i++) {
    const at = box("cell", numbers() + start(i) - across.offset, width(i), "gridcell");
    at.setAttribute("aria-colindex", String(i + 1));
    at.dataset["column"] = String(i);
    const found = tiles.at(row, i);
    if (found !== undefined) {
      known ??= found.number;
      const { text, kind } = cell(found.column, found.at);
      at.textContent = text;
      at.classList.toggle("muted", kind === "sensitive");
      at.classList.toggle("r8-role-missing", kind === "missing");
      at.classList.toggle("number", found.column.is_number);
    }
    if (row === chosen.row && i === chosen.column) {
      at.id = "chosen";
      at.setAttribute("aria-selected", "true");
    }
    made.append(at);
  }
  const number = box("row-number", 0, numbers(), "rowheader");
  number.textContent = known === undefined ? "" : String(known);
  made.dataset["row"] = String(row);
  made.append(number);
  return made;
}

/** Moves the focus to a cell, or to the last one where there is none, and shows it. */
function choose(row: number, column: number): void {
  chosen = { row: within(row, 0, rows - 1), column: within(column, 0, columns - 1) };
  // The header and the row numbers cover the first pixels.
  down.reveal(chosen.row * unit.height, (chosen.row + 1) * unit.height + header());
  const left = start(chosen.column);
  across.reveal(left, left + width(chosen.column) + numbers());
  draw();
}

grid.addEventListener("keydown", (e) => {
  const { row, column } = chosen;
  const page = Math.max(1, Math.floor((grid.clientHeight - header()) / unit.height) - 1);
  const isFar = e.metaKey || e.ctrlKey;
  const to = ({
    ArrowUp: [isFar ? 0 : row - 1, column],
    ArrowDown: [isFar ? rows : row + 1, column],
    ArrowLeft: [row, isFar ? 0 : column - 1],
    ArrowRight: [row, isFar ? columns : column + 1],
    PageUp: [row - page, column],
    PageDown: [row + page, column],
    Home: [isFar ? 0 : row, 0],
    End: [isFar ? rows : row, columns],
  } as Record<string, [number, number]>)[e.key];
  if (to !== undefined && !e.altKey) {
    e.preventDefault();
    choose(...to);
  } else if (e.key === "Enter" && !isFar && !e.altKey) {
    e.preventDefault();
    sort(column, e.shiftKey);
  }
});

const field = new Field(
  [filter, element("colors"), element("completions")],
  (text, cursor, number) => editor.postMessage({ condition: { text, cursor }, number }),
  () => {
    entered = written();
    arrange({ condition: entered, by: (wanted ?? arranged).of.by });
  },
  () => grid.focus(),
);

filter.addEventListener("input", markField);

write.addEventListener("click", () => {
  const text = [shown?.reads, statement].filter((s) => s != null).join("\n\n");
  if (text !== "") {
    editor.postMessage({ write: text });
  }
});

sight.addEventListener("mousedown", (e) => {
  const header = (e.target as HTMLElement).closest<HTMLElement>("[data-sorts]");
  if (header !== null && e.button === 0) {
    // Shift would select text up to the header.
    e.preventDefault();
    grid.focus();
    sort(Number(header.dataset["sorts"]), e.shiftKey);
    return;
  }
  const at = (e.target as HTMLElement).closest<HTMLElement>("[data-column]");
  const row = at?.parentElement?.dataset["row"];
  if (at !== null && row !== undefined) {
    choose(Number(row), Number(at.dataset["column"]));
  }
});

document.addEventListener("copy", (e) => {
  const found = tiles.at(chosen.row, chosen.column);
  const isOfGrid = document.activeElement === grid;
  if (found !== undefined && isOfGrid && document.getSelection()?.toString() === "") {
    e.clipboardData?.setData("text/plain", cell(found.column, found.at).copy);
    e.preventDefault();
  }
});

grid.addEventListener("scroll", () => {
  down.follow(grid.scrollTop);
  across.follow(grid.scrollLeft);
  draw();
});

// The browser moves the scrollbar by the wheel, which in a scaled one would pass many rows.
grid.addEventListener(
  "wheel",
  (e) => {
    const size = e.deltaMode === WheelEvent.DOM_DELTA_LINE ? unit.height : 1;
    const isTurned = e.shiftKey && e.deltaX === 0;
    const [x, y] = isTurned ? [e.deltaY, 0] : [e.deltaX, e.deltaY];
    if (!e.ctrlKey && (down.isScaled || across.isScaled)) {
      e.preventDefault();
      down.move(y * size);
      across.move(x * size);
      draw();
    }
  },
  { passive: false },
);

openText.addEventListener("click", () => editor.postMessage({ openText: true }));

new ResizeObserver(draw).observe(grid);
new ResizeObserver(() => {
  measure();
  draw();
}).observe(sample);
// The keys of the editor bring the focus to the page, which gives it to the table where the
// filter does not hold it.
window.addEventListener("focus", () => {
  if (document.activeElement === document.body) {
    grid.focus();
  }
});

window.addEventListener("message", ({ data }: MessageEvent<ToPage>) => {
  if ("show" in data) {
    show(data.show);
  } else if ("distributions" in data) {
    // The plots that r8 gave stay, so that none is asked for again.
    hasPlots = data.distributions;
    draw();
  } else if ("note" in data) {
    tellLines(note, data.note);
  } else if ("arranged" in data) {
    takeRows(data.arranged);
  } else if ("condition" in data) {
    field.take(data.condition, data.number);
  } else if ("styles" in data) {
    hasStyles = true;
    element("roles").textContent = sheetOf(data.styles);
  } else if ("refused" in data) {
    document.body.classList.add("refused");
    tellLines(why, data.refused);
    openText.hidden = !data.isText;
  } else if (data.id === waiting?.id) {
    take(data.page);
  }
});

measure();
// A page in a frame leaves the focus in the prompt that opened the table.
if (document.hasFocus()) {
  grid.focus();
}
editor.postMessage({ ready: true });
