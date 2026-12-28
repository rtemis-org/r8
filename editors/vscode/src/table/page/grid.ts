// The places of a table's cells on the page: what is in sight, and which parts of the table
// to ask r8 for. Nothing here draws.

import type { Column, Decimals, Order, Page, Range, RoleStyles } from "../messages.ts";

/** The longest side of an element, in pixels, which every browser of VS Code draws. */
const LONGEST = 15_000_000;
/** The rows and the columns of a tile, the part of a table that r8 gives at once. */
export const TILE = { rows: 200, columns: 50 };
/** The tiles kept at most. */
const MOST_TILES = 24;

/** `(value, from, to) -> number`: the value, or the end that it passes. */
export function within(value: number, from: number, to: number): number {
  return Math.max(from, Math.min(value, to));
}

/** One direction of the page: how far the table has moved, and where its scrollbar stands,
 * which moves by less than the table where the table is longer than an element can be. */
export class Way {
  /** The pixels of the table before the first one in sight. */
  offset = 0;
  #total = 0;
  #view = 0;

  /** The length of the table is `total`, of which `view` is in sight. */
  resize(total: number, view: number): void {
    this.#total = total;
    this.#view = view;
    this.offset = this.#within(this.offset);
  }

  /** The length of the element that the scrollbar measures. */
  get length(): number {
    return Math.min(this.#total, LONGEST);
  }

  get isScaled(): boolean {
    return this.#total > LONGEST;
  }

  /** The place of the scrollbar. */
  get bar(): number {
    const [moves, all] = [this.length - this.#view, this.#total - this.#view];
    return all <= 0 ? 0 : (this.offset * moves) / all;
  }

  /** Moves the table by `pixels`. */
  move(pixels: number): void {
    this.offset = this.#within(this.offset + pixels);
  }

  /** Moves the table to where the user has put the scrollbar. A place that differs by less
   * than two pixels is the one that this side gave it, which the browser rounds. */
  follow(bar: number): void {
    if (Math.abs(bar - this.bar) >= 2 || !this.isScaled) {
      const moves = this.length - this.#view;
      const offset = moves <= 0 ? 0 : Math.round((bar * (this.#total - this.#view)) / moves);
      this.offset = this.#within(offset);
    }
  }

  /** Moves the table no further than it takes to show the part from `start` to `end`, of
   * which the start wins. */
  reveal(start: number, end: number): void {
    this.offset = this.#within(Math.min(Math.max(this.offset, end - this.#view), start));
  }

  #within(offset: number): number {
    return within(offset, 0, Math.max(0, this.#total - this.#view));
  }
}

/** The widths of the columns in characters, each `first` until its cells are known. */
export class Widths {
  readonly #widths: Float64Array;
  /** Where each column starts, and where the last one ends. */
  readonly #starts: Float64Array;

  constructor(count: number, first: number) {
    this.#widths = new Float64Array(count).fill(first);
    this.#starts = Float64Array.from({ length: count + 1 }, (_, i) => i * first);
  }

  get total(): number {
    return this.#starts.at(-1) ?? 0;
  }

  start(column: number): number {
    return this.#starts[column] ?? this.total;
  }

  width(column: number): number {
    return this.#widths[column] ?? 0;
  }

  /** Gives the columns from `from` on these widths. */
  set(from: number, widths: number[]): void {
    this.#widths.set(widths, from);
    for (let i = from; i < this.#widths.length; i++) {
      this.#starts[i + 1] = this.start(i) + this.width(i);
    }
  }

  /** The column that holds the place `x`, in characters. */
  at(x: number): number {
    let [low, high] = [0, Math.max(0, this.#widths.length - 1)];
    while (low < high) {
      const middle = (low + high + 1) >> 1;
      if (this.start(middle) <= x) {
        low = middle;
      } else {
        high = middle - 1;
      }
    }
    return low;
  }
}

/** The parts of a table that r8 gave, of which those in sight stay. */
export class Tiles {
  /** Each page by its place, the one that was in sight last at the end. */
  readonly #pages = new Map<string, Page>();
  readonly #decimals = new Map<number, Decimals>();
  readonly #columns = new Map<number, Column>();
  readonly #missing = new Map<number, number>();
  readonly #plots = new Map<number, [string, string]>();

  /** The part to ask r8 for next to show `rows` and `columns`; nothing where r8 gave it. */
  next(rows: Range, columns: Range): { rows: Range; columns: Range } | undefined {
    const places = [...tiles(rows, TILE.rows)].flatMap((r) =>
      [...tiles(columns, TILE.columns)].map((c): [number, number] => [r, c]),
    );
    const isHeld = places.map(([r, c]) => this.#touch(r, c));
    // The first page of a part far from the others gives its columns their decimals.
    if (places.length > 0 && !isHeld.includes(true)) {
      this.#pages.clear();
      this.#decimals.clear();
    }
    const place = places[isHeld.indexOf(false)];
    return place && {
      rows: [place[0], place[0] + TILE.rows],
      columns: [place[1], place[1] + TILE.columns],
    };
  }

  /** The decimals of `columns` as an earlier page gave them. */
  decimals([from, to]: Range): (Decimals | null)[] {
    return Array.from({ length: to - from }, (_, i) => this.#decimals.get(from + i) ?? null);
  }

  add(page: Page): void {
    this.#pages.set(key(page.row_offset, page.column_offset), page);
    this.count(page);
    page.columns.forEach((column, i) => {
      const { decimals } = column;
      this.#columns.set(page.column_offset + i, column);
      if (decimals !== undefined) {
        this.#decimals.set(page.column_offset + i, decimals);
      }
    });
    for (const [oldest] of this.#pages) {
      if (this.#pages.size <= MOST_TILES) {
        break;
      }
      this.#pages.delete(oldest);
    }
  }

  /** Leaves out the cells, for other rows of the same table. */
  clear(): void {
    this.#pages.clear();
  }

  /** Whether r8 gave no column yet. */
  get isEmpty(): boolean {
    return this.#columns.size === 0;
  }

  /** The column at the position `column` for its header, also while its cells are asked for. */
  header(column: number): Column | undefined {
    return this.#columns.get(column);
  }

  /** Keeps the counts of missing cells and the plots that `page` states. */
  count(page: Page): void {
    page.columns.forEach(({ missing, plot }, i) => {
      if (missing !== null) {
        this.#missing.set(page.column_offset + i, missing);
      }
      if (plot !== undefined) {
        this.#plots.set(page.column_offset + i, plot);
      }
    });
  }

  /** The plot of the column `column`, where r8 gave it. */
  plot(column: number): [string, string] | undefined {
    return this.#plots.get(column);
  }

  /** The missing cells of the whole column `column`, where they are counted. */
  missing(column: number): number | undefined {
    return this.#missing.get(column);
  }

  /** The column at the position `column` with the cells of a page that holds `row`, the
   * place of the row among them, and the row's number in the table. */
  at(row: number, column: number): { column: Column; at: number; number: number } | undefined {
    const first = row - (row % TILE.rows);
    const page = this.#pages.get(key(first, column - (column % TILE.columns)));
    const found = page?.columns[column % TILE.columns];
    const at = row - first;
    return found && { column: found, at, number: page.numbers?.[at] ?? page.first_row_number + at };
  }

  #touch(row: number, column: number): boolean {
    const page = this.#pages.get(key(row, column));
    if (page !== undefined) {
      this.#pages.delete(key(row, column));
      this.#pages.set(key(row, column), page);
    }
    return page !== undefined;
  }
}

const key = (row: number, column: number) => `${row} ${column}`;

/** The first position of each tile of `size` that `range` touches. */
function* tiles([from, to]: Range, size: number): Generator<number> {
  for (let i = from - (from % size); i < to; i += size) {
    yield i;
  }
}

type Kind = "value" | "missing" | "sensitive";

/** The text of a cell on the page, and the one that a copy takes. A sensitive column's
 * cells, which stay in r8, have none to copy. */
export function cell(column: Column, at: number): { text: string; copy: string; kind: Kind } {
  const shown = column.cells?.[at];
  if (column.sensitive || column.cells === undefined) {
    return { text: "<sensitive>", copy: "", kind: "sensitive" };
  }
  return typeof shown === "string"
    ? { text: shown, copy: column.exact?.[at] ?? shown, kind: "value" }
    : { text: column.missing_text, copy: column.missing_text, kind: "missing" };
}

/** The lines of a column's header: its name, its type, and its missing cells. */
export function headerOf(column: Column, missing: number | undefined): string[] {
  return [column.name, column.type, missing ? `${missing.toLocaleString("en-US")} missing` : ""];
}

/** What a column's header writes after its type, on one line with it: in parentheses,
 * the unit, and the zone or the count of levels. */
export function qualifierOf({ unit, qualifier }: Column): string {
  const texts = [unit, qualifier].filter((text) => text !== null);
  return texts.length === 0 ? "" : `(${texts.join(", ")})`;
}

/** The columns to sort by after a click on the header of `name`: it goes from none to
 * ascending, to descending, and to none. The others stay where the click `adds`. */
export function ordered(by: readonly Order[], name: string, adds: boolean): Order[] {
  const last = by.find((o) => o.name === name);
  const next = last?.descending ? [] : [{ name, descending: last !== undefined }];
  if (!adds) {
    return next;
  }
  return last === undefined ? [...by, ...next] : by.flatMap((o) => (o === last ? next : [o]));
}

/** The mark of the order of the column `name`, with its place where there are several. */
export function markOf(by: readonly Order[], name: string): string {
  const at = by.findIndex((o) => o.name === name);
  const place = by.length > 1 ? String(at + 1) : "";
  return at < 0 ? "" : `${by[at]?.descending ? "▼" : "▲"}${place} `;
}

/** The characters of the widest text of a column, its header among them. */
export function widest(column: Column): number {
  const lengths = (column.cells ?? []).map((_, i) => cell(column, i).text.length);
  // The count of the missing cells can come later.
  const { name, type } = column;
  const header = [name.length, `${type} ${qualifierOf(column)}`.trimEnd().length];
  return lengths.concat(header, 13).reduce((a, b) => Math.max(a, b));
}

/** The rules of the page for the roles of r8's print, on the light and the dark themes of
 * VS Code. A theme of high contrast keeps its own color where that of the role has less than
 * 4.5 to 1 on a white or a black background. */
export function sheetOf(styles: RoleStyles): string {
  const rules = Object.entries(styles).flatMap(([role, { light, dark }]) => [
    `.vscode-light .r8-role-${role} { ${light} }`,
    `.vscode-dark .r8-role-${role} { ${dark} }`,
    contrast(light, 1) < 4.5 ? "" : `.vscode-high-contrast-light .r8-role-${role} { ${light} }`,
    contrast(dark, 0) < 4.5 ? "" : `.vscode-high-contrast:not(.vscode-high-contrast-light) .r8-role-${role} { ${dark} }`,
  ]);
  return rules.filter(Boolean).join("\n");
}

/** The contrast by WCAG of the color `#RRGGBB` in `style` with a background of the luminance
 * `ground`; that of a style without a color is the theme's own. */
function contrast(style: string, ground: number): number {
  const parts = /#(..)(..)(..)/.exec(style)?.slice(1);
  if (parts === undefined) {
    return Number.POSITIVE_INFINITY;
  }
  const [red = 0, green = 0, blue = 0] = parts.map((part) => {
    const of = Number.parseInt(part, 16) / 255;
    return of <= 0.04045 ? of / 12.92 : ((of + 0.055) / 1.055) ** 2.4;
  });
  const own = 0.2126 * red + 0.7152 * green + 0.0722 * blue;
  return (Math.max(own, ground) + 0.05) / (Math.min(own, ground) + 0.05);
}
