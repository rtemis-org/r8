/** A table that a session holds for a page, and its functions, whose arguments are values. */

import type { Diagnosis, SummaryColumn, TableDocument, TextDocument } from "./documents.ts";

/**
 * An expression of r8 as a value: a constant, `{ val: ["mean sbp"] }` for the cells of a
 * column, and `{ operator: [arguments] }`, such as
 * `{ and: [{ ">=": [{ val: ["age"] }, 18] }, { in: [{ val: ["site"] }, ["A", "O'Neil"]] }] }`.
 * A number is a double, and `{ $integer: 7 }` an integer.
 */
export type Expression =
  | null
  | boolean
  | number
  | string
  | Expression[]
  | { [operator: string]: Expression };

/**
 * The cells of a column. Bit `i % 8` of byte `i >> 3` of `valid` is 1 where the cell `i` holds
 * a value, and `valid` is `null` where no cell is missing. The value in the place of a missing
 * cell has no meaning.
 */
export type ColumnArray = {
  name: string;
  length: number;
  valid: Uint8Array | null;
  unit?: string | null;
  description?: string | null;
  /**
   * Whether r8 withholds the cells, for a column that the page gives. `arrays()` gives no
   * sensitive column.
   */
  sensitive?: boolean;
} & (
  | { kind: "logical"; values: Uint8Array }
  | { kind: "integer"; values: Int32Array }
  /** A `NaN` whose cell is valid is a value of the data. */
  | { kind: "double"; values: Float64Array }
  /** The text of the cell `i` is `values[offsets[i]]` to `values[offsets[i + 1]]`, in UTF-8. */
  | { kind: "character"; values: Uint8Array; offsets: Int32Array }
  /** The days since 1970-01-01. */
  | { kind: "date"; values: Int32Array }
  /** The microseconds since 1970-01-01T00:00:00Z, shown in `zone`, `null` for an unset one. */
  | { kind: "datetime"; values: BigInt64Array; zone: string | null }
  /** The microseconds since the reading 1970-01-01 00:00:00 of a clock in no zone. */
  | { kind: "civil_datetime"; values: BigInt64Array }
  /** The place of each cell's level in `levels`, from 0. */
  | { kind: "factor"; values: Int32Array; levels: string[]; is_ordered: boolean }
);

type Part = { first: number; count: number };

/** What a table asks of its session. */
export type Asks = {
  columns(table: Table, part: Part): Promise<{ count: number; columns: SummaryColumn[] }>;
  page(table: Table, rows: Part, columns: Part): Promise<TableDocument>;
  make(
    name: "filter" | "sort" | "set" | "summarize",
    asked: unknown,
    table: Table,
    bytes?: Blob,
  ): Promise<Table>;
  arrays(names: string[], table: Table): Promise<ColumnArray[]>;
  release(table: Table): Promise<void>;
};

/**
 * A table of r8, which stays in the memory of the worker until `release()` or the end of the
 * session. A call that r8 refuses rejects with an `R8Error`, and one that `Session.stop()` stops
 * with `Stopped`. Where r8 starts again, the session makes the table again.
 */
export class Table {
  readonly rows: number;
  readonly columnCount: number;
  /** What the call that made the table states beside it, such as the rows that it left out. */
  readonly messages: Diagnosis[];
  #asks: Asks;

  constructor(
    asks: Asks,
    { rows, columns, messages }: { rows: number; columns: number; messages: Diagnosis[] },
  ) {
    this.#asks = asks;
    this.rows = rows;
    this.columnCount = columns;
    this.messages = messages;
  }

  /** `count` columns from the column `first`, without a cell. */
  async columns(first = 0, count = this.columnCount): Promise<SummaryColumn[]> {
    return (await this.#asks.columns(this, { first, count })).columns;
  }

  /**
   * `count` rows and columns from the first ones, as `drawDocument()` draws them. A page of the
   * result of `filter()` states no count of missing cells (`missing` is `null`) and no plot,
   * which read whole columns. `summarize()` with `na_count` counts the missing cells of the
   * columns that it names.
   */
  page(rows: Part, columns: Part): Promise<TableDocument> {
    return this.#asks.page(this, rows, columns);
  }

  /** The rows where `condition` is true, which copies no column. */
  async filter(condition: Expression): Promise<Table> {
    checkFinite(condition, "condition of `filter()`");
    return this.#asks.make("filter", condition, this);
  }

  /**
   * The rows in the order of the columns `by`, the first foremost, ascending, and descending in
   * those that `descending` names. Rows of equal keys keep their order, and missing cells are
   * last in both directions.
   *
   * The result holds the positions of the rows, 4 bytes for each, and shares every column. Its
   * `page()` reads the cells of the page alone, and its `arrays()` copies each column asked for
   * twice, into the new order and to the page, where that of an unsorted table copies it once.
   */
  sort(by: string[], { descending = [] }: { descending?: string[] } = {}): Promise<Table> {
    return this.#asks.make("sort", { by, descending }, this);
  }

  /**
   * The table with each column of `columns` replaced or added, by its name:
   * `{ ratio: { "/": [{ val: ["crp"] }, { val: ["albumin"] }] } }`. An aggregate in an
   * expression is over the row's group by the columns `by`, or over the table without them.
   *
   * A `ColumnArray` in place of an expression gives the cells of a column, one for each row of
   * the table in its order, and the key, not the array's `name`, names the column. A replaced
   * column keeps its type, and one that is sensitive stays so. The cells are checked against
   * that type and the rules that read them.
   *
   * The result shares the other columns. That of a filtered or a sorted table copies them.
   */
  async set(
    columns: Record<string, Expression | ColumnArray>,
    { by = [] }: { by?: string[] } = {},
  ): Promise<Table> {
    const arrays: ColumnArray[] = [];
    for (const [name, given] of Object.entries(columns)) {
      if (isArray(given)) arrays.push({ ...given, name });
      else checkFinite(given, `column \`${name}\` of \`set()\``);
    }
    const { places, bytes } = placed(arrays);
    let at = 0;
    const entries = Object.entries(columns).map((entry) => (isArray(entry[1]) ? places[at++] : entry));
    return this.#asks.make("set", { columns: entries, by }, this, arrays.length ? bytes : undefined);
  }

  /**
   * A row for each group of the rows by the columns `by`, or one row without them, and a column
   * for each of `aggregates`, by its name: `{ crp_mean: { mean: [{ val: ["crp"] }] } }`. An
   * expression over an `each()` gives a column for each that it selects.
   */
  async summarize(
    aggregates: Record<string, Expression>,
    { by = [] }: { by?: string[] } = {},
  ): Promise<Table> {
    const entries = Object.entries(aggregates);
    for (const [name, expression] of entries) checkFinite(expression, `column \`${name}\` of \`summarize()\``);
    return this.#asks.make("summarize", { columns: entries, by }, this);
  }

  /** The cells of the columns `names`, in their order. A sensitive column is refused. */
  arrays(names: string[]): Promise<ColumnArray[]> {
    return this.#asks.arrays(names, this);
  }

  /** Lets the table go. Its arrays stay, and so do the tables made from it. */
  release(): Promise<void> {
    return this.#asks.release(this);
  }
}

/**
 * Refuses `undefined` and a number that is not finite, which JSON writes as `null`, a missing
 * value of r8.
 */
function checkFinite(of: Expression | undefined, name: string): void {
  if (of === undefined) {
    throw new TypeError(
      `Every part of the ${name} must have a value, and one was left out.\n  Suggestion: look for JavaScript's \`undefined\` among the values that the page puts into it`,
    );
  }
  if (typeof of === "number" && !Number.isFinite(of)) {
    throw new RangeError(`Each number in the ${name} must be finite, not ${of}.`);
  }
  if (typeof of === "object" && of !== null) {
    for (const inner of Object.values(of)) checkFinite(inner, name);
  }
}

/** Where the cells of a column stand in the bytes beside a document. */
export type ArrayPlace = {
  name: string;
  kind: ColumnArray["kind"];
  values: [number, number];
  valid: [number, number] | null;
  offsets?: [number, number];
  levels?: string[];
  is_ordered?: boolean;
  zone?: string | null;
  unit?: string | null;
  description?: string | null;
};

const NUMBERS = {
  logical: Uint8Array,
  integer: Int32Array,
  double: Float64Array,
  character: Uint8Array,
  date: Int32Array,
  datetime: BigInt64Array,
  civil_datetime: BigInt64Array,
  factor: Int32Array,
};

/** The arrays of the columns whose cells `bytes` holds, which they share. */
export function arraysOf(rows: number, places: ArrayPlace[], bytes: ArrayBuffer): ColumnArray[] {
  return places.map((place) => {
    const { name, kind, valid, offsets, levels, is_ordered, zone, unit, description } = place;
    const Values = NUMBERS[kind];
    const [from, to] = place.values;
    const made = {
      name,
      kind,
      length: rows,
      valid: valid && new Uint8Array(bytes, valid[0], valid[1] - valid[0]),
      values: new Values(bytes, from, (to - from) / Values.BYTES_PER_ELEMENT),
      ...(offsets && { offsets: new Int32Array(bytes, offsets[0], rows + 1) }),
      ...(levels && { levels, is_ordered }),
      ...(zone !== undefined && { zone }),
      unit,
      description,
    };
    return made as ColumnArray;
  });
}

/** Whether what a page gives a column is an array: an expression has one key, its operator. */
const isArray = (given: Expression | ColumnArray): given is ColumnArray =>
  typeof given === "object" && given !== null && "kind" in given && "values" in given;

/**
 * The places of `arrays` in the bytes that hold a copy of them, each at a multiple of 8. An
 * array of another class than its kind has is refused, whose bytes would be read as other
 * numbers.
 */
export function placed(arrays: ColumnArray[]): { places: unknown[]; bytes: Blob } {
  const parts: Uint8Array<ArrayBuffer>[] = [];
  let end = 0;
  const add = (of: ArrayBufferView): [number, number] => {
    const from = Math.ceil(end / 8) * 8;
    parts.push(new Uint8Array(from - end));
    parts.push(new Uint8Array(of.buffer as ArrayBuffer, of.byteOffset, of.byteLength));
    end = from + of.byteLength;
    return [from, end];
  };
  const places = arrays.map((array) => {
    const { name, kind, length, values, valid, ...rest } = array;
    const of = `of the column \`${name}\``;
    if (!Object.hasOwn(NUMBERS, kind)) {
      const kinds = Object.keys(NUMBERS).map((k) => `"${k}"`);
      throw new TypeError(
        `\`kind\` ${of} must be ${kinds.slice(0, -1).join(", ")}, or ${kinds.at(-1)}, not ${described(kind)}.`,
      );
    }
    if (!Number.isSafeInteger(length) || length < 0) {
      throw new TypeError(`\`length\` ${of} must be a whole number of cells, not ${described(length)}.`);
    }
    checkClass(values, NUMBERS[kind], `\`values\` ${of}`);
    if (valid) checkClass(valid, Uint8Array, `\`valid\` ${of}`);
    if (array.kind === "character") checkClass(array.offsets, Int32Array, `\`offsets\` ${of}`);
    if (array.kind === "factor") {
      const { levels } = array;
      if (!Array.isArray(levels) || levels.some((level) => typeof level !== "string")) {
        throw new TypeError(`\`levels\` ${of} must be an array of strings.`);
      }
    }
    return {
      ...rest,
      name,
      kind,
      rows: length,
      values: add(values),
      valid: valid ? add(valid) : null,
      ...(array.kind === "character" && { offsets: add(array.offsets) }),
    };
  });
  return { places, bytes: new Blob(parts) };
}

function checkClass(of: unknown, expected: { new (): object; name: string }, name: string): void {
  if (of instanceof expected) return;
  const article = expected === Int32Array ? "an" : "a";
  throw new TypeError(`${name} must be ${article} ${expected.name}, not ${described(of)}.`);
}

/** A value in a message: a string in quotes, and an object by its class. */
function described(of: unknown): string {
  if (typeof of === "object" && of !== null) return `a value of the class ${of.constructor?.name}`;
  return typeof of === "string" ? JSON.stringify(of) : String(of);
}

/** The texts of the cells `from` to `to` of a column of texts, `null` for a missing one. */
export function textsOf(
  column: ColumnArray & { kind: "character" },
  from = 0,
  to = column.length,
): (string | null)[] {
  const { values, offsets, valid } = column;
  const decoder = new TextDecoder();
  const cell = (i: number) => {
    if (valid && !(((valid[i >> 3] ?? 0) >> (i % 8)) & 1)) return null;
    return decoder.decode(values.subarray(offsets[i], offsets[i + 1]));
  };
  const [first, last] = [Math.max(0, from), Math.min(to, column.length)];
  return Array.from({ length: Math.max(0, last - first) }, (_, i) => cell(first + i));
}

/** A call that r8 refuses, with the document of its message. */
export class R8Error extends Error {
  readonly document: TextDocument;

  constructor(document: TextDocument) {
    super(document.lines.map((line) => line.map(([text]) => text).join("")).join("\n"));
    this.name = "R8Error";
    this.document = document;
  }
}

/** The end of a call over a table that `Session.stop()` stopped. */
export class Stopped extends Error {
  constructor() {
    super("This call was stopped before it gave an answer.\n  Suggestion: make the call again");
    this.name = "Stopped";
  }
}
