/** A table that a session holds for a page, and its functions, whose arguments are values. */

import type {
  Diagnosis,
  DistributionsDocument,
  RecipeEntry,
  SummaryColumn,
  TableDocument,
  TextDocument,
  TextForm,
} from "./documents.ts";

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
  | { kind: "factor"; values: Int32Array; levels: string[]; isOrdered: boolean }
);

type Slice = { offset: number; count: number };

/** A file that takes a table. */
type Target = { file: string; overwrite: boolean; descriptor?: boolean };

/** What a table asks of its session. */
export type Asks = {
  columns(table: Table, part: Slice): Promise<{ columns: SummaryColumn[] }>;
  page(table: Table, rows: Slice, columns: Slice): Promise<Omit<TableDocument, "output_id">>;
  make(
    name:
      | "apply_recipe"
      | "deduplicate"
      | "filter"
      | "omit_missing"
      | "pairwise_cor"
      | "sort"
      | "set"
      | "select"
      | "drop"
      | "relevel"
      | "rename"
      | "require_nonmissing"
      | "rows_at_extremes"
      | "sample"
      | "unpivot"
      | "write_cells"
      | "summarize",
    asked: unknown,
    table: Table,
    bytes?: Blob,
  ): Promise<Table>;
  slice(rows: Slice, table: Table): Promise<Table>;
  bindRows(below: Table, table: Table): Promise<Table>;
  distributions(asked: unknown, table: Table): Promise<DistributionsDocument>;
  hash(table: Table, include: boolean): Promise<string>;
  arrays(names: string[], table: Table): Promise<ColumnArray[]>;
  write(name: "write" | "write_table", asked: Target, table: Table): Promise<Diagnosis[]>;
  release(table: Table): Promise<void>;
};

/**
 * A table of r8, which stays in the memory of the worker until `release()` or the end of the
 * session. A call that r8 refuses rejects with an `R8Error`, and one that `Session.interrupt()` ends
 * with `InterruptedError`. Where r8 starts again, the session makes the table again.
 */
export class Table {
  readonly rowCount: number;
  readonly columnCount: number;
  /** What the call that made the table states beside it, such as the rows that it left out. */
  readonly messages: Diagnosis[];
  /** The form of the CSV or TSV file that `Session.readTable()` read the table from, as r8 found it. */
  readonly textForm?: TextForm;
  #asks: Asks;

  constructor(
    asks: Asks,
    {
      n_rows,
      n_columns,
      messages,
      text_form,
    }: { n_rows: number; n_columns: number; messages: Diagnosis[]; text_form?: TextForm },
  ) {
    this.#asks = asks;
    this.rowCount = n_rows;
    this.columnCount = n_columns;
    this.messages = messages;
    this.textForm = text_form;
  }

  /** `count` columns from the one at `offset`, which counts from 0, without a cell. */
  async columns(offset = 0, count = this.columnCount): Promise<SummaryColumn[]> {
    return (await this.#asks.columns(this, { offset, count })).columns;
  }

  /**
   * `count` rows and columns from the ones at `offset`, which counts from 0, as `drawDocument()` draws them. A page of the
   * result of `filter()` states no count of missing cells (`missing` is `null`) and no plot,
   * which read whole columns. `summarize()` with `na_count` counts the missing cells of the
   * columns that it names. A table is no output of the session, so its page has no `output_id`, and
   * `drawDocument()` gives it no buttons.
   */
  page(rows: Slice, columns: Slice): Promise<Omit<TableDocument, "output_id">> {
    return this.#asks.page(this, rows, columns);
  }

  /**
   * The rows where `condition` is true, which copies no column. The promise rejects where the
   * condition is missing in a row, as `{ ">": [{ val: ["age"] }, 60] }` is where `age` is missing.
   * `{ "??": [condition, false] }` leaves these rows out, and `true` keeps them.
   */
  async filter(condition: Expression): Promise<Table> {
    checkFinite(condition, "condition of `filter()`");
    return this.#asks.make("filter", condition, this);
  }

  /**
   * The table after each entry of the recipe of a view, in their order, which copies no column.
   * The document of the `R8Error` of a refusal states the `entry` refused.
   */
  applyRecipe(recipe: RecipeEntry[]): Promise<Table> {
    return this.#asks.make("apply_recipe", recipe, this);
  }

  /**
   * The rows in the order of the columns `by`, the first foremost, ascending, and descending in
   * those that `descending` names. Rows of equal keys keep their order, and in both
   * directions `NaN` follows the numbers, and missing cells are last.
   *
   * The result holds the positions of the rows, 4 bytes for each, and shares every column. Its
   * `page()` reads the cells of the page alone, and its `arrays()` copies each column asked for
   * twice, into the new order and to the page, where that of an unsorted table copies it once.
   */
  sort(by: string[], { descending = [] }: { descending?: string[] } = {}): Promise<Table> {
    return this.#asks.make("sort", { by, descending }, this);
  }

  /**
   * The first of the rows that are equal in the columns `by`, or in every column without `by`,
   * in the order of the table. A missing cell equals another, and a `NaN` another
   * `NaN`. The result shares the columns.
   */
  deduplicate({ by }: { by?: string[] } = {}): Promise<Table> {
    return this.#asks.make("deduplicate", { by }, this);
  }

  /**
   * The rows that have a value in each of the columns `columns`, or in every column without
   * them, in the order of the table. Such a column then holds no missing cell, unless the
   * table's type declares that it can. A `NaN` is a number and stays. A message of the result
   * states the number of the rows left out.
   */
  omitMissing(columns?: string[]): Promise<Table> {
    return this.#asks.make("omit_missing", { columns }, this);
  }

  /**
   * The table, whose columns `columns`, or every column without them, must have a value in every
   * row. A missing cell is an error that names its column and its row.
   */
  requireNonmissing(columns?: string[]): Promise<Table> {
    return this.#asks.make("require_nonmissing", { columns }, this);
  }

  /**
   * The correlation of each pair of the columns of numbers `columns`, a row for each pair:
   * `column_x`, `column_y`, `correlation`, which is `NaN` where it is undefined, and `n_used`,
   * the number of rows that it reads. Spearman's coefficient gives equal values the mean of
   * their ranks. A missing cell makes a correlation missing, and a `NaN` makes it `NaN`; with
   * `skipMissing`, a pair leaves out the rows where one of its cells is missing.
   */
  pairwiseCor(
    columns: string[],
    {
      coefficient = "pearson",
      skipMissing = false,
    }: { coefficient?: "pearson" | "spearman"; skipMissing?: boolean } = {},
  ): Promise<Table> {
    return this.#asks.make("pairwise_cor", { columns, coefficient, skip_missing: skipMissing }, this);
  }

  /**
   * At most `n` of the rows, chosen at random, in the order of the table. The result shares the
   * columns, and its `seed` gives the same sample again. Without `seed`, each call draws one, a
   * whole number below 4,294,967,296.
   *
   * With `by`, the first `minPerGroup` rows that are chosen of each group of equal cells in those
   * columns come before the others; where `n` has no room for them, the groups share it evenly.
   *
   * A row is chosen by its position in the table that `filter()` and `sort()` read. With one
   * seed, a larger `n` adds rows, and a filter keeps the sampled rows that it selects.
   */
  async sample(
    n: number,
    { seed, by = [], minPerGroup = 0 }: { seed?: number; by?: string[]; minPerGroup?: number } = {},
  ): Promise<Table & { readonly seed: number }> {
    const used = seed ?? (crypto.getRandomValues(new Uint32Array(1))[0] as number);
    for (const [name, value] of Object.entries({ n, seed: used, minPerGroup })) {
      if (Number.isSafeInteger(value) && value >= 0) continue;
      throw new RangeError(
        `\`${name}\` of \`sample()\` must be a whole number from 0 to 9,007,199,254,740,991, not ${value}.`,
      );
    }
    if (minPerGroup > 0 && by.length === 0) {
      throw new TypeError(
        "`by` of `sample()` must name at least one column where `minPerGroup` is given, not none: `minPerGroup` is a number of rows from each group, and the columns of `by` make the groups.\n  Suggestion: name a column in `by`, or leave `minPerGroup` out",
      );
    }
    if (by.length > 0 && minPerGroup === 0) {
      throw new RangeError(
        "`minPerGroup` of `sample()` must be at least 1 where `by` names columns: it is the number of rows to choose from each group, and the columns of `by` make the groups.\n  Suggestion: add `minPerGroup: 1` or a larger number, or leave `by` out for a sample of all rows",
      );
    }
    const made = await this.#asks.make("sample", { n, seed: used, by, min_per_group: minPerGroup }, this);
    return Object.assign(made, { seed: used });
  }

  /**
   * The rows with the lowest or the highest cell of one of `columns`, each once, in the order of
   * the table: among all rows, or in each group of equal cells in the columns `by`. Of equal
   * cells, the first in the table that `filter()` and `sort()` read is taken. A missing cell and
   * `NaN` are neither. The columns hold numbers, dates, date-times, or an ordered factor. The
   * result shares the columns.
   */
  rowsAtExtremes(columns: string[], { by = [] }: { by?: string[] } = {}): Promise<Table> {
    return this.#asks.make("rows_at_extremes", { columns, by }, this);
  }

  /**
   * The counts of the cells of `columns`: by bins that r8 chooses, 20 at most, for numbers, dates,
   * and date-times, and by level for factors, texts, and logicals. Above `maxLevels` levels, the
   * most frequent keep their counts, and the last count is that of the others.
   *
   * The rows where the condition `subgroup` is true are counted a second time, in the same bins and
   * levels. A sensitive column has the number of its missing cells over every row alone.
   */
  async distributions(
    columns: string[],
    { subgroup, maxLevels = 20 }: { subgroup?: Expression; maxLevels?: number } = {},
  ): Promise<DistributionsDocument> {
    if (subgroup !== undefined) checkFinite(subgroup, "condition that chooses rows, `subgroup` of `distributions()`,");
    if (!Number.isSafeInteger(maxLevels) || maxLevels < 1) {
      throw new RangeError(
        `\`maxLevels\` of \`distributions()\` must be a whole number from 1, not ${maxLevels}.`,
      );
    }
    return this.#asks.distributions({ columns, subgroup, max_levels: maxLevels }, this);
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
   * `types` states the type of columns of the call, which a replaced one takes in place of its
   * own: `set({ visit: { val: ["visit"] } }, { types: { visit: "double" } })` changes the type of
   * a column. A cell that the type cannot hold is refused.
   *
   * The result shares the other columns. That of a filtered or a sorted table copies them.
   */
  async set(
    columns: Record<string, Expression | ColumnArray>,
    { by = [], types = {} }: { by?: string[]; types?: Record<string, StatedKind> } = {},
  ): Promise<Table> {
    for (const [name, kind] of Object.entries(types)) {
      if (!Object.hasOwn(columns, name)) {
        throw new TypeError(
          `\`types\` must name columns of this call of \`set()\`, not \`${name}\`.\n  Suggestion: to change the type of \`${name}\` alone, give the column itself as well: { ${JSON.stringify(name)}: { val: [${JSON.stringify(name)}] } }`,
        );
      }
      checkKind(kind, STATED, `The type of the column \`${name}\` in \`types\``);
    }
    const arrays: ColumnArray[] = [];
    for (const [name, given] of Object.entries(columns)) {
      if (isArray(given)) arrays.push({ ...given, name });
      else checkFinite(given, `column \`${name}\` of \`set()\``);
    }
    const { places, bytes } = placed(arrays);
    let at = 0;
    const entries = Object.entries(columns).map((entry) => (isArray(entry[1]) ? places[at++] : entry));
    return this.#asks.make("set", { columns: entries, by, types }, this, arrays.length ? bytes : undefined);
  }

  /**
   * The table of the columns `names`: those that its type declares in their declared order, then
   * the others in the order of `names`. The result shares the columns, and that of `drop()` and
   * `rename()` does too; where the table is filtered or sorted and its type declares columns,
   * they are copied.
   */
  select(names: string[]): Promise<Table> {
    return this.#asks.make("select", names, this);
  }

  /** `count` rows from the one at `offset`, which counts from 0, as far as the table has them, which share the columns. */
  slice(rows: Slice): Promise<Table> {
    return this.#asks.slice(rows, this);
  }

  /**
   * The rows of the table, then those of `below`, a table of the session with the same columns:
   * their names, their order, their types, and their units. A factor takes the levels of both
   * where its type is open. A value of a unique column that both tables hold is refused.
   */
  bindRows(below: Table): Promise<Table> {
    return this.#asks.bindRows(below, this);
  }

  /**
   * The hash of the table's type, cells, units, descriptions, and rules, `sha256:` and 64 digits,
   * which r8 in R and in Python give an equal table. A filtered or a sorted table has the hash
   * of a table of its rows in their order. A table with a sensitive column is refused, since
   * a guess of a cell can be checked against the hash; `sensitive: "include"` gives its hash,
   * which reads those cells as it reads any other.
   */
  hash({ sensitive = "refuse" }: { sensitive?: "refuse" | "include" } = {}): Promise<string> {
    return this.#asks.hash(this, sensitive === "include");
  }

  /** The table without the columns `names`. */
  drop(names: string[]): Promise<Table> {
    return this.#asks.make("drop", names, this);
  }

  /** The table with each column of `from` under the name at its place in `to`. */
  rename(from: string[], to: string[]): Promise<Table> {
    return this.#asks.make("rename", { from, to }, this);
  }

  /**
   * The table whose column `column`, of texts or categorical, has exactly the levels `levels`, in
   * their order. A level that a cell of the table holds and `levels` lacks is refused with the
   * number of its cells, and one that no cell holds is removed, which `messages` states.
   */
  setLevels(column: string, levels: string[]): Promise<Table> {
    return this.#asks.make("relevel", { column, levels }, this);
  }

  /**
   * The table with each level of `from` of the categorical column `column` under the name at its
   * place in `to`. Levels of one new name become one level, at the earliest of their places.
   */
  renameLevels(column: string, from: string[], to: string[]): Promise<Table> {
    return this.#asks.make("relevel", { column, from, to }, this);
  }

  /**
   * The long form of the table: a row for each of the columns `columns` of each row, with the
   * column's name in the factor `namesTo` and its cell in the column `valuesTo`, `value` by
   * default. The other columns repeat. `labels` takes the place of the names, one for each
   * column, and `dropMissing` leaves out the rows whose value is missing, and
   * keeps those of `NaN`.
   */
  unpivot(
    columns: string[],
    {
      namesTo = "name",
      valuesTo,
      labels,
      dropMissing = false,
    }: { namesTo?: string; valuesTo?: string; labels?: string[]; dropMissing?: boolean } = {},
  ): Promise<Table> {
    const names = { names_to: namesTo, values_to: valuesTo, labels };
    return this.#asks.make("unpivot", { columns, ...names, drop_missing: dropMissing }, this);
  }

  /**
   * The table with the cells of `columns` in the rows at `rowOffsets`, from 0 as the
   * offsets of `page()`. Each array holds one cell for each row, or one cell for all of them, and its
   * key names a column of the table, which keeps its type, its unit, and its mark.
   *
   * The call copies each column that it writes, so that many cells of one call cost what one
   * does. That of a filtered or a sorted table copies every column.
   */
  async writeCells(
    rowOffsets: ArrayLike<number>,
    columns: Record<string, ColumnArray>,
  ): Promise<Table> {
    const at = Array.from(rowOffsets);
    // The module takes a row as 32 bits, and the core refuses one that the table lacks.
    const wrong = at.find((row) => !Number.isInteger(row) || row < 0 || row > 0xffffffff);
    if (wrong !== undefined) {
      throw new RangeError(
        `Each row of \`writeCells()\` must be a whole number from 0 to 4,294,967,295, not ${wrong}.`,
      );
    }
    const arrays = Object.entries(columns).map(([name, array]) => ({ ...array, name }));
    for (const { name, unit, description, sensitive } of arrays) {
      const stated = Object.entries({ unit, description, sensitive }).find(([, fact]) => fact);
      if (!stated) continue;
      throw new TypeError(
        `The cells of the column \`${name}\` must have no \`${stated[0]}\` in \`writeCells()\`, which keeps that of the column.\n  Suggestion: leave \`${stated[0]}\` out, or state it with \`set()\``,
      );
    }
    const { places, bytes } = placed(arrays);
    return this.#asks.make("write_cells", { rows: at, columns: places }, this, bytes);
  }

  /**
   * Writes the table with its type, its units, and its rules to the `.r8d` file `file` of the
   * session, which `Session.read()` reads and `Session.readFile()` gives the page. A file of
   * that name is replaced with `overwrite` alone.
   */
  async write(file: string, { overwrite = false }: { overwrite?: boolean } = {}): Promise<void> {
    await this.#asks.write("write", { file, overwrite }, this);
  }

  /**
   * Writes the cells to the file `file` of the session, whose name ends in `.csv`, `.tsv`, or
   * `.parquet`, and gives what the write states. With `descriptor` it writes the types too: into
   * a Parquet file, and beside another one as `<file>.r8h`, by which `Session.readTable()` reads them.
   * A table with a sensitive column is refused.
   */
  writeTable(
    file: string,
    { overwrite = false, descriptor = false }: { overwrite?: boolean; descriptor?: boolean } = {},
  ): Promise<Diagnosis[]> {
    return this.#asks.write("write_table", { file, overwrite, descriptor }, this);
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
export function checkFinite(of: Expression | undefined, name: string): void {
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
      ...(levels && { levels, isOrdered: is_ordered }),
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
    checkKind(kind, Object.keys(NUMBERS), `\`kind\` ${of}`);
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
      ...(array.kind === "factor" && { is_ordered: array.isOrdered }),
    };
  });
  return { places, bytes: new Blob(parts) };
}

/** The kinds whose type states nothing more, as a factor's states its levels. */
type StatedKind = Exclude<ColumnArray["kind"], "factor">;

const STATED = Object.keys(NUMBERS).filter((kind) => kind !== "factor");

function checkKind(kind: unknown, of: string[], name: string): void {
  if (of.some((one) => one === kind)) return;
  const kinds = of.map((one) => `"${one}"`);
  throw new TypeError(
    `${name} must be ${kinds.slice(0, -1).join(", ")}, or ${kinds.at(-1)}, not ${described(kind)}.`,
  );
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

/** The end of a call over a table that `Session.interrupt()` ended. */
export class InterruptedError extends Error {
  constructor() {
    super("This call was stopped before it gave an answer.\n  Suggestion: make the call again");
    this.name = "InterruptedError";
  }
}
