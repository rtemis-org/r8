/** The arrays of a table over the bytes that r8 gives, without a browser. */

import assert from "node:assert/strict";
import { test } from "node:test";
import { type ArrayPlace, type Asks, type ColumnArray, Table, arraysOf, placed, textsOf } from "../src/table.ts";

test("arrays share the bytes, each at its place and in its kind", () => {
  const bytes = new ArrayBuffer(72);
  new Uint8Array(bytes)[0] = 0b101;
  new Float64Array(bytes, 8, 3).set([1.5, 0, Number.NaN]);
  new Int32Array(bytes, 32, 4).set([0, 2, 2, 5]);
  new TextEncoder().encodeInto("éabc", new Uint8Array(bytes, 48, 5));
  new BigInt64Array(bytes, 56, 2).set([-1n, 7n]);
  const [crp, site] = arraysOf(
    3,
    [
      { name: "crp", kind: "double", values: [8, 32], valid: [0, 1] },
      { name: "site", kind: "character", values: [48, 53], offsets: [32, 48], valid: [0, 1] },
    ],
    bytes,
  );
  assert(crp?.kind === "double" && site?.kind === "character");
  assert.deepEqual([...crp.values], [1.5, 0, Number.NaN]);
  assert.equal(crp.values.buffer, bytes);
  assert.deepEqual(textsOf(site), ["é", null, "abc"]);
  assert.deepEqual(textsOf(site, 2, 9), ["abc"]);
  assert.deepEqual(textsOf(site, 5, 9), []);
  const [at] = arraysOf(
    2,
    [{ name: "at", kind: "datetime", values: [56, 72], valid: null, zone: null }],
    bytes,
  );
  assert(at?.kind === "datetime");
  assert.deepEqual([[...at.values], at.zone, at.valid], [[-1n, 7n], null, null]);
});

test("a value that JSON writes as null is refused before r8 is asked", async () => {
  const table = new Table({} as Asks, { rows: 0, columns: 0, messages: [] });
  const above = (limit: number) => ({ ">": [{ val: ["crp"] }, limit] });
  await assert.rejects(table.filter(above(Number.NaN)), {
    message: "Each number in the condition of `filter()` must be finite, not NaN.",
  });
  await assert.rejects(table.filter(above(undefined as unknown as number)), {
    message: /^Every part of the condition of `filter\(\)` must have a value/,
  });
  await assert.rejects(table.summarize({ high: above(Number.POSITIVE_INFINITY) }), {
    message: "Each number in the column `high` of `summarize()` must be finite, not Infinity.",
  });
});

const crp: ColumnArray = {
  name: "crp",
  kind: "double",
  length: 3,
  values: new Float64Array([9, 1.5, 0, Number.NaN]).subarray(1),
  valid: new Uint8Array([0b101]),
  unit: "mg/L",
};
const site: ColumnArray = {
  name: "site",
  kind: "character",
  length: 3,
  values: new TextEncoder().encode("éabc"),
  offsets: new Int32Array([0, 2, 2, 5]),
  valid: null,
};

test("arrays that a page gives are read back from their bytes", async () => {
  const { places, bytes } = placed([crp, site]);
  const read = arraysOf(3, places as ArrayPlace[], await bytes.arrayBuffer());
  const [first, second] = read;
  assert(second?.kind === "character");
  assert.deepEqual(first, { ...crp, description: undefined });
  assert.deepEqual(textsOf(second), ["é", "", "abc"]);
  assert.deepEqual(
    (places as ArrayPlace[]).flatMap((p) => [p.values[0] % 8, (p.offsets?.[0] ?? 0) % 8]),
    [0, 0, 0, 0],
  );
});

test("an array of another class than its kind has is refused", () => {
  const given = (of: object) => () => placed([{ ...crp, ...of } as ColumnArray]);
  const messages: [object, string][] = [
    [{ values: [1, 2] }, "`values` of the column `crp` must be a Float64Array, not a value of the class Array."],
    [{ kind: "date" }, "`values` of the column `crp` must be an Int32Array, not a value of the class Float64Array."],
    [
      { kind: "number" },
      '`kind` of the column `crp` must be "logical", "integer", "double", "character", "date", "datetime", "civil_datetime", or "factor", not "number".',
    ],
    [{ length: 1.5 }, "`length` of the column `crp` must be a whole number of cells, not 1.5."],
    [{ length: undefined }, "`length` of the column `crp` must be a whole number of cells, not undefined."],
    [
      { kind: "factor", values: new Int32Array(3), levels: ["a", 1] },
      "`levels` of the column `crp` must be an array of strings.",
    ],
  ];
  for (const [of, message] of messages) assert.throws(given(of), { message });
});

test("`set()` asks for arrays by their keys, in the place of each", async () => {
  let asked: { columns: unknown[] } | undefined;
  let size: number | undefined;
  const asks = {
    make: async (_name, given, table, bytes) => {
      asked = given as typeof asked;
      size = bytes?.size;
      return table;
    },
  } as Partial<Asks> as Asks;
  const table = new Table(asks, { rows: 3, columns: 0, messages: [] });
  await table.set({ n: { n: [] }, dose: crp, m: { val: ["n"] } });
  const names = asked?.columns.map((c) => (Array.isArray(c) ? c[0] : (c as ArrayPlace).name));
  assert.deepEqual(names, ["n", "dose", "m"]);
  assert.equal(size, 25);
  await table.set({ n: { n: [] } });
  assert.equal(size, undefined);
});

test("`writeCells()` refuses a row that is no number and a fact of a column", async () => {
  const table = new Table({} as Asks, { rows: 3, columns: 1, messages: [] });
  const { unit: _, ...cells } = crp;
  for (const row of [-1, 3]) {
    await assert.rejects(table.writeCells([0, row], { crp: cells as ColumnArray }), {
      message: `Each row of \`writeCells()\` must be a whole number from 0 to 2, since the table has 3 rows, not ${row}.`,
    });
  }
  const empty = new Table({} as Asks, { rows: 0, columns: 1, messages: [] });
  await assert.rejects(empty.writeCells([0], { crp: cells as ColumnArray }), {
    message: "The table has no rows, so `writeCells()` cannot write into its row 0.",
  });
  await assert.rejects(table.writeCells([0, 1], { crp: cells as ColumnArray }), {
    message:
      "The cells of the column `crp` must be one, or one for each row of the call, which has 2, not 3.",
  });
  await assert.rejects(table.writeCells([0, 1, 2], { crp }), {
    message: /^The cells of the column `crp` must have no `unit` in `writeCells\(\)`/,
  });
});

test("`types` names columns of the call and kinds without levels", async () => {
  const table = new Table({} as Asks, { rows: 3, columns: 1, messages: [] });
  const n = { val: ["n"] };
  await assert.rejects(table.set({ n }, { types: { m: "double" } }), {
    message: /^`types` must name columns of this call of `set\(\)`, not `m`\./,
  });
  await assert.rejects(table.set({ n }, { types: { n: "factor" as "double" } }), {
    message: /^The type of the column `n` in `types` must be "logical", .*, not "factor"\.$/,
  });
});
