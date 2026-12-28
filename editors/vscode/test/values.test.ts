import assert from "node:assert/strict";
import { test } from "node:test";
import { type Column, columnRows, rowOf } from "../src/values/rows.ts";

/** An r8 whose table `wide` has `count` columns. */
const wide = (count: number, asked: number[] = []) => async (name: string, from: number) => {
  asked.push(from);
  const at = (i: number): Column => ({ name: `c${from + i}`, type: "double", unit: null });
  const length = Math.max(0, Math.min(500, count - from));
  return name === "wide" ? { n_columns: count, columns: Array.from({ length }, (_, i) => at(i)) } : undefined;
};

test("a table alone opens", () => {
  const table = rowOf({ name: "labs", line: "table, 8 rows × 5 columns", n_columns: 5 });
  assert.deepEqual([table.label, table.description, table.opens], ["labs", "table, 8 rows × 5 columns", "labs"]);
  assert.equal(rowOf({ name: "cutoff", line: "integer, 10", n_columns: null }).opens, undefined);
  assert.equal(table.isValue, true);
  assert.equal(rowOf({ name: "none", line: "table, 0 rows × 0 columns", n_columns: 0 }).opens, "none");
});

test("a wide table shows its columns in steps", async () => {
  const last = async (count: number, limit: number, asked?: number[]) => {
    const rows = await columnRows("wide", limit, wide(count, asked));
    return [rows.length, rows.at(-1)?.label, rows.at(-1)?.more];
  };
  assert.deepEqual(await last(500_000, 500), [501, "Show 500 more of 499,500", "wide"]);
  const asked: number[] = [];
  assert.deepEqual(await last(1201, 1000, asked), [1001, "Show 201 more", "wide"]);
  assert.deepEqual(asked, [0, 500]);
  assert.deepEqual(await last(1201, 1500), [1201, "c1200", undefined]);
  assert.deepEqual(await last(500, 500), [500, "c499", undefined]);
  assert.deepEqual(await last(0, 500), [0, undefined, undefined]);
  // A name that holds no table any more, or an r8 that has ended.
  assert.deepEqual(await columnRows("gone", 500, wide(3)), []);
});

test("the pointer's text of a column gives its unit and its description", async () => {
  const columns = [
    { name: "dose", type: "double", unit: "mg", description: "Per day" },
    { name: "arm", type: "factor (2 levels)", unit: null, description: null },
  ];
  const rows = await columnRows("doses", 500, async () => ({ n_columns: 2, columns }));
  assert.deepEqual(rows.map((r) => r.tooltip), ["dose: double\nUnit: mg\nPer day", "arm: factor (2 levels)"]);
  assert.equal(new Set(rows.map((r) => r.id)).size, 2);
});
