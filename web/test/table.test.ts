/** The arrays of a table over the bytes that r8 gives, without a browser. */

import assert from "node:assert/strict";
import { test } from "node:test";
import { type Asks, Table, arraysOf, textsOf } from "../src/table.ts";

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
