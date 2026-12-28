import assert from "node:assert/strict";
import test from "node:test";
import { tableOf } from "../src/table/outputs.ts";

test("an output of a notebook tells its table, and one of another kernel tells none", () => {
  assert.deepEqual(tableOf({ outputType: "execute_result", metadata: { r8: { table: "labs" } } }), { table: "labs" });
  assert.deepEqual(tableOf({ metadata: { r8: { view: 3 } } }), { view: 3 });
  assert.equal(tableOf({ outputType: "stream" }), undefined);
  assert.equal(tableOf(undefined), undefined);
});
