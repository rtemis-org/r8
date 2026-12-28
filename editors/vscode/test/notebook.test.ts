import assert from "node:assert/strict";
import test from "node:test";
import { questionOf, tableOf, titleOf } from "../src/table/outputs.ts";

test("an output of a notebook tells its table, and one of another kernel tells none", () => {
  assert.deepEqual(tableOf({ outputType: "execute_result", metadata: { r8: { table: "labs" } } }), { table: "labs" });
  assert.deepEqual(tableOf({ metadata: { r8: { view: 3 } } }), { view: 3 });
  assert.equal(tableOf({ outputType: "stream" }), undefined);
  assert.equal(tableOf(undefined), undefined);
});

test("the session of a notebook is asked in the language of its cells", () => {
  assert.equal(questionOf("r8", "r8/open", { name: "labs" }), ':viewer {"method":"r8/open","params":{"name":"labs"}}');
  const text = `'"\\\n é`;
  const of = questionOf("python", "r8/open", { text });
  const [, given] = /\.question\((".*")\)$/s.exec(of) ?? [];
  assert.deepEqual(JSON.parse(JSON.parse(given ?? "")), { method: "r8/open", params: { text } });
  assert.ok(!of.includes("\n"));
});

test("a tab has the title that a session of Python gives, or what `:view` reads", () => {
  assert.equal(titleOf({ view: 1, text: "labs" }, "labs.view()"), "labs");
  assert.equal(titleOf({ view: 1 }, ":view labs |> head(5)\n"), "labs |> head(5)");
});
