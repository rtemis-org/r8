import assert from "node:assert/strict";
import { test } from "node:test";
import { History } from "../src/chart/history.ts";

test("a new chart is shown, and the ones before it stay behind it", () => {
  const history = new History();
  assert.deepEqual([history.current, history.place], [undefined, undefined]);
  for (const document of ["a", "b", "c"]) {
    history.add({ document });
  }
  history.move(1);
  assert.equal(history.current?.document, "c");
  history.move(-1);
  history.move(-1);
  history.move(-1);
  assert.equal(history.current?.document, "a");
  assert.deepEqual([history.hasPrevious, history.hasNext, history.place], [false, true, "1 of 3"]);
  history.add({ document: "d" });
  assert.deepEqual([history.current?.document, history.place], ["d", "4 of 4"]);
});

test("the oldest charts leave above 30 charts or 200 MB, and the newest stays", () => {
  const history = new History();
  for (let i = 0; i < 31; i += 1) {
    history.add({ document: String(i) });
  }
  assert.equal(history.place, "30 of 30");
  const large = "x".repeat(150_000_000);
  history.add({ document: large });
  assert.equal(history.place, "30 of 30");
  history.add({ document: large });
  assert.deepEqual([history.place, history.hasPrevious], [undefined, false]);
  assert.equal(history.current?.document.length, large.length);
});
