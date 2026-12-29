import assert from "node:assert/strict";
import { test } from "node:test";
import { History } from "../../../web/src/charts/history.ts";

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

test("the oldest chart leaves above 30 charts, and never the one that is shown", () => {
  const history = new History();
  for (let i = 0; i < 31; i += 1) {
    history.add({ document: String(i) });
  }
  assert.equal(history.place, "30 of 30");
  for (let i = 0; i < 29; i += 1) {
    history.move(-1);
  }
  assert.deepEqual([history.current?.document, history.drop(), history.current?.document], ["1", true, "1"]);
  assert.equal(history.place, "1 of 29");
  history.move(1);
  assert.equal(history.current?.document, "3");
  const single = new History();
  single.add({ document: "a" });
  assert.deepEqual([single.drop(), single.current?.document], [false, "a"]);
});
