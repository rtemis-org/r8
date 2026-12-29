import assert from "node:assert/strict";
import { test } from "node:test";
import { BORDER, boxesOf, LEAST, Panes } from "../../../web/src/charts/panes.ts";

function panesOf(width: number, height: number): Panes {
  const panes = new Panes();
  panes.size = { width, height };
  return panes;
}

/** The document that each pane shows, by the pane's number. */
const shown = (panes: Panes) => Object.fromEntries(panes.all.map((p) => [p.pane, p.history.current?.document]));
const boxOf = (panes: Panes, pane: number) => boxesOf(panes.layout, panes.size).panes.get(pane);

test("a new chart goes to the active pane, which a split makes the new one", () => {
  const panes = panesOf(400, 800);
  assert.equal(panes.add({ document: "a" }), 0);
  const below = panes.split("below") as number;
  assert.deepEqual([panes.active, panes.history.current], [below, undefined]);
  assert.equal(panes.add({ document: "b" }), below);
  panes.activate(0);
  assert.equal(panes.add({ document: "c" }), 0);
  assert.deepEqual(shown(panes), { 0: "c", [below]: "b" });
  assert.deepEqual([panes.history.place, panes.history.hasPrevious], ["2 of 2", true]);
});

test("a chart passes a locked pane for the unlocked one that was active last", () => {
  const panes = panesOf(900, 900);
  panes.add({ document: "a" });
  const second = panes.split("right") as number;
  panes.add({ document: "b" });
  const third = panes.split("below") as number;
  panes.add({ document: "c" });
  panes.activate(second);
  panes.activate(0);
  panes.lock(true);
  assert.equal(panes.add({ document: "d" }), second);
  assert.deepEqual([panes.active, shown(panes)], [0, { 0: "a", [second]: "d", [third]: "c" }]);
  panes.lock(false);
  assert.equal(panes.add({ document: "e" }), 0);
});

test("where every pane is locked, a chart splits the active one, or is not taken", () => {
  const panes = panesOf(300, 2 * LEAST.height + BORDER);
  panes.lock(true);
  assert.equal(panes.isLocked, false, "an empty pane has no chart to keep");
  panes.add({ document: "a" });
  panes.lock(true);
  const below = panes.add({ document: "b" }) as number;
  assert.deepEqual([panes.active, shown(panes)], [below, { 0: "a", [below]: "b" }]);
  panes.lock(true);
  assert.equal(panes.add({ document: "c" }), undefined);
  assert.deepEqual(shown(panes), { 0: "a", [below]: "b" });
});

test("a statement that runs again draws in the pane that shows its chart, also a locked one", () => {
  const panes = panesOf(400, 800);
  panes.add({ document: "a", statement: "s1" });
  panes.lock(true);
  const below = panes.split("below") as number;
  panes.add({ document: "b", statement: "s2" });
  assert.equal(panes.add({ document: "a2", statement: "s1" }), 0);
  assert.deepEqual([panes.active, shown(panes)], [below, { 0: "a2", [below]: "b" }]);
  panes.add({ document: "c", statement: "s3" });
  assert.equal(panes.add({ document: "b2", statement: "s2" }), below);
  assert.equal(panes.history.place, "3 of 3");
});

test("a chart moves to a new pane with its lock, and the next one appears beside it", () => {
  const panes = panesOf(400, 700);
  assert.equal(panes.send("below"), undefined, "an empty pane has no chart to move");
  for (const document of ["a", "b", "c"]) {
    panes.add({ document });
  }
  panes.history.move(-1);
  panes.lock(true);
  const below = panes.send("below") as number;
  assert.deepEqual([panes.active, shown(panes), panes.history.place], [0, { 0: "a", [below]: "b" }, "1 of 2"]);
  assert.deepEqual(panes.all.map((p) => [p.pane, p.isLocked]), [[0, false], [below, true]]);
  assert.equal(panes.add({ document: "d" }), 0);
  assert.deepEqual([panes.canSplit("below"), panes.send("below")], [true, below + 2]);
  assert.equal(panes.canSplit("below"), false);
  assert.equal(panes.send("below"), undefined, "no room");
  assert.deepEqual(shown(panes), { 0: "c", [below]: "b", [below + 2]: "d" });
});

test("the only chart of a pane leaves it empty and active", () => {
  const panes = panesOf(900, 400);
  panes.add({ document: "a" });
  const right = panes.send("right") as number;
  assert.deepEqual([panes.active, shown(panes), panes.history.hasPrevious], [0, { 0: undefined, [right]: "a" }, false]);
  panes.add({ document: "b" });
  assert.deepEqual(shown(panes), { 0: "b", [right]: "a" });
});

test("a split leaves no pane below the least size", () => {
  const least = { width: 2 * LEAST.width + BORDER, height: 2 * LEAST.height + BORDER };
  const panes = panesOf(least.width, least.height - 1);
  assert.deepEqual([panes.canSplit("right"), panes.canSplit("below")], [true, false]);
  assert.equal(panes.split("below"), undefined);
  panes.split("right");
  assert.deepEqual([panes.canSplit("right"), panes.all.length], [false, 2]);
  assert.equal(new Panes().canSplit("right"), false, "a view without a size");
});

test("a closed pane gives its space to its neighbor, and the last one stays", () => {
  const panes = panesOf(1000, 800);
  panes.add({ document: "a" });
  const right = panes.split("right") as number;
  panes.add({ document: "b" });
  const below = panes.split("below") as number;
  panes.activate(right);
  const before = boxOf(panes, right);
  panes.close();
  assert.deepEqual([panes.active, shown(panes)], [below, { 0: "a", [below]: undefined }]);
  assert.deepEqual(boxOf(panes, below), { ...before, height: 800 });
  panes.close();
  panes.close();
  assert.deepEqual([panes.active, shown(panes), boxOf(panes, 0)?.width], [0, { 0: "a" }, 1000]);
});

test("the boxes fill the view, and a border stops where a pane would be too small", () => {
  const panes = panesOf(1005, 600);
  const right = panes.split("right") as number;
  const last = panes.split("right") as number;
  const [outer] = boxesOf(panes.layout, panes.size).borders;
  assert.deepEqual(outer?.box, { left: 500, top: 0, width: BORDER, height: 600 });
  const widths = () => [0, right, last].map((pane) => boxOf(panes, pane)?.width ?? 0);
  assert.equal(widths().reduce((a, b) => a + b) + 2 * BORDER, 1005);
  panes.move(outer?.split as number, 0.3);
  assert.equal(widths()[0], 300);
  panes.move(outer?.split as number, 0.99);
  assert.deepEqual(widths(), [595, 200, 200]);
  panes.move(outer?.split as number, 0);
  assert.equal(widths()[0], LEAST.width);
  panes.size = { width: 300, height: 600 };
  const layout = panes.layout;
  panes.move(outer?.split as number, 0.9);
  assert.deepEqual(panes.layout, layout, "a view without room keeps its shares");
});

test("the panes share 200 MB of documents, and each keeps the chart that it shows", () => {
  const large = "x".repeat(90_000_000);
  const panes = panesOf(400, 800);
  panes.add({ document: "a" });
  panes.add({ document: large });
  const below = panes.split("below") as number;
  panes.add({ document: large });
  assert.equal(panes.all[0]?.history.place, "2 of 2");
  panes.add({ document: large });
  assert.deepEqual(panes.all.map((p) => p.history.place), ["2 of 2", undefined]);
  panes.activate(0);
  panes.history.move(-1);
  panes.activate(below);
  panes.add({ document: "b".repeat(200_000_001) });
  assert.deepEqual(panes.all.map((p) => [p.history.place, p.history.current?.document.length]), [
    [undefined, 1],
    [undefined, 200_000_001],
  ]);
});

test("a deleted chart gives its place to the one before it, or else to the next", () => {
  const panes = new Panes();
  panes.size = { width: 900, height: 700 };
  const other = panes.split("right") as number;
  panes.activate(0);
  for (const document of ["1", "2", "3"]) {
    panes.add({ document });
  }
  panes.lock(true);
  panes.delete();
  assert.deepEqual([panes.history.current?.document, panes.history.place], ["2", "2 of 2"]);
  panes.history.move(-1);
  panes.delete();
  assert.deepEqual([panes.history.current?.document, panes.isLocked], ["2", true]);
  panes.delete();
  assert.deepEqual([panes.history.current, panes.isLocked], [undefined, false]);
  panes.delete();
  assert.deepEqual([panes.active, panes.all.map(({ pane }) => pane)], [0, [0, other]]);
  // The empty pane takes the next chart.
  assert.equal(panes.add({ document: "4" }), 0);
});
