import assert from "node:assert/strict";
import test from "node:test";
import type { Column, Condition, Page } from "../src/table/messages.ts";
import { completionEdit, keysAfter, pairEdit, recolored } from "../src/table/page/edits.ts";
import { cell, headerOf, markOf, ordered, sheetOf, Tiles, Way, widest, Widths } from "../src/table/page/grid.ts";
import { nameAt, nameOf } from "../src/text.ts";

const COLUMN: Column = {
  name: "crp",
  type: "double",
  unit: "mg/L",
  qualifier: null,
  description: null,
  missing: null,
  missing_text: "missing",
  is_number: true,
  role: "type_number",
  decimals: 2,
  cells: ["1.50", null, "2.00"],
  exact: ["1.504", null, null],
};

function page(row_offset: number, column_offset: number, column: Partial<Column> = {}): Page {
  return {
    output_id: 1,
    line: "table, 1,000 rows × 200 columns",
    n_rows: 1000,
    n_columns: 200,
    row_offset,
    column_offset,
    first_row_number: row_offset + 1,
    columns: Array.from({ length: 50 }, () => ({ ...COLUMN, ...column })),
  };
}

test("each row of a table longer than an element can be is reached by a scrollbar and by keys", () => {
  const [rows, height, view] = [500_000_000, 22, 700];
  const way = new Way();
  way.resize(rows * height, view);
  assert.ok(way.isScaled && way.length === 15_000_000);
  way.follow(way.length - view);
  assert.equal(way.offset, rows * height - view);
  // One row up moves the table by a row, and its scrollbar by less than a pixel.
  way.move(-height);
  assert.equal(way.offset, rows * height - view - height);
  way.follow(Math.round(way.bar));
  assert.equal(way.offset, rows * height - view - height);
  way.reveal(0, height);
  assert.deepEqual([way.offset, way.bar], [0, 0]);
  way.reveal(50 * height, 51 * height);
  assert.equal(way.offset, 51 * height - view);
});

test("a table that fits moves nowhere, and a short one with its scrollbar", () => {
  const way = new Way();
  way.resize(300, 700);
  way.follow(40);
  way.move(40);
  assert.deepEqual([way.offset, way.bar], [0, 0]);
  way.resize(2200, 700);
  way.follow(101);
  assert.deepEqual([way.offset, way.bar, way.isScaled], [101, 101, false]);
});

test("the column at a place is the one that holds it", () => {
  const widths = new Widths(4, 10);
  widths.set(1, [30, 20]);
  assert.deepEqual([0, 1, 2, 3].map((i) => widths.start(i)), [0, 10, 40, 60]);
  assert.equal(widths.total, 70);
  assert.deepEqual([0, 9, 10, 39, 40, 69, 900].map((x) => widths.at(x)), [0, 0, 1, 1, 2, 3, 3]);
  assert.equal(new Widths(0, 10).at(5), 0);
});

test("the parts in sight are asked for once, with the decimals of the first one", () => {
  const tiles = new Tiles();
  assert.deepEqual(tiles.next([0, 30], [0, 8]), { rows: [0, 200], columns: [0, 50] });
  tiles.add(page(0, 0));
  assert.equal(tiles.next([0, 30], [0, 8]), undefined);
  // Three more tiles touch the part in sight, each asked for in its turn.
  assert.deepEqual(tiles.next([190, 220], [45, 60]), { rows: [0, 200], columns: [50, 100] });
  tiles.add(page(0, 50, { decimals: "each" }));
  assert.deepEqual(tiles.next([190, 220], [45, 60]), { rows: [200, 400], columns: [0, 50] });
  assert.deepEqual(tiles.decimals([49, 52]), [2, "each", "each"]);
  tiles.add(page(200, 0));
  assert.equal(tiles.at(201, 3)?.at, 1);
  assert.equal(tiles.at(201, 53), undefined);
  // Far from the others, a column takes the decimals of its cells there.
  assert.deepEqual(tiles.next([800, 830], [0, 8]), { rows: [800, 1000], columns: [0, 50] });
  assert.deepEqual(tiles.decimals([0, 1]), [null]);
  assert.equal(tiles.next([5, 5], [0, 0]), undefined);
});

test("the tiles in sight last stay, and the oldest leave", () => {
  const tiles = new Tiles();
  for (let i = 0; i < 30; i++) {
    tiles.add(page(i * 200, 0));
  }
  assert.equal(tiles.at(0, 0), undefined);
  assert.notEqual(tiles.at(29 * 200, 0), undefined);
});

test("a cell is drawn as r8 prints it and copied whole, and a sensitive one is not shown", () => {
  const cells = [0, 1, 2].map((i) => cell(COLUMN, i));
  assert.deepEqual(cells.map((c) => [c.text, c.copy]), [["1.50", "1.504"], ["missing", "missing"], ["2.00", "2.00"]]);
  const { cells: _, exact: __, ...rest } = COLUMN;
  assert.deepEqual(cell({ ...rest, sensitive: true }, 0), { text: "<sensitive>", copy: "", kind: "sensitive" });
  assert.deepEqual(headerOf(COLUMN, 1200), ["crp", "double", "1,200 missing"]);
  assert.equal(headerOf(COLUMN, 0)[2], "");
  assert.equal(widest({ ...COLUMN, cells: ["x".repeat(20)] }), 20);
});

test("each role has the color of VS Code's theme, and one of high contrast only a color that is read", () => {
  const sheet = sheetOf({
    type_string: { light: "color:#A02040", dark: "color:#B94960" },
    strong: { light: "font-weight:bold", dark: "font-weight:bold" },
  });
  assert.ok(sheet.includes(".vscode-light .r8-role-type_string { color:#A02040 }"));
  assert.ok(sheet.includes(".vscode-dark .r8-role-type_string { color:#B94960 }"));
  assert.ok(sheet.includes(".vscode-high-contrast-light .r8-role-type_string { color:#A02040 }"));
  // On black, #B94960 has 4.2 to 1.
  assert.ok(!sheet.includes(".vscode-high-contrast:not(.vscode-high-contrast-light) .r8-role-type_string"));
  assert.ok(sheet.includes(".vscode-high-contrast:not(.vscode-high-contrast-light) .r8-role-strong { font-weight:bold }"));
});

test("the name at the cursor is that of a table, also in backticks", () => {
  const line = "high = `my labs` |> filter(crp > 1)";
  assert.deepEqual([0, 4, 5, 9, 15, 17].map((at) => nameAt(line, at)), ["high", "high", undefined, "my labs", "my labs", undefined]);
  assert.deepEqual(["labs", "`my labs`", "labs |> sort(\"id\")", ""].map(nameOf), ["labs", "my labs", undefined, undefined]);
});

test("a click on a header goes from ascending to descending to none, alone or beside others", () => {
  const up = (name: string) => ({ name, descending: false });
  const down = (name: string) => ({ name, descending: true });
  assert.deepEqual(ordered([], "crp", false), [up("crp")]);
  assert.deepEqual(ordered([up("crp")], "crp", false), [down("crp")]);
  assert.deepEqual(ordered([down("crp")], "crp", false), []);
  assert.deepEqual(ordered([up("site"), up("crp")], "crp", false), [down("crp")]);
  assert.deepEqual(ordered([up("site")], "crp", true), [up("site"), up("crp")]);
  assert.deepEqual(ordered([up("site"), up("crp")], "site", true), [down("site"), up("crp")]);
  assert.deepEqual(ordered([down("site"), up("crp")], "site", true), [up("crp")]);
  assert.equal(markOf([down("site")], "site"), "▼ ");
  assert.equal(markOf([down("site"), up("crp")], "crp"), "▲2 ");
  assert.equal(markOf([down("site")], "crp"), "");
});

test("a page of arranged rows has their numbers in the table, and other rows keep the headers", () => {
  const held = new Tiles();
  assert.ok(held.isEmpty);
  held.add({ ...page(0, 0), n_rows: 2, request: 1, numbers: [40, 3] });
  assert.deepEqual([held.at(0, 0)?.number, held.at(1, 0)?.number], [40, 3]);
  held.clear();
  assert.equal(held.at(0, 0), undefined);
  assert.equal(held.header(0)?.name, "crp");
  assert.ok(!held.isEmpty);
  held.add(page(200, 0));
  assert.equal(held.at(201, 0)?.number, 202);
});

test("a text that changed keeps the colors around the change until r8 answers", () => {
  const parts: Condition["parts"] = [["crp > ", "plain"], ["10", "number"], [" && ", "plain"], ["mean", "function"]];
  assert.deepEqual(recolored(parts, "crp > 1x0 && mean"), [["crp > ", "plain"], ["1", "number"], ["x", "plain"], ["0", "number"], [" && ", "plain"], ["mean", "function"]]);
  assert.deepEqual(recolored(parts, "crp"), [["crp", "plain"]]);
  assert.deepEqual(recolored([], "a"), [["a", "plain"]]);
  assert.deepEqual(recolored([["aa", "string"]], "aaa"), [["aa", "string"], ["a", "plain"]]);
  assert.deepEqual(recolored(parts, ""), []);
});

test("a bracket takes its closing half along, and a function from the list has the cursor between both", () => {
  const of: Condition = { parts: [], completions: [], opens: { "(": ")" }, over: ")", is_pair: true };
  assert.deepEqual(pairEdit(of, 4, "insertText", "("), { from: 4, to: 4, text: "()", cursor: 5 });
  assert.deepEqual(pairEdit(of, 4, "insertText", ")"), { from: 4, to: 4, text: "", cursor: 5 });
  assert.deepEqual(pairEdit(of, 4, "deleteContentBackward", null), { from: 3, to: 5, text: "", cursor: 3 });
  assert.equal(pairEdit(of, 4, "insertText", "a"), undefined);
  assert.deepEqual(keysAfter({ ...of, over: null }, "(", ")"), { opens: of.opens, over: ")", is_pair: true });
  assert.deepEqual(keysAfter(of, ",", ")"), { opens: of.opens, over: ")", is_pair: false });
  assert.deepEqual(["]", "`", "#", null].map((key) => keysAfter(of, key, "")), [undefined, undefined, undefined, undefined]);
  assert.deepEqual([")", "", "a"].map((next) => keysAfter(of, ")", next)?.over), [")", null, undefined]);
  assert.equal(pairEdit({ ...of, is_pair: false }, 4, "deleteContentBackward", null), undefined);
  const mean = { text: "mean(", at: [2, 5] as [number, number], closing: ")", about: "" };
  assert.deepEqual(completionEdit(mean), { from: 2, to: 5, text: "mean()", cursor: 7 });
});

/** The text and the cursor after `typed`, key by key, where r8 answers `first` alone. */
function typedFast(first: Condition, typed: string): string {
  let [text, cursor]: [string, number] = ["", 0];
  let keys: ReturnType<typeof keysAfter> = first;
  for (const key of typed) {
    const own = { from: cursor, to: cursor, text: key, cursor: cursor + 1 };
    const edit = (keys && pairEdit(keys, cursor, "insertText", key)) ?? own;
    text = text.slice(0, edit.from) + edit.text + text.slice(edit.to);
    cursor = edit.cursor;
    keys = keys && keysAfter(keys, key, text.charAt(cursor));
  }
  return `${text.slice(0, cursor)}|${text.slice(cursor)}`;
}

test("keys typed before r8 answers leave no closing half behind", () => {
  const opens = { "(": ")", "[": "]", '"': '"', "`": "`" };
  const first: Condition = { parts: [], completions: [], opens, over: null, is_pair: false };
  for (const text of ['site == "north"', 'starts_with(site, "a (b #1)") && x > 1', "`Sepal.Length` > 7", 'site in ["a", "b"]']) {
    assert.equal(typedFast(first, text), `${text}|`);
  }
});

test("the plots of the headers stay beside the missing cells, and for other rows", () => {
  const tiles = new Tiles();
  const plot: [string, string] = ["▁▂", "▃█"];
  tiles.count(page(0, 0, { missing: 3, plot }));
  tiles.count(page(0, 0));
  tiles.clear();
  assert.deepEqual([tiles.plot(0), tiles.missing(0), tiles.plot(50)], [plot, 3, undefined]);
});
