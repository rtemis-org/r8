import assert from "node:assert/strict";
import { test } from "node:test";
import { besideOf, labelOf, Marks } from "../src/marks.ts";
import type { Statement } from "../src/results.ts";

const URI = "file:///a.r8";

/** A script in an editor, beside the terminal that runs it. */
class Trial {
  readonly marks = new Marks<string>();
  text: string;
  input = 0;
  #logIndex = 0;

  constructor(text: string) {
    this.text = text;
  }

  get lines(): string[] {
    return this.text.split("\n");
  }

  /** Runs the lines from `first` to `last`, which hold one statement. */
  run(first: number, last: number, name: string | null, reads: number[] = [], rest: Partial<Statement> = {}): number {
    this.marks.send("t", this.lines.slice(first, last + 1).join("\n"), URI, first);
    return this.type(this.lines.slice(first, last + 1).join("\n"), name, reads, {
      lines: [0, last - first],
      ...rest,
    });
  }

  /** Runs a text that no editor sent. */
  type(text: string, name: string | null, reads: number[] = [], rest: Partial<Statement> = {}): number {
    const log_index = this.#logIndex++;
    const statement: Statement = {
      lines: [0, 0],
      state: "value",
      text: `v${log_index}`,
      messages: [],
      name,
      log_index,
      reads,
      ...rest,
    };
    const input = { number: ++this.input, text, statements: [statement], hasEnded: true };
    this.marks.take("t", input, () => this.lines);
    return log_index;
  }

  /** Replaces the text between two places, each a line and a character. */
  edit(from: [number, number], to: [number, number], text: string): void {
    const at = ([line, character]: [number, number]) =>
      this.lines.slice(0, line).reduce((n, l) => n + l.length + 1, 0) + character;
    this.text = this.text.slice(0, at(from)) + text + this.text.slice(at(to));
    const place = ([line, character]: [number, number]) => ({ line, character });
    this.marks.edit(URI, [{ range: { start: place(from), end: place(to) }, text }], this.lines);
  }

  /** Why the result at the line `line` is out of date. */
  why(line: number): string | undefined {
    return this.marks.shown(URI).find((s) => s.line === line)?.cause;
  }

  /** The line and the words of each result. */
  get shown(): string[] {
    return this.marks.shown(URI).map((s) => `${s.line} ${labelOf(s)}`);
  }
}

test("a result moves with its lines, and an edit in them makes it out of date until it is undone", () => {
  const t = new Trial("a = 1\nb = [\n  2]\nc = 3");
  t.run(1, 2, "b");
  assert.deepEqual(t.shown, ["2 v0"]);
  t.edit([0, 0], [0, 0], "# one\n");
  t.edit([0, 5], [1, 5], "\n");
  assert.deepEqual([t.text, t.shown], ["# one\n\nb = [\n  2]\nc = 3", ["3 v0"]]);
  // Enter at the end of the statement, and at its start.
  t.edit([3, 4], [3, 4], "\n");
  t.edit([2, 0], [2, 0], "\n");
  assert.deepEqual(t.shown, ["4 v0"]);
  t.edit([4, 2], [4, 3], "5");
  assert.deepEqual(t.shown, ["4 out of date: v0"]);
  t.edit([4, 2], [4, 3], "2");
  t.edit([3, 5], [3, 5], "\n  1,");
  assert.deepEqual(t.shown, ["5 out of date: v0"]);
  t.edit([3, 5], [4, 4], "");
  assert.deepEqual(t.shown, ["4 v0"]);
  t.edit([4, 4], [4, 4], " + 1");
  assert.deepEqual(t.shown, ["4 out of date: v0"]);
});

test("deleted lines take their result with them, and a run replaces the results on its lines", () => {
  const t = new Trial("a = 1\nb = 2\nc = 3");
  for (const [i, name] of ["a", "b", "c"].entries()) {
    t.run(i, i, name);
  }
  t.edit([1, 0], [2, 0], "");
  assert.deepEqual(t.shown, ["0 v0", "1 v2"]);
  t.run(1, 1, "c");
  assert.deepEqual(t.shown, ["0 v0", "1 v3"]);
  t.edit([0, 0], [0, 5], "");
  assert.deepEqual(t.shown, ["1 v3"]);
  t.marks.clear();
  assert.deepEqual(t.shown, []);
});

test("a result is out of date where what it read was edited, was bound again, or is out of date", () => {
  const t = new Trial("a = 1\nb = a\nc = b\nd = 4");
  const a = t.run(0, 0, "a");
  const b = t.run(1, 1, "b", [a]);
  t.run(2, 2, "c", [b]);
  t.run(3, 3, "d");
  t.edit([0, 4], [0, 5], "2");
  assert.deepEqual(t.shown, ["0 out of date: v0", "1 out of date: v1", "2 out of date: v2", "3 v3"]);
  assert.equal(t.why(0), "This statement was edited after it ran. Run it again.");
  assert.equal(t.why(1), "It read `a` from line 1, whose result is out of date. Run that line first, and then this statement again.");
  // The edited statement runs, and the ones that read its earlier value wait.
  const again = t.run(0, 0, "a");
  assert.deepEqual(t.shown, ["0 v4", "1 out of date: v1", "2 out of date: v2", "3 v3"]);
  assert.equal(t.why(1), "Line 1 gave `a` again after this statement ran. Run this statement again.");
  const fresh = t.run(1, 1, "b", [again]);
  t.run(2, 2, "c", [fresh]);
  assert.deepEqual(t.shown, ["0 v4", "1 v5", "2 v6", "3 v3"]);
  // A name bound by hand changes the results that read it, which the script does not give.
  const typed = t.type("a = 9", "a");
  assert.deepEqual(t.shown, ["0 v4", "1 v5", "2 v6", "3 v3"]);
  t.run(1, 1, "b", [typed]);
  assert.deepEqual(t.shown, ["0 v4", "1 out of date: v8", "2 out of date: v6", "3 v3"]);
  assert.equal(t.why(1), "It read the `a` that was typed in the terminal. Run line 1, which gives `a`, and then this statement again.");
});

test("a script that binds a name again further down is current after one run", () => {
  const t = new Trial("a = 1\nb = a\na = a + 1\nc = a");
  const first = t.run(0, 0, "a");
  t.run(1, 1, "b", [first]);
  const second = t.run(2, 2, "a", [first]);
  t.run(3, 3, "c", [second]);
  assert.deepEqual(t.shown, ["0 v0", "1 v1", "2 v2", "3 v3"]);
  // The second statement alone reads the value that stands below it.
  t.run(1, 1, "b", [second]);
  assert.deepEqual(t.shown, ["0 v0", "1 out of date: v4", "2 v2", "3 v3"]);
  assert.equal(t.why(1), "It read the `a` of line 3, further down. Run line 1, which gives `a`, and then this statement again.");
  // The third one adds 1 once more, which the whole script does not.
  t.run(2, 2, "a", [second]);
  assert.deepEqual(t.shown, ["0 v0", "1 out of date: v4", "2 out of date: v5", "3 out of date: v3"]);
  assert.equal(t.why(2), "It read `a` as its own earlier run had left it. Run line 1, which gives `a`, and then this statement again.");
});

test("a name that is bound again by hand from its own value is current for what reads it then", () => {
  const t = new Trial("b = a");
  const values = [t.type("a = 1", "a")];
  values.push(t.type("a = a + 1", "a", values.slice(-1)));
  values.push(t.type("a = a + 1", "a", values.slice(-1)));
  t.run(0, 0, "b", values.slice(-1));
  assert.deepEqual(t.shown, ["0 v3"]);
  t.type("a = 7", "a");
  assert.deepEqual(t.shown, ["0 out of date: v3"]);
  assert.equal(t.why(0), "`a` was given another value after this statement ran. Run this statement again.");
});

test("statements show that they run, failed, or were stopped, and those after a failure stay", () => {
  const t = new Trial("a = 1\nb = $\nc = 3");
  t.run(2, 2, "c");
  t.marks.send("t", "a = 1\nb = $", URI, 0);
  const input = { number: ++t.input, text: "a = 1\nb = $\n", statements: [] as Statement[], hasEnded: false };
  t.marks.take("t", input, () => t.lines);
  assert.deepEqual(t.shown, ["1 running", "2 v0"]);
  const base = { messages: [], name: null, reads: [] };
  input.statements.push({ ...base, lines: [0, 0], state: "value", text: "1", messages: ["one"], log_index: 1 });
  t.marks.take("t", input, () => t.lines);
  // A line added above while the input runs moves the statements that follow.
  t.edit([0, 0], [0, 0], "\n");
  input.statements.push({ ...base, lines: [1, 1], state: "failed", text: "No.", messages: ["note", "No. Whole."] });
  input.hasEnded = true;
  t.marks.take("t", input, () => t.lines);
  assert.deepEqual(t.shown, ["1 1, 1 message", "2 failed: No., 1 message", "3 v0"]);
  assert.deepEqual(t.marks.shown(URI)[1]?.messages, ["note"]);
  t.run(3, 3, "c", [], { state: "interrupted", messages: ["Stopped."], log_index: undefined });
  assert.deepEqual(t.shown.at(-1), "3 stopped");
  t.marks.close("t");
  assert.deepEqual(t.shown, []);
});

test("a text typed by hand and a part of a line have no result beside them", () => {
  const t = new Trial("a = 1 + 2");
  t.marks.send("t", "1 + 2", URI);
  t.type("1 + 2", null);
  t.type("a = 1 + 2", "a");
  assert.deepEqual(t.shown, []);
  // A text that r8 never read is dropped once a later one runs.
  t.marks.send("t", "lost", URI, 0);
  t.run(0, 0, "a");
  t.type("lost", null);
  assert.deepEqual(t.shown, ["0 v2"]);
});

test("a session that starts over has no result, and runs the texts that wait", () => {
  const t = new Trial("a = 1\nb = 2");
  t.run(0, 0, "a");
  t.marks.send("t", "b = 2", URI, 1);
  t.marks.reset("t");
  assert.deepEqual(t.shown, []);
  t.type("b = 2", "b", [], { log_index: 0 });
  assert.deepEqual(t.marks.shown(URI).map((s) => [s.line, s.cause]), [[1, undefined]]);
});

test("a text that was left out has no result, also where the same text runs later", () => {
  const t = new Trial("a = 1\nb = 2");
  t.marks.send("t", "b = 2", URI, 1);
  t.marks.drop("t");
  t.type("b = 2", "b");
  assert.deepEqual(t.marks.shown(URI), []);
  t.run(1, 1, "b");
  assert.deepEqual(t.marks.shown(URI).map((s) => s.line), [1]);
});

test("a text that changed while it was closed loses its results", () => {
  const t = new Trial("a = 1\nb = 2");
  t.run(0, 0, "a");
  t.run(1, 1, "b");
  t.marks.open(URI, ["a = 1", "b = 3"]);
  assert.deepEqual(t.shown, ["0 v0"]);
});

test("a type stands beside a line until its result does, and beside one that is out of date", () => {
  const types = [0, 1, 2].map((line) => ({ line, label: "integer" }));
  const result = (line: number, cause?: string) => ({ line, state: "value" as const, text: "integer, 1", messages: [], cause });
  const beside = besideOf(types, [result(1), result(2, "It has changed."), result(4)]);
  const told = beside.map((b) => `${b.line} ${b.type?.label ?? "-"} ${b.result?.text ?? "-"}`).sort();
  assert.deepEqual(told, ["0 integer -", "1 - integer, 1", "2 integer integer, 1", "4 - integer, 1"]);
});

test("a statement that draws is the same one through runs, edits, a reset, and another terminal", () => {
  const t = new Trial("a = 1\na |> draw_bar(x)\nb |> draw_bar(\n  x)");
  /** What tells the statement from `first` to `last`, whose chart comes before its result. */
  const drawer = (first: number, last: number, terminal = "t") => {
    const text = t.lines.slice(first, last + 1).join("\n");
    t.marks.send(terminal, text, URI, first);
    t.marks.take(terminal, { number: ++t.input, text, statements: [], hasEnded: false }, () => t.lines);
    return t.marks.drawer(terminal, [0, last - first], text);
  };
  assert.deepEqual([drawer(1, 1), drawer(2, 3), drawer(1, 1)], ["1", "2", "1"]);
  t.edit([0, 0], [0, 0], "# one\n\n");
  t.edit([3, 13], [3, 14], "y, z");
  assert.deepEqual([drawer(4, 5), drawer(3, 3)], ["2", "1"]);
  t.marks.reset("t");
  assert.deepEqual([drawer(3, 3), drawer(4, 5, "other")], ["1", "2"]);
  t.edit([4, 0], [5, 4], "");
  t.edit([4, 0], [4, 0], "c |> draw_bar(x)");
  assert.equal(drawer(4, 4), "3");
  t.type("a |> draw_bar(x)", null);
  assert.equal(t.marks.drawer("t", [0, 0], "a |> draw_bar(x)"), undefined);
  assert.equal(t.marks.drawer("t", null, "a |> draw_bar(x)"), undefined);
});

test("a statement of a file that `:run` reads is known by its lines and its text", () => {
  const t = new Trial("a |> draw_bar(x)\nb |> draw_bar(x)");
  /** Runs the file, which can differ from the text of the editor. */
  const run = (lines: string[]) =>
    lines.map((text, i) => (text === "" ? "" : t.marks.drawerOfFile(URI, [i, i], text)));
  assert.deepEqual([run(t.lines), run(t.lines)], [["1", "2"], ["1", "2"]]);
  // Each statement one line lower: none takes the chart of the one that stood there.
  assert.deepEqual(run(["", ...t.lines]), ["", "3", "4"]);
  assert.deepEqual(run(["", ...t.lines]), ["", "3", "4"]);
  // The editor follows its own edits, and a statement that it sends is that of the file.
  const other = new Trial("a |> draw_bar(x)\nb |> draw_bar(x)");
  assert.equal(other.marks.drawerOfFile(URI, [1, 1], "b |> draw_bar(x)"), "1");
  other.edit([0, 0], [0, 0], "# one\n");
  assert.equal(other.marks.drawerOfFile(URI, [2, 2], "b |> draw_bar(x)"), "1");
  other.marks.send("t", "b |> draw_bar(x)", URI, 2);
  other.marks.take("t", { number: 1, text: "b |> draw_bar(x)", statements: [], hasEnded: false }, () => other.lines);
  assert.equal(other.marks.drawer("t", [0, 0], "b |> draw_bar(x)"), "1");
  assert.equal(other.marks.drawerOfFile("file:///b.r8", [2, 2], "b |> draw_bar(x)"), "2");
});
