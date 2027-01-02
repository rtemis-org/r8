import assert from "node:assert/strict";
import * as path from "node:path";
import { test } from "node:test";
import { cellsAmong, faultOfVersion, insertAt, pathInScript, runnable, sent } from "../src/text.ts";

test("statements are sent as one paste after the key that clears the line", () => {
  assert.equal(runnable("\n# one\r\na = [\n\t1]\n\n"), "# one\na = [\n\t1]");
  assert.equal(sent("a\nb"), "\x1b[57383u\x1b[200~a\nb\x1b[201~\r");
});

test("a command of the prompt, a control character, and an empty text are not sent", () => {
  for (const text of [";rm a", "  :quit", "?filter"]) {
    const checked = runnable(text);
    assert.ok(typeof checked !== "string" && checked.fault?.includes(`\`${text.trim()[0]}\``));
  }
  for (const text of ["\na\x1b[201~\r;rm a", 'b\r\na = "\x00"', "\na\x9b201~"]) {
    const checked = runnable(text);
    assert.ok(typeof checked !== "string" && checked.fault?.startsWith("Line 2 of the text holds"));
  }
  assert.deepEqual(runnable(" \n"), {});
});

test("only an r8 that knows the key takes statements", () => {
  assert.equal(faultOfVersion("/bin/r8", "r8 0.8.0\n"), undefined);
  assert.equal(faultOfVersion("/bin/r8", "r8 1.0.0\n"), undefined);
  assert.match(faultOfVersion("/bin/r8", "r8 0.7.2\n") ?? "", /0\.8\.0 or later, not 0\.7\.2\./);
  for (const told of ["R8 8.2.33 (build 1)", ""]) {
    assert.match(faultOfVersion("/bin/r8", told) ?? "", /another program than r8/);
  }
});

test("a cell begins at its mark, and a section and the first statements are none", () => {
  const lines = ["a = 1", "# %%", "  # %% Read", "# Filter ----", "# %%x", "#%% Read", "# %% Filter ----"];
  assert.deepEqual(cellsAmong(lines), [1, 2, 6]);
  assert.deepEqual(cellsAmong([]), []);
});

test("a file has the path that a script in the folder writes", () => {
  const { posix, win32 } = path;
  assert.equal(pathInScript("/a/data/labs.csv", "/a", posix), "data/labs.csv");
  assert.equal(pathInScript("/a/..labs.csv", "/a", posix), "..labs.csv");
  assert.equal(pathInScript("/a/~/labs.csv", "/a", posix), "./~/labs.csv");
  assert.equal(pathInScript("/b/labs.csv", "/a", posix), "/b/labs.csv");
  assert.equal(pathInScript("/b/labs.csv", undefined, posix), "/b/labs.csv");
  assert.equal(pathInScript("C:\\a\\data\\labs.csv", "c:\\a", win32), "data/labs.csv");
  assert.equal(pathInScript("D:\\labs.csv", "C:\\a", win32), "D:/labs.csv");
});

test("a pipe has one space before it, and a section has the cursor before its line", () => {
  assert.equal(insertAt("Pipe", "labs"), " |> $0");
  assert.equal(insertAt("Pipe", "labs "), "|> $0");
  assert.equal(insertAt("MissingOperator", "crp"), " ?? $0");
  assert.equal(insertAt("MissingOperator", "crp ", "r"), "%??% $0");
  assert.equal(insertAt("Section", ""), "# $0 ----");
  assert.equal(insertAt("Cell", ""), "# %% $0");
});
