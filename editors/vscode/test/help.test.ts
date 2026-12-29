import assert from "node:assert/strict";
import { test } from "node:test";
import { EMPTY, pageOf, titled } from "../src/help/page.ts";

test("the page of help runs no script and loads nothing", () => {
  const page = pageOf(EMPTY, "sideBar");
  assert.match(page, /default-src 'none'; style-src 'unsafe-inline'"/);
  assert.match(page, /--vscode-sideBar-background/);
  assert.ok(page.includes(EMPTY));
  assert.doesNotMatch(page, /<script/);
});

test("only the whole title of a function leads to its help", () => {
  const functions = [{ name: "filter", about: "keeps the rows where a condition is true" }];
  assert.equal(titled("filter  keeps the rows where a condition is true  ", functions), "filter");
  for (const line of ["filter  12", "r8> filter  keeps the rows where a condition is true", ""]) {
    assert.equal(titled(line, functions), undefined);
  }
});
