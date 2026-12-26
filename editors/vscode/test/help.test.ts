import assert from "node:assert/strict";
import { test } from "node:test";
import { EMPTY, pageOf } from "../src/help/page.ts";

test("the page of help runs no script and loads nothing", () => {
  const page = pageOf(EMPTY, "sideBar");
  assert.match(page, /default-src 'none'; style-src 'unsafe-inline'"/);
  assert.match(page, /--vscode-sideBar-background/);
  assert.ok(page.includes(EMPTY));
  assert.doesNotMatch(page, /<script/);
});
