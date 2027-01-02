/**
 * The types of src/documents.ts state what r8 sends: the documents of a session, written as
 * literals, pass the check of the types, which refuses a member that a type lacks.
 */

import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { rmSync, writeFileSync } from "node:fs";
import { resolve } from "node:path";
import { test } from "node:test";
import { chromium } from "playwright-core";
import type { OutputDocument } from "../src/documents.ts";
import type { Session } from "../src/session.ts";
import { serve } from "../serve.ts";

const LITERALS = resolve(import.meta.dirname, "given.ts");

const STATEMENTS = [
  'labs = read_table("labs.csv")\nlabs\nlabs |> filter(crp > 1.5 ?? false) # a comment\n2 + 0.5',
  "labs |> filter(crpp > 1)",
  "filter",
  ":distributions on",
  "labs",
  ":values",
  ":log",
];

test("each document of a session has the type that documents.ts states", async () => {
  const { server, address } = await serve(resolve(import.meta.dirname, "../../target/web"), true);
  const browser = await chromium.launch();
  try {
    const page = await browser.newPage();
    await page.goto(address);
    const given = await page.evaluate(async (statements) => {
      const script = "/session.js";
      const { Session: Opened } = (await import(script)) as { Session: typeof Session };
      const session = await Opened.start();
      const given: OutputDocument[] = [];
      await session.addFile("labs.csv", new Blob(["id,crp,n\na,1.23456789,1\nb,,2\nc,12.5,3\n"]));
      for (const text of statements) await session.run(text, (d) => given.push(d));
      const at = { line: 0, character: 12 };
      const part = { offset: 0, count: 5 };
      given.push(await session.page(1, part, part), await session.help("filter"));
      given.push(await session.completions("labs |> filt", at), await session.callHelp("filter(labs, ", at));
      given.push(await session.columns("labs", 0, 5), await session.values());
      given.push(await session.roleStyles());
      return given;
    }, STATEMENTS);
    const kinds = [...new Set(given.map((d) => d.kind))].sort();
    const all = ["binding", "call_help", "columns", "completions", "ended", "error", "help"];
    assert.deepEqual(kinds, [...all, "log", "message", "role_styles", "started", "table", "title", "value", "values"]);
    const literals = given.map((d) => `(${JSON.stringify(d)}) satisfies OutputDocument;\n`);
    writeFileSync(LITERALS, `import type { OutputDocument } from "../src/documents.ts";\n${literals.join("")}`);
    const tsc = resolve(import.meta.dirname, "../node_modules/.bin/tsc");
    const { status, stdout } = spawnSync(tsc, ["--noEmit"], { cwd: resolve(import.meta.dirname, ".."), encoding: "utf8" });
    assert.equal(status, 0, stdout);
  } finally {
    rmSync(LITERALS, { force: true });
    await browser.close();
    server.close();
  }
});

test("selected output has a contrast of 4.5 to 1 in each role, on a light and a dark page", async () => {
  const { server, address } = await serve(resolve(import.meta.dirname, "../../target/web"), true);
  const browser = await chromium.launch();
  try {
    const page = await browser.newPage();
    await page.goto(address);
    await page.addStyleTag({ url: "/view.css" });
    const low = await page.evaluate(async () => {
      const [a, b] = ["/session.js", "/view.js"];
      const { Session: Opened } = (await import(a)) as { Session: typeof Session };
      const { styleRoles } = (await import(b)) as typeof import("../src/view.ts");
      const roles = await (await Opened.start()).roleStyles();
      styleRoles(roles);
      const paint = new OffscreenCanvas(1, 1).getContext("2d", { willReadFrequently: true });
      if (!paint) throw new Error("no canvas");
      // A color with an alpha lies over the page, not over the color painted before it.
      const luminance = (color: string, scheme: string) => {
        for (const layer of [scheme === "dark" ? "#000" : "#fff", color]) {
          paint.fillStyle = layer;
          paint.fillRect(0, 0, 1, 1);
        }
        const [r = 0, g = 0, b = 0] = [...paint.getImageData(0, 0, 1, 1).data].map((byte) => {
          const part = byte / 255;
          return part <= 0.04045 ? part / 12.92 : ((part + 0.055) / 1.055) ** 2.4;
        });
        return 0.2126 * r + 0.7152 * g + 0.0722 * b;
      };
      const root = document.body.appendChild(document.createElement("div"));
      root.className = "r8-document";
      const low: string[] = [];
      for (const scheme of ["light", "dark"])
        for (const role of Object.keys(roles.styles)) {
          root.style.cssText = `color-scheme: ${scheme}; color: ${scheme === "dark" ? "#fff" : "#000"}`;
          const text = root.appendChild(document.createElement("span"));
          text.className = `r8-role-${role}`;
          const { color, backgroundColor } = getComputedStyle(text, "::selection");
          const [x = 0, y = 0] = [color, backgroundColor]
            .map((c) => luminance(c, scheme))
            .sort((a, b) => b - a);
          if ((x + 0.05) / (y + 0.05) < 4.5) low.push(`${role} on ${scheme}`);
        }
      return low;
    });
    assert.deepEqual(low, []);
  } finally {
    await browser.close();
    server.close();
  }
});
