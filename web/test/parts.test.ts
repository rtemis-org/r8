/** The blocks of a script that a page shows beside the text, and the edits of `metadata`. */

import assert from "node:assert/strict";
import { resolve } from "node:path";
import { after, before, beforeEach, describe, test } from "node:test";
import { type Browser, type Page, chromium, firefox, webkit } from "playwright-core";
import type { ScriptDisplay, ScriptEditor, ScriptParts } from "../src/editor.ts";
import { serve } from "../serve.ts";

const BUILT = resolve(import.meta.dirname, "../../target/web");
const BROWSERS = { chromium, firefox, webkit };
const names = (process.env.R8_BROWSERS ?? "chromium").split(",") as (keyof typeof BROWSERS)[];

declare const r8: { editor: ScriptEditor; parts: ScriptParts | null; copied?: string };

const METADATA = 'metadata {\n  title: "CRP",  # A name.\n  date_updated: "2026-12-01",\n}\n';
const ARGS = "args {\n  low: integer = 18,\n}\n";
const FIRST = `${METADATA}\n${ARGS}\nx = low\ny = x + 1`;

for (const name of names) {
  describe(`the parts of a script, ${name}`, () => {
    let browser: Browser;
    let page: Page;
    let served: Awaited<ReturnType<typeof serve>>;

    before(async () => {
      served = await serve(BUILT, true);
      browser = await BROWSERS[name].launch();
      page = await browser.newPage();
      page.setDefaultTimeout(20_000);
      await page.goto(served.address);
      await page.evaluate(async () => {
        const load = (name: string) => import(`/${name}.js`);
        const [{ Session }, { ScriptEditor }] = await Promise.all([load("session"), load("editor")]);
        const session = await Session.start({ worker: new URL("worker.js", location.href) });
        const parent = document.createElement("div");
        parent.style.cssText = "width: 700px; height: 400px";
        document.body.replaceChildren(parent);
        const onParts = (parts: ScriptParts) => Object.assign(r8, { parts });
        const display = { foldsBlocks: true };
        Object.assign(globalThis, { r8: { parts: null } });
        Object.assign(r8, { editor: new ScriptEditor({ session, parent, display, onParts }) });
      });
      await read();
    });
    after(async () => {
      await browser?.close();
      served?.server.close();
    });
    beforeEach(() => write(FIRST));

    const lines = () => page.locator(".cm-line").allInnerTexts();
    const source = () => page.evaluate(() => r8.editor.text);
    /** Waits until r8 has read the text, and until it states the `title` where one is given. */
    const read = (title?: string) =>
      page.waitForFunction(
        (title) => r8.parts !== null && (title === undefined || r8.parts.metadata?.fields?.title === title),
        title,
      );
    const show = async (display: ScriptDisplay) => {
      await page.evaluate((display) => {
        Object.assign(r8, { parts: null });
        r8.editor.show(display);
      }, display);
      await read();
    };
    const write = async (text: string) => {
      await show({ foldsBlocks: true });
      await page.evaluate((text) => {
        Object.assign(r8, { parts: null });
        r8.editor.text = text;
      }, text);
      await read();
    };
    const press = async (...keys: string[]) => {
      await page.locator(".cm-line").first().click();
      for (const key of keys) await page.keyboard.press(key);
    };

    test("the blocks fold, the other lines keep their numbers, and the plain text shows all", async () => {
      assert.match((await lines())[0] ?? "", /^x = low/);
      const numbers = await page.locator(".cm-lineNumbers .cm-gutterElement:visible").allInnerTexts();
      assert.deepEqual(numbers, ["10", "11"]);
      await show({});
      assert.equal((await lines()).length, 11);
      assert.equal(await source(), FIRST);
    });

    test("a block with an error shows as text", async () => {
      await write(FIRST.replace('"CRP"', "1"));
      assert.equal((await lines())[0], "metadata {");
      assert.match((await lines())[5] ?? "", /^x = low/);
    });

    test("a cursor stays out of a folded block, and keys beside it change nothing of it", async () => {
      for (const keys of [["Home", "Backspace"], ["ControlOrMeta+Home", "Backspace"], ["ArrowUp", "Alt+ArrowUp"]]) {
        await press(...keys);
        assert.equal(await source(), FIRST, String(keys));
      }
      await press("ControlOrMeta+Home", "z");
      assert.equal(await source(), FIRST.replace("x = low", "zx = low"));
    });

    test("the whole text is selected with its folded blocks, copied, deleted, and brought back", async () => {
      await page.evaluate(() => {
        document.addEventListener("copy", (event) => Object.assign(r8, { copied: event.clipboardData?.getData("text/plain") }));
      });
      for (let i = 0; i < 5; i++) {
        await press("ControlOrMeta+a");
        // The browser gives the selection back to the editor after a moment.
        await page.waitForTimeout(100);
        await page.keyboard.press("ControlOrMeta+c");
        assert.equal(await page.evaluate(() => r8.copied), FIRST);
        await page.keyboard.press("Delete");
        assert.equal(await source(), "");
        await page.keyboard.press("ControlOrMeta+z");
        assert.equal(await source(), FIRST);
      }
    });

    test("an edit of a field changes its entry alone, in one undo", async () => {
      const given = await page.evaluate(() => r8.editor.editMetadata({ title: "A", custom: { n: 2.5 } }));
      assert.equal(given, null);
      const edited = FIRST.replace('"CRP"', '"A"').replace('01",\n', '01",\n  custom: {\n    n: 2.5,\n  },\n');
      assert.equal(await source(), edited);
      await read("A");
      assert.match((await lines())[0] ?? "", /^x = low/);
      await press("ControlOrMeta+z");
      assert.equal(await source(), FIRST);
    });

    test("a wrong value is refused with its reason", async () => {
      const reason = await page.evaluate(() => r8.editor.editMetadata({ date_updated: "soon" }));
      assert.match(reason ?? "", /^`date_updated` must be a date/);
      assert.equal(await source(), FIRST);
    });

    test("a script without the block gets one, which folds at once", async () => {
      await write("x = 1\n");
      await page.evaluate(() => r8.editor.editMetadata({ title: "A" }));
      assert.equal(await source(), 'metadata {\n  title: "A",\n}\n\nx = 1\n');
      await read("A");
      assert.match((await lines())[0] ?? "", /^x = 1/);
    });

    test("a save of a changed statement writes the date, which is no step of undo", async () => {
      const save = (saved: string) =>
        page.evaluate((saved) => r8.editor.writeDateUpdated(saved, "2026-12-29"), saved);
      assert.equal(await save(`${FIRST}  # A comment.`), true);
      assert.equal(await source(), FIRST);
      await press("End", "Space", "+", "Space", "1");
      assert.equal(await save(FIRST), true);
      const changed = FIRST.replace("x = low", "x = low + 1");
      assert.equal(await source(), changed.replace("12-01", "12-29"));
      while ((await source()).includes("low +")) await page.keyboard.press("ControlOrMeta+z");
      assert.match(await source(), /12-29/);
      await write("x = ");
      assert.equal(await save(FIRST), false);
    });
  });
}
