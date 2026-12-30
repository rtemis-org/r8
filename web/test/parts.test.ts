/** The blocks of a script that a page shows beside the text, and the edits of `metadata`. */

import assert from "node:assert/strict";
import { resolve } from "node:path";
import { after, before, beforeEach, describe, test } from "node:test";
import { type Browser, type Page, chromium, firefox, webkit } from "playwright-core";
import type { ScriptDisplay, ScriptEditor, ScriptParts } from "../src/editor.ts";
import type { Session } from "../src/session.ts";
import { serve } from "../serve.ts";

const BUILT = resolve(import.meta.dirname, "../../target/web");
const BROWSERS = { chromium, firefox, webkit };
const names = (process.env.R8_BROWSERS ?? "chromium").split(",") as (keyof typeof BROWSERS)[];

declare const r8: { session: Session; editor: ScriptEditor; parts: ScriptParts | null; copied?: string };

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
        Object.assign(r8, { session, editor: new ScriptEditor({ session, parent, display, onParts }) });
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

    test("a dictated text of two lines leaves the folded blocks as they are", async () => {
      await write(`${FIRST}\n`);
      await press("ControlOrMeta+End");
      await page.keyboard.insertText("\nz = 1");
      assert.equal((await source()).replace(/\n+z = 1$/, ""), FIRST);
      await page.keyboard.type("0");
      assert.match(await source(), /\nz = 10$/);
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

    /** Each badge, with the left edge of its text, the right edge of its line's code, and its line. */
    const badges = () =>
      page.locator(".r8-type").evaluateAll((all) =>
        // The editor can have drawn a line again since the badges were found.
        all.filter((badge) => badge.isConnected).map((badge) => {
          const line = badge.closest(".cm-line") as Element;
          const code = document.createRange();
          code.setStart(line, 0);
          code.setEndBefore(badge);
          const [inner, scroller] = [badge.querySelector(".r8-badge"), badge.closest(".cm-scroller")] as Element[];
          return {
            text: badge.textContent,
            line: line.textContent?.slice(0, -(badge.textContent?.length ?? 0)),
            left: Math.round(inner?.getBoundingClientRect().left ?? 0),
            right: Math.round(inner?.getBoundingClientRect().right ?? 0),
            codeEnd: Math.round(code.getBoundingClientRect().right),
            pane: Math.round(scroller?.getBoundingClientRect().right ?? 0),
          };
        }),
      );
    const run = () =>
      page.evaluate(async () => {
        const { text, onDocument } = await r8.editor.prepareRun("script");
        await r8.session.run(text, onDocument);
      });
    const resize = async (width: number) => {
      await page.evaluate((w) => (r8.editor.view.dom.parentNode as ShadowRoot).host.setAttribute("style", `width:${w}px;height:400px`), width);
      await page.waitForTimeout(200);
    };
    const LONG = `z = [${"1.25, ".repeat(16)}2]`;

    test("the types stand in one column, or at the right edge, and never over the code", async () => {
      await write(`${FIRST}\n${LONG}  # Many.\n`);
      for (const width of [700, 1200, 260]) {
        await resize(width);
        for (const typesAt of ["code", "edge"] as const) {
          await show({ foldsBlocks: true, typesAt });
          await page.waitForTimeout(100);
          const [x, y, z] = await badges();
          assert.ok(x && y && z, `${width} ${typesAt}`);
          assert.deepEqual([x.text, y.text, z.line], ["integer", "integer", `${LONG}  # Many.`]);
          for (const badge of [x, y, z]) assert.ok(badge.left > badge.codeEnd + 8, JSON.stringify(badge));
          if (typesAt === "code") assert.equal(x.left, y.left);
          else assert.equal(x.right, y.right);
          assert.ok(x.right <= x.pane, JSON.stringify(x));
          if (typesAt === "edge") assert.ok(x.pane - x.right < 20, JSON.stringify(x));
        }
      }
      await resize(700);
    });

    test("a key moves no badge, and a new line takes none", async () => {
      const [before] = await badges();
      await press("End", "Space", "+", "Space", "1", "Enter");
      const [x] = await badges();
      assert.deepEqual([x?.line, x?.left], ["x = low + 1", before?.left]);
      await press("End", "ArrowLeft");
      await page.mouse.click((x?.codeEnd ?? 0) + 30, ((await page.locator(".cm-line").first().boundingBox())?.y ?? 0) + 8);
      await page.keyboard.type("0");
      assert.match(await source(), /x = low \+ 10\n/);
    });

    test("a run gives the size or the value, until the statement changes", async () => {
      await write("x = 1.5 * 1.5\ny = 4");
      await run();
      const texts = async () => (await badges()).map((b) => b.text);
      for (let i = 0; i < 50 && (await texts())[0] !== "double  2.25"; i++) await page.waitForTimeout(100);
      assert.deepEqual(await texts(), ["double  2.25", "integer  4"]);
      await press("End", "0");
      for (let i = 0; i < 50 && (await texts())[0] !== "double"; i++) await page.waitForTimeout(100);
      assert.deepEqual(await texts(), ["double", "integer"]);
    });

    test("a block has no type after a run, also where its lines show", async () => {
      await write("kept = 5");
      await run();
      await write(FIRST);
      await show({});
      await run();
      for (let i = 0; i < 50 && (await badges()).at(-1)?.text !== "integer  19"; i++) await page.waitForTimeout(100);
      assert.deepEqual((await badges()).map(({ line, text }) => [line, text]), [
        ["x = low", "integer  18"],
        ["y = x + 1", "integer  19"],
      ]);
    });

    test("a line of `///` is a sentence, and its text at the cursor", async () => {
      await write("x = 1\n  /// Why it is\ny = 2  # /// no\n///\n/// More\n");
      await show({ formatsRationales: true });
      await press();
      const second = page.locator(".cm-line").nth(1);
      const box = await second.boundingBox();
      const shown = async () => (await lines()).map((l) => l.replace(/integer|\n/g, ""));
      assert.deepEqual(await shown(), ["x = 1", "  Why it is", "y = 2  # /// no", "///", "More", ""]);
      await second.click();
      assert.equal((await shown())[1], "  /// Why it is");
      assert.equal((await second.boundingBox())?.height, box?.height);
      await page.keyboard.press("Home");
      await page.keyboard.press("ArrowUp");
      assert.equal((await shown())[1], "  Why it is");
      await second.click();
      await page.evaluate(() => r8.editor.view.contentDOM.blur());
      await page.waitForTimeout(100);
      assert.equal((await shown())[1], "  Why it is");
      await show({});
      assert.equal((await shown())[4], "/// More");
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
