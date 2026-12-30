/** The tables of `Tables` in browsers without a window, as session.test.ts opens them. */

import assert from "node:assert/strict";
import { readdirSync, readFileSync } from "node:fs";
import { resolve } from "node:path";
import { after, before, describe, test } from "node:test";
import { type Browser, type Page, chromium, firefox, webkit } from "playwright-core";
import type * as EditorScript from "../src/editor.ts";
import type * as PanesScript from "../src/panes.ts";
import type { Session } from "../src/session.ts";
import type * as ViewScript from "../src/view.ts";
import { serve } from "../serve.ts";

const BUILT = resolve(import.meta.dirname, "../../target/web");
const BROWSERS = { chromium, firefox, webkit };
const names = (process.env.R8_BROWSERS ?? "chromium").split(",") as (keyof typeof BROWSERS)[];

/** What a cell and a name of a column hold, which would run in a page that read them as HTML. */
const HTML = "<img src=x onerror=parent.postMessage('ran','*')>";

/** A font of the test's own packages, which no machine has installed by the name that the page gives it. */
const FONTS = resolve(import.meta.dirname, "../node_modules/playwright-core/lib/vite/recorder/assets");
const FONT = resolve(FONTS, readdirSync(FONTS).find((name) => name.endsWith(".ttf")) ?? "");

type Tools = {
  session: Session;
  tables: PanesScript.Tables;
  values: PanesScript.Values;
  script: EditorScript.ScriptEditor;
  written: string[];
  busy: boolean[];
  heard: unknown[];
  run(text: string): Promise<void>;
};
declare const r8: Tools;

/** A page without a policy of its own, which holds a pane of tables and a script. */
const PAGE = `<!doctype html><html lang="en"><meta charset="utf-8"><title>Tables</title>
<link rel="icon" href="data:,"><link rel="stylesheet" href="view.css"><link rel="stylesheet" href="panes.css">
<style>
@font-face { font-family: "Trial Mono"; src: url("trial.ttf") format("truetype"); font-weight: 100 900; }
:root { --r8-font: "Trial Mono", monospace; --r8-font-features: "liga", "ss11"; color-scheme: light dark; --r8-background: light-dark(#fff, #16181c); --r8-line: light-dark(#e3e5e8, #2c3036);
  --r8-muted: light-dark(#6b7280, #969ca6); --r8-accent: light-dark(#006bb9, #69aaea); background: var(--r8-background); }
#tables { height: 420px; } #script { height: 120px; }
</style><div id="script"></div><div id="tables"></div>`;

test("the page and the core say the same of a filter or a sort that the user stopped", () => {
  /** The text of the constant `STOPPED` in the source at `path`. */
  const stopped = (path: string) => {
    const source = readFileSync(resolve(import.meta.dirname, path), "utf8");
    const text = /\bSTOPPED(?:: &str)? =\s*"([^"]+)";/.exec(source)?.[1];
    assert.ok(text, `${path} holds no text STOPPED`);
    return text;
  };
  const core = stopped("../../rust/crates/rtemis-r8/src/table/view.rs");
  assert.equal(stopped("../src/tables/element.ts"), core);
});

for (const name of names) {
  describe(`the tables, ${name}`, () => {
    let browser: Browser;
    let page: Page;
    let served: Awaited<ReturnType<typeof serve>>;

    before(async () => {
      served = await serve(BUILT, true);
      browser = await BROWSERS[name].launch();
      page = await browser.newPage({ viewport: { width: 900, height: 600 } });
      page.setDefaultTimeout(15_000);
      const address = `${served.address}tables.html`;
      await page.route(address, async (route) => {
        const headers = { "Cross-Origin-Opener-Policy": "same-origin", "Cross-Origin-Embedder-Policy": "require-corp" };
        await route.fulfill({ contentType: "text/html", headers, body: PAGE });
      });
      await page.route(`${served.address}trial.ttf`, (route) => {
        return route.fulfill({ contentType: "font/ttf", path: FONT });
      });
      // WebKit isolates a page only after one that the server itself gave.
      await page.goto(`${served.address}index.html`);
      await page.goto(address);
      await page.evaluate(async () => {
        const load = (name: string) => import(`/${name}.js`);
        const { Session: Opened } = (await load("session")) as { Session: typeof Session };
        const { Tables, Values } = (await load("panes")) as typeof PanesScript;
        const { ScriptEditor } = (await load("editor")) as typeof EditorScript;
        const session = await Opened.start();
        const tools = { session, written: [], busy: [], heard: [] } as unknown as Tools;
        addEventListener("message", ({ data }) => data === "ran" && tools.heard.push(data));
        tools.tables = new Tables({
          session,
          show: () => {},
          write: (statement) => {
            tools.written.push(statement);
            void tools.script.insertStatement(statement);
          },
          onBusy: (isBusy) => tools.busy.push(isBusy),
        });
        tools.values = new Values({ session, show: (name) => void tools.tables.open({ name }) });
        document.querySelector("#tables")?.append(tools.tables.element);
        tools.script = new ScriptEditor({
          session,
          parent: document.querySelector("#script") as Element,
          text: "labs\nother = 1 # labs\nnone",
          tables: { has: (name) => tools.values.tables.has(name), open: (name) => void tools.tables.open({ name }) },
        });
        tools.run = async (text) => {
          await session.run(text, tools.tables.beginRun());
          await tools.values.update();
        };
        Object.assign(globalThis, { r8: tools });
      });
      const rows = Array.from({ length: 300 }, (_, i) => `p${i},${(i * 7) % 300},${i % 3 ? "a" : "b"}`);
      await page.evaluate((csv) => r8.session.addFile("labs.csv", new Blob([csv])), `id,crp,arm\n${rows.join("\n")}\n`);
      await page.evaluate(() => r8.run('labs = read_table("labs.csv")'));
    });
    after(async () => {
      await browser?.close();
      served?.server.close();
    });

    const frame = (name = "labs") => page.frameLocator(`iframe[title="Table ${name}"]`);
    const cell = (row: number, column: number, name?: string) =>
      frame(name).locator(`[aria-rowindex="${row + 1}"] [aria-colindex="${column}"]`);
    const has = (row: number, column: number, text: string, name?: string) =>
      cell(row, column, name).filter({ hasText: new RegExp(`^${text}$`) }).waitFor();
    const tab = (name: string) => page.getByRole("tab", { name, exact: true });
    const filter = async (text: string, name?: string) => {
      await frame(name).locator("#filter").fill(text);
      await frame(name).locator("#filter").press("Enter");
    };

    test("a table opens by its name, and is sorted and filtered there", async () => {
      await page.evaluate(() => r8.tables.open({ name: "labs" }));
      await has(1, 1, "p0");
      await filter("crp > 290");
      await frame().locator("#count", { hasText: "9 of 300 rows" }).waitFor();
      await frame().locator('.header [aria-colindex="2"]').click();
      await has(1, 2, "291");
      await frame().getByRole("button", { name: "Write into Script" }).click();
      const written = await page.waitForFunction(() => r8.written[0]);
      const statement = "labs |>\n  filter(crp > 290) |>\n  sort(crp)";
      assert.equal(await written.jsonValue(), statement);
      const script = `labs\n${statement}\nother = 1 # labs\nnone`;
      await page.waitForFunction((text) => r8.script.text === text, script);
      await page.evaluate(() => (r8.script.text = "labs\nother = 1 # labs\nnone"));
    });

    test("a condition that r8 refuses says why, and the rows stay", async () => {
      await filter("crpp > 1");
      await frame().locator("#message", { hasText: "crpp" }).waitFor();
      await has(1, 2, "291");
      await filter("crp > 290");
      await frame().locator("#count", { hasText: /^9 of 300 rows$/ }).waitFor();
    });

    test("a table keeps its filter and its order where the page takes it away and places it again", async () => {
      await page.evaluate(() => {
        const { element } = r8.tables;
        element.remove();
        document.querySelector("#tables")?.append(element);
      });
      await has(1, 2, "291");
      assert.equal(await frame().locator("#filter").inputValue(), "crp > 290");
    });

    test("a name with a new table gives it to its tab, which says so and keeps the filter", async () => {
      await page.evaluate(() => r8.run("labs = labs |> filter(crp < 295)"));
      await frame().locator("#note", { hasText: "`labs` has a new table since the tab was opened." }).waitFor();
      await frame().locator("#count", { hasText: "4 of 295 rows" }).waitFor();
      await page.evaluate(() => r8.run("labs = 1"));
      await frame().locator("#note", { hasText: "`labs` holds no table now. This tab still shows the last one that it held." }).waitFor();
      await has(1, 2, "291");
      await page.evaluate(() => r8.run('labs = read_table("labs.csv")'));
      await frame().locator("#count", { hasText: "9 of 300 rows" }).waitFor();
    });

    test(":view and an output open tabs of their own, and a tab closes", async () => {
      await page.locator("#script .cm-content").click();
      await page.evaluate(() => r8.run(":view labs |> filter(crp == 7)"));
      await has(1, 1, "p1", "labs |> filter(crp == 7)");
      // The focus stays where the user writes.
      assert.equal(await page.evaluate(() => document.activeElement?.id), "script");
      assert.equal(await tab("labs").getAttribute("aria-selected"), "false");
      await page.evaluate(async () => {
        const { drawDocument } = (await import(`/${"view"}.js`)) as typeof ViewScript;
        const text = "labs |> filter(crp == 14)";
        const openViewer = (output: number) => void r8.tables.open({ output, text });
        await r8.session.run(text, (given) => {
          const drawn = drawDocument(given, { openViewer, layout: (output, width) => r8.session.layout(output, width) });
          if (drawn) document.body.append(drawn);
        });
      });
      await page.getByRole("button", { name: "Open viewer" }).click();
      await has(1, 1, "p2", "labs |> filter(crp == 14)");
      await page.getByRole("button", { name: "Close labs |> filter(crp == 14)" }).click();
      await page.getByRole("button", { name: "Close labs |> filter(crp == 7)" }).click();
      assert.equal(await tab("labs").getAttribute("aria-selected"), "true");
      assert.equal(await page.locator("iframe").count(), 1);
    });

    test("a name without a table says what to do", async () => {
      await page.evaluate(() => r8.tables.open({ name: "none" }));
      const said = page.locator(".r8-tables > .r8-empty");
      assert.match(await said.innerText(), /^`none` must hold a table\. Run the statement that makes it/);
      await tab("labs").click();
      assert.ok(await said.isHidden());
    });

    test("a cell and a name of a column that hold HTML show it as text", async () => {
      const csv = `"${HTML}",n\n"${HTML}",1\n`;
      await page.evaluate((csv) => r8.session.addFile("html.csv", new Blob([csv])), csv);
      await page.evaluate(() => r8.run('html = read_table("html.csv")'));
      await page.evaluate(() => r8.run(":view html"));
      await cell(1, 1, "html").waitFor();
      assert.equal(await cell(1, 1, "html").textContent(), HTML);
      assert.equal(await frame("html").locator('.header [aria-colindex="1"] .name').textContent(), HTML);
      assert.equal(await frame("html").locator("img").count(), 0);
      assert.deepEqual(await page.evaluate(() => r8.heard), []);
    });

    test("the frame of a table has no origin, reaches no server, and takes messages of its page alone", async () => {
      const element = page.locator('iframe[title="Table html"]');
      assert.equal(await element.getAttribute("sandbox"), "allow-scripts");
      const inner = await (await element.elementHandle())?.contentFrame();
      assert.ok(inner);
      const told = await inner.evaluate(async (address) => {
        const fetched = await fetch(address).then(() => "read", () => "refused");
        const image = await new Promise((done) => {
          const made = new Image();
          [made.onload, made.onerror] = [() => done("read"), () => done("refused")];
          made.src = `${address}r8.png`;
        });
        postMessage({ note: "from the frame itself" }, "*");
        await new Promise((done) => setTimeout(done, 50));
        return { origin: self.origin, fetched, image, note: document.querySelector("#note")?.textContent };
      }, served.address);
      assert.deepEqual(told, { origin: "null", fetched: "refused", image: "refused", note: "" });
    });

    test("a table shows the font of the page, which the machine does not have", async (t) => {
      const isShown = () => document.fonts.size === 1 && document.fonts.check('12px "Trial Mono"', "\uea60");
      const inner = await (await page.locator('iframe[title="Table html"]').elementHandle())?.contentFrame();
      assert.ok(inner);
      await inner.waitForFunction(isShown);
      const [font, features] = await frame("html").locator("#title").evaluate((e) => {
        const { fontFamily, fontFeatureSettings } = getComputedStyle(e);
        return [fontFamily, fontFeatureSettings];
      });
      assert.equal(font, '"Trial Mono", monospace');
      assert.equal(features, '"liga", "ss11"');
      // The width and the picture of a character that the font of the page draws.
      const draw = (family: string) => {
        const canvas = document.createElement("canvas");
        [canvas.width, canvas.height] = [200, 200];
        const drawn = canvas.getContext("2d");
        if (!drawn) throw new Error("no canvas");
        drawn.font = `100px ${family}`;
        drawn.fillText("\uea60", 50, 150);
        const { data } = drawn.getImageData(0, 0, 200, 200);
        const inked = data.filter((value, at) => at % 4 === 3 && value > 0).length;
        return { width: drawn.measureText("\uea60").width, inked, picture: canvas.toDataURL() };
      };
      await page.evaluate(() => document.fonts.load('100px "Trial Mono"', "\uea60"));
      const ofPage = await page.evaluate(draw, font);
      const ofFrame = await inner.evaluate(draw, font);
      const ofMachine = await inner.evaluate(draw, "monospace");
      const said = ({ width, inked }: typeof ofPage) => `width ${width}, ${inked} pixels`;
      const all = `frame: ${said(ofFrame)}; page: ${said(ofPage)}; machine's font: ${said(ofMachine)}`;
      t.diagnostic(`${name}, ${all}`);
      // The character is as wide as the size of the font, which WebKit on Linux rounds to 99.99997.
      assert.ok(Math.abs(ofFrame.width - 100) < 0.01, all);
      assert.ok(ofFrame.picture === ofPage.picture, all);
      assert.ok(ofFrame.picture !== ofMachine.picture, all);
    });

    test("a table takes the scheme of the page", async () => {
      const background = () => frame("html").locator("body").evaluate((e) => getComputedStyle(e).backgroundColor);
      assert.equal(await background(), "rgb(255, 255, 255)");
      await page.emulateMedia({ colorScheme: "dark" });
      await frame("html").locator("body.vscode-dark").waitFor();
      assert.equal(await background(), "rgb(22, 24, 28)");
      await page.emulateMedia({ colorScheme: "light" });
      await page.getByRole("button", { name: "Close html" }).click();
    });

    test("a click with the key opens the name of a table, and no other word", async () => {
      await page.getByRole("button", { name: "Close labs" }).click();
      const line = (at: number) => page.locator("#script .cm-line").nth(at);
      const isMac = await page.evaluate(() => /Mac/.test(navigator.platform));
      const key = isMac ? "Meta" : "Control";
      const link = page.locator("#script .r8-link");
      await line(0).hover({ position: { x: 20, y: 10 } });
      assert.equal(await link.count(), 0);
      await page.keyboard.down(key);
      await link.waitFor();
      assert.equal(await link.innerText(), "labs");
      await page.keyboard.up(key);
      await link.waitFor({ state: "detached" });
      // The name within a comment, and a name without a table.
      const end = await line(1).evaluate((e) => {
        const range = document.createRange();
        range.selectNodeContents(e);
        return range.getBoundingClientRect().width;
      });
      await page.locator("#script .r8-code-comment").waitFor();
      await line(1).click({ modifiers: [key], position: { x: Math.min(end, 135), y: 10 } });
      await line(2).click({ modifiers: [key], position: { x: 20, y: 10 } });
      assert.equal(await page.locator("iframe").count(), 0);
      await line(0).click({ modifiers: [key], position: { x: 20, y: 10 } });
      await has(1, 1, "p0");
    });

    test("a stop ends a long sort, and the session keeps its values", async () => {
      const text = (n: number) => `x${(n * 7919) % 1_000_003}`;
      const csv = `id\n${Array.from({ length: 1_000_000 }, (_, i) => text(i)).join("\n")}\n`;
      await page.evaluate((csv) => r8.session.addFile("long.csv", new Blob([csv])), csv);
      await page.evaluate(() => r8.run('long = read_table("long.csv")'));
      // Without the isolation of its page, a stop would end r8 itself.
      assert.ok(await page.evaluate(() => r8.session.hasInPlaceInterrupt));
      await page.evaluate(async () => {
        // The stop follows the question at once, since these rows can take 30 ms to sort.
        const { session, tables } = r8;
        const open = session.viewer;
        session.viewer = async (of) => {
          const viewer = await open.call(session, of);
          if (!viewer) return viewer;
          const ask: typeof viewer.ask = (method, params) => {
            const answer = viewer.ask<never>(method, params);
            if (method === "r8/arrange") setTimeout(() => session.interrupt());
            return answer;
          };
          return { ...viewer, ask };
        };
        await tables.open({ name: "long" });
        session.viewer = open;
      });
      await has(1, 1, "x0", "long");
      await frame("long").locator('.header [aria-colindex="1"]').click();
      await frame("long").locator("#message", { hasText: "You stopped this filter or sort." }).waitFor();
      await has(1, 1, "x0", "long");
      // A table that is asked for while a statement runs opens after it.
      await page.evaluate(() => {
        void r8.run(`last = long${" |> sort(id, descending = id) |> sort(id)".repeat(100)}`);
        void r8.tables.open({ name: "labs" });
      });
      await page.getByText("`labs` opens here when it ends or you stop it.").waitFor();
      await page.evaluate(() => r8.session.interrupt());
      await page.locator(".r8-tables > .r8-empty").waitFor({ state: "hidden" });
      await has(1, 1, "p0");
      const values = await page.evaluate(async () => (await r8.session.values()).values.map((v) => v.name));
      assert.deepEqual(values.sort(), ["html", "labs", "long"]);
    });
  });
}
