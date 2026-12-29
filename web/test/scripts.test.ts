/** Two scripts of one session, whose server holds the text of the one that connected last. */

import assert from "node:assert/strict";
import { resolve } from "node:path";
import { after, before, describe, test } from "node:test";
import { type Browser, type Page, chromium, firefox, webkit } from "playwright-core";
import type { ScriptEditor } from "../src/editor.ts";
import type { Session } from "../src/session.ts";
import { serve } from "../serve.ts";

const BUILT = resolve(import.meta.dirname, "../../target/web");
const BROWSERS = { chromium, firefox, webkit };
const names = (process.env.R8_BROWSERS ?? "chromium").split(",") as (keyof typeof BROWSERS)[];

type Scripts = { session: Session; first: ScriptEditor; second: ScriptEditor };
declare const r8: Scripts & { open: (text: string) => ScriptEditor };

for (const name of names) {
  describe(`two scripts, ${name}`, () => {
    let browser: Browser;
    let page: Page;
    let served: Awaited<ReturnType<typeof serve>>;
    const errors: string[] = [];

    before(async () => {
      served = await serve(BUILT, true);
      browser = await BROWSERS[name].launch();
      page = await browser.newPage();
      page.on("pageerror", (e) => errors.push(String(e)));
      await page.goto(served.address);
      await page.evaluate(async () => {
        const load = (name: string) => import(`/${name}.js`);
        const [{ Session }, { ScriptEditor }] = await Promise.all([load("session"), load("editor")]);
        const session = await Session.start({ worker: new URL("worker.js", location.href) });
        document.body.replaceChildren();
        const open = (text: string) =>
          new ScriptEditor({ session, text, parent: document.body.appendChild(document.createElement("div")) });
        Object.assign(globalThis, { r8: { session, open } });
      });
    });
    after(async () => {
      await browser?.close();
      served?.server.close();
    });

    /** The function that the server reads at the cursor of a script, which stands at its start. */
    const read = (of: "first" | "second") =>
      page.evaluate(async (of) => (await r8[of].functionHelpPage())?.name, of);

    test("an edit of the script that was left changes no text of the open one", async () => {
      await page.evaluate(async () => {
        r8.first = r8.open("round(1.5)");
        await r8.first.functionHelpPage();
        // An edit goes to the server after half a second.
        r8.first.view.dispatch({ changes: { from: 0, insert: "sum([1, 2])\nfirst_name = 40 + 2\n" } });
        r8.second = r8.open("mean([1, 2])");
        await new Promise((resolve) => setTimeout(resolve, 1500));
      });
      assert.equal(await read("second"), "mean");
      assert.deepEqual(errors, []);
    });

    test("the script that was left has its text at the server again", async () => {
      await page.evaluate(() => r8.first.reconnect());
      assert.equal(await read("first"), "sum");
    });

    test("the end of the script that was left keeps the open one", async () => {
      await page.evaluate(async () => {
        r8.second.reconnect();
        await r8.second.functionHelpPage();
        r8.first.destroy();
      });
      assert.equal(await read("second"), "mean");
      assert.deepEqual(errors, []);
    });
  });
}
