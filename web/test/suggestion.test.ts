/** A script that r8 checks, and a change of it that the user accepts or rejects. */

import assert from "node:assert/strict";
import { resolve } from "node:path";
import { after, before, beforeEach, describe, test } from "node:test";
import { type Browser, type Page, chromium, firefox, webkit } from "playwright-core";
import type { EditOutcome, ScriptEditor } from "../src/editor.ts";
import { serve } from "../serve.ts";

const BUILT = resolve(import.meta.dirname, "../../target/web");
const BROWSERS = { chromium, firefox, webkit };
const names = (process.env.R8_BROWSERS ?? "chromium").split(",") as (keyof typeof BROWSERS)[];

declare const r8: { editor: ScriptEditor; outcomes: EditOutcome[] };

const FIRST = 'labs = read_table("labs.csv")\nhigh = labs |> filter(crp > 10)\nhigh';

for (const name of names) {
  describe(`a suggestion, ${name}`, () => {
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
        const rows = "mark1,mark2,11.5\nmark3,mark4,2.5\n";
        await session.addFile("labs.csv", new Blob([`id,site,crp\n${rows}`]));
        const parent = document.createElement("div");
        document.body.replaceChildren(parent);
        Object.assign(globalThis, { r8: { editor: new ScriptEditor({ session, parent }), outcomes: [] } });
      });
    });
    beforeEach(() =>
      page.evaluate((text) => {
        r8.editor.text = text;
        r8.outcomes = [];
      }, FIRST),
    );
    after(async () => {
      await browser?.close();
      served?.server.close();
    });

    const text = () => page.evaluate(() => r8.editor.text);
    const outcomes = () => page.evaluate(() => r8.outcomes);
    const shown = () => page.getByRole("group", { name: "Suggested change" });
    /** Suggests `insert` for the first `old`, or for the end of the script. */
    const suggest = (insert: string, old?: string) =>
      page.evaluate(
        async ([insert, old]) => {
          const from = old === undefined ? -1 : r8.editor.text.indexOf(old);
          const at = old === undefined ? undefined : { from, to: from + old.length };
          const { outcome } = await r8.editor.proposeEdit({ replaces: at, text: insert, reason: "Why it changes" });
          void outcome.then((given) => r8.outcomes.push(given));
        },
        [insert, old] as const,
      );

    test("a check gives the faults and the types of a text, and no cell", async () => {
      const told = await page.evaluate(() => r8.editor.analyze(`${r8.editor.text} |> mutate({a: 1})`));
      assert.equal(told.statements[0]?.name, "labs");
      assert.deepEqual(told.statements[0]?.columns?.[2], { name: "crp", type: "double" });
      assert.deepEqual([told.diagnostics[0]?.line_number, told.diagnostics[0]?.severity], [3, "error"]);
      assert.match(told.diagnostics[0]?.message ?? "", /high \|> set\(\{a: 1\}\)/);
      assert.ok(!JSON.stringify(told).includes("mark"));
      assert.equal(await text(), FIRST);
    });

    test("a check with hidden values gives marks, which a restore turns into the values", async () => {
      const written = 'k = 4417 # Ada\nk == 4417\nx = "Ada" + 1';
      const told = await page.evaluate((text) => r8.editor.analyzeWithHiddenValues(text), written);
      assert.ok(told.text.startsWith('k = "<hidden 1>" # <hidden 2>'));
      assert.deepEqual(told.hidden_values, ["4417", "# Ada", '"Ada"']);
      assert.ok(!JSON.stringify([told.text, told.diagnostics, told.statements]).includes("Ada"));
      const restored = await page.evaluate(({ text, hidden_values: values }) => r8.editor.restore(text, values), told);
      assert.deepEqual(restored, { text: written });
      const refused = await page.evaluate(() => r8.editor.restore('x = "<hidden 1>"', []));
      assert.ok("refused" in refused && refused.refused.includes("<hidden 1>"));
    });

    test("an edit is outdated at once where the user types before it shows", async () => {
      const outcome = await page.evaluate(async () => {
        const proposed = r8.editor.proposeEdit({ text: "high |> sort(crp)", reason: "Sorts the rows" });
        r8.editor.view.dispatch({ changes: { from: 0, insert: "# A note\n" } });
        return (await proposed).outcome;
      });
      assert.equal(outcome, "outdated");
      assert.equal(await shown().count(), 0);
    });

    test("an accepted suggestion changes the script as one step of undo", async () => {
      await suggest("crp > 20", "crp > 10");
      await shown().getByText("Why it changes").waitFor();
      assert.equal(await shown().locator("pre").innerText(), "crp > 20");
      assert.equal(await page.locator(".r8-replaced").innerText(), "crp > 10");
      assert.equal(await text(), FIRST);
      await shown().getByRole("button", { name: "Accept" }).click();
      assert.equal(await text(), FIRST.replace("10", "20"));
      assert.equal(await shown().count(), 0);
      assert.deepEqual(await outcomes(), ["accepted"]);
      await page.keyboard.press("ControlOrMeta+z");
      assert.equal(await text(), FIRST);
    });

    test("a suggestion without a place goes after the script", async () => {
      await suggest("high |> sort(crp)");
      await shown().getByRole("button", { name: "Accept" }).click();
      assert.equal(await text(), `${FIRST}\nhigh |> sort(crp)`);
    });

    test("a rejected suggestion leaves the script as it is", async () => {
      await suggest("", "\nhigh");
      await shown().getByRole("button", { name: "Reject" }).click();
      assert.equal(await text(), FIRST);
      assert.deepEqual(await outcomes(), ["rejected"]);
    });

    test("an edit elsewhere moves a suggestion, and one in its part ends it", async () => {
      await suggest("crp > 20", "crp > 10");
      await page.evaluate(() => r8.editor.view.dispatch({ changes: { from: 0, insert: "# A note\n" } }));
      await shown().waitFor();
      await suggest("crp > 30", "crp > 10");
      assert.deepEqual(await outcomes(), ["outdated"]);
      await page.evaluate(() => {
        const at = r8.editor.text.indexOf("10");
        r8.editor.view.dispatch({ changes: { from: at, insert: "2" } });
      });
      assert.equal(await shown().count(), 0);
      assert.deepEqual(await outcomes(), ["outdated", "outdated"]);
      assert.equal(await text(), `# A note\n${FIRST.replace("10", "210")}`);
    });
  });
}
