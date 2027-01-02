/** The page of the IDE in browsers without a window, as session.test.ts opens them. */

import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { after, before, describe, test } from "node:test";
import { type Browser, type Locator, type Page, chromium, firefox, webkit } from "playwright-core";
import { serve } from "../serve.ts";

const BUILT = resolve(import.meta.dirname, "../../target/web");
const BROWSERS = { chromium, firefox, webkit };
const names = (process.env.R8_BROWSERS ?? "chromium").split(",") as (keyof typeof BROWSERS)[];

for (const name of names) {
  describe(`the IDE, ${name}`, () => {
    let browser: Browser;
    let page: Page;
    let served: Awaited<ReturnType<typeof serve>>;
    const asked: string[] = [];
    const errors: string[] = [];

    before(async () => {
      served = await serve(BUILT, true);
      browser = await BROWSERS[name].launch();
      page = await browser.newPage({ viewport: { width: 1280, height: 800 } });
      page.setDefaultTimeout(30_000);
      page.on("request", (r) => asked.push(r.url()));
      page.on("pageerror", (e) => errors.push(String(e)));
      page.on("console", (m) => m.type() === "error" && errors.push(m.text()));
      await page.goto(`${served.address}ide.html`);
      await ready();
    });
    after(async () => {
      await browser?.close();
      served?.server.close();
    });

    const ready = () => page.locator("#state", { hasText: /^Ready$/ }).waitFor();
    const script = (of = {}) => page.locator("#script .cm-content", of);
    const tool = (name: string) => page.locator("#side").getByRole("button", { name, exact: true });
    const prompt = () => page.locator("#prompt .cm-content");
    const shown = async (of: Locator) => (await of.innerText()).replaceAll("\u00a0", " ");
    /** The script without the types that stand beside its lines. */
    const source = () =>
      script().evaluate((e) => {
        const lines = [...e.querySelectorAll(".cm-line")].map((line) => line.cloneNode(true) as Element);
        for (const line of lines) for (const type of line.querySelectorAll(".r8-type")) type.remove();
        return lines.map((line) => line.textContent).join("\n");
      });
    /** Writes `text` in place of the script. */
    const write = async (text: string) => {
      await script().click();
      await page.keyboard.press("ControlOrMeta+a");
      await page.keyboard.press("Delete");
      if (text !== "") await page.keyboard.insertText(text);
    };

    /** Writes `text` in place of the prompt's, by the keys: `fill()` changes no text of the editor in WebKit. */
    const ask = async (text: string) => {
      await prompt().click();
      await page.keyboard.press("ControlOrMeta+a");
      await page.keyboard.insertText(text);
    };

    test("the console opens with r8's logo beside its versions, and a narrow one with the text", async () => {
      const [logo, text] = [page.locator("#results .r8-logo"), page.locator("#results .r8-banner .r8-lines")];
      const [first, second] = [await logo.boundingBox(), await text.boundingBox()];
      assert.ok(first && second && second.x > first.x + first.width, JSON.stringify([first, second]));
      assert.equal((await logo.innerText()).trimEnd().split("\n").length, 7);
      assert.match(await text.innerText(), /^r8 [\d.]+  the r8 shell/);
      await page.setViewportSize({ width: 390, height: 780 });
      await logo.waitFor({ state: "hidden" });
      assert.ok(await text.isVisible());
      await page.setViewportSize({ width: 1280, height: 800 });
      await logo.waitFor();
    });

    test("the script has the colors and the types of the language server", async () => {
      await page.locator(".r8-code-comment").first().waitFor();
      assert.ok((await page.locator(".r8-code-function").count()) > 3);
      const type = page.locator(".r8-type").first();
      await type.waitFor();
      assert.match((await type.textContent()) ?? "", /^table {2}\? × 5$/);
    });

    test("the example runs, with a table, a summary, and a chart", async () => {
      await page.locator("#run").click();
      await page.locator("#charts .r8-chart canvas").waitFor();
      await ready();
      assert.equal(await page.locator("#results .r8-box").count(), 2);
      const sources = await page.locator("#results .r8-source").allTextContents();
      assert.ok(sources.some((s) => s.startsWith("labs |>\n  draw_scatter(")), sources.join("\n---\n"));
      assert.equal(await page.locator("#results .r8-waiting, #results canvas").count(), 0);
      assert.equal(await page.locator("#charts .r8-box").count(), 0);
      await page.locator("#tab-values").click();
      const table = page.locator("#values button").first();
      assert.match((await table.textContent()) ?? "", /^labs: table, 400 rows × 5 columns/);
      await page.locator("#values summary").first().click();
      await page.locator("#values dt", { hasText: "crp" }).waitFor();
      await table.click();
      await page.locator("#results .r8-source", { hasText: /^labs$/ }).nth(1).waitFor();
      await ready();
      // The line of a chart shows it beside the console.
      await page.locator("#results .r8-show").click();
      await page.locator("#charts canvas").first().waitFor();
      assert.ok(!(await page.locator("#values").isVisible()));
      assert.equal(await page.locator("#results .r8-box").count(), 3);
    });

    test("a fault is marked as it is typed, and its fix corrects it", async () => {
      await write('labs = read_table("labs.csv")\nlabs |> filter(crpp > 5)');
      const fault = page.locator(".cm-lintRange-error");
      await fault.waitFor();
      assert.equal(await fault.textContent(), "crpp");
      await fault.hover();
      await page.locator(".cm-diagnosticAction").click();
      await fault.waitFor({ state: "detached" });
      const text = await shown(script());
      assert.match(text, /filter\(crp > 5\)/);
    });

    test("a name is completed, and the keys run the statement and open its help", async () => {
      await write('labs = read_table("labs.csv")\nlabs |> ');
      await page.keyboard.type("fil", { delay: 30 });
      const chosen = page.locator('.cm-tooltip-autocomplete [aria-selected="true"]');
      await chosen.filter({ hasText: "filter" }).waitFor();
      // The editor takes no key for a list in its first 75 ms, and tells of no end of that time.
      await page.waitForTimeout(150);
      await page.keyboard.press("Enter");
      await page.locator("#script .cm-line", { hasText: "labs |> filter()" }).waitFor();
      await page.keyboard.type("id == \"p007\"");
      await page.locator("#clear").click();
      // The colors arrive while the editor is without the focus, and the cursor stays in the call.
      await page.locator("#script .r8-code-string", { hasText: '"p007"' }).waitFor();
      await script().focus();
      await page.keyboard.press("F1");
      await page.locator("#help h1", { hasText: "filter" }).waitFor();
      await page.locator("#help a", { hasText: "Index" }).click();
      await page.locator("#help h1", { hasText: "Index" }).waitFor();
      await script().focus();
      await page.keyboard.press("ControlOrMeta+Enter");
      await page.locator("#results .r8-box").first().waitFor();
      await ready();
      assert.match((await page.locator("#results .r8-box").textContent()) ?? "", /^<raven table> 1 row ×[^]*│ p007 /);
    });

    test("keys write a section, a cell, and a pipe, and AltGr writes its own character", async () => {
      const keys = process.platform === "darwin" ? "Alt+Meta" : "Alt+Control";
      await write("");
      await page.keyboard.press(`${keys}+Digit2`);
      await page.keyboard.type("Data");
      await page.keyboard.press("End");
      await page.keyboard.press("Enter");
      await page.keyboard.press(`${keys}+Digit3`);
      await page.keyboard.type("Read");
      await page.keyboard.press("Enter");
      await page.keyboard.type("labs");
      await page.keyboard.press(`${keys}+KeyM`);
      await page.keyboard.type("n_rows");
      assert.equal(await source(), "# Data ----\n# %% Read\nlabs |> n_rows");
      const isLeft = await script().evaluate((editor) => {
        const held = { altKey: true, ctrlKey: true, metaKey: true, modifierAltGraph: true };
        const init = { key: "³", code: "Digit3", keyCode: 51, bubbles: true, cancelable: true, ...held };
        return editor.dispatchEvent(new KeyboardEvent("keydown", init));
      });
      assert.ok(isLeft);
      await prompt().click();
      await page.keyboard.type("labs ");
      await page.keyboard.press(`${keys}+KeyM`);
      assert.equal(await shown(prompt()), "labs |> ");
      await page.keyboard.press("ControlOrMeta+a");
      await page.keyboard.press("Delete");
    });

    test("Enter and a closing bracket indent a line as the layout does, in the script and at the prompt", async () => {
      const line = (of: Locator, text: string) =>
        of.locator(".cm-line").filter({ hasText: new RegExp(`^${text}$`) }).last().waitFor();
      await write("labs |>");
      await page.keyboard.press("Enter");
      await line(script(), "  ");
      await page.keyboard.type("filter(");
      await page.keyboard.press("Enter");
      await line(script(), "    ");
      await page.keyboard.type("crp > 5,");
      await page.keyboard.press("ArrowDown");
      await page.keyboard.press("End");
      assert.equal(await source(), "labs |>\n  filter(\n    crp > 5,\n  )");
      await page.keyboard.press("Enter");
      await line(script(), "");
      await page.keyboard.press("ControlOrMeta+z");
      assert.equal(await source(), "labs |>\n  filter(\n    crp > 5,\n  )");
      await write("f(\n  a\n  ");
      await page.keyboard.type(")");
      await line(script(), "\\)");
      await prompt().click();
      await page.keyboard.type("labs |>");
      await page.keyboard.press("Enter");
      await line(prompt(), "  ");
      await page.keyboard.press("ControlOrMeta+a");
      await page.keyboard.press("Delete");
    });

    test("the cursor stands beside the text that it follows, with a type after it and without", async () => {
      /** The pixels between the cursor and the right edge of the character before it. */
      const gap = () =>
        script().evaluate((content) => {
          const line = [...content.querySelectorAll(".cm-line")].at(-1) as Element;
          const cursor = content.parentElement?.querySelector(".cm-cursor-primary");
          const all = document.createTreeWalker(line, NodeFilter.SHOW_TEXT);
          const range = document.createRange();
          let edges: number[] = [];
          for (let node = all.nextNode(); node; node = all.nextNode()) {
            if (node.parentElement?.closest(".r8-type")) continue;
            for (let i = 0; i < (node.nodeValue ?? "").length; i++) {
              range.setStart(node, i);
              range.setEnd(node, i + 1);
              edges = [...edges, range.getBoundingClientRect().right];
            }
          }
          const { left } = cursor?.getBoundingClientRect() ?? { left: Number.NaN };
          return Math.min(...edges.map((edge) => Math.abs(edge - left)));
        });
      const isBeside = async (where: string) => {
        // The editor draws the cursor in a later frame.
        await page.waitForTimeout(100);
        const pixels = await gap();
        assert.ok(pixels < 2, `${where}: ${pixels}`);
      };
      await write("a = f(1)");
      await isBeside("at the end, without a type");
      await write("a = sqrt(1)");
      await page.locator("#script .r8-type").waitFor();
      await isBeside("at the end, before the type");
      await page.keyboard.press("ArrowLeft");
      await isBeside("before the bracket");
      await page.keyboard.press("ArrowRight");
      await isBeside("after the bracket, before the type");
    });

    test("a key makes a line a comment, and a cursor at the start of a long line shows the numbers", async () => {
      await write(`one = "${"long ".repeat(60)}"\ntwo = 2`);
      await page.keyboard.press("ControlOrMeta+/");
      assert.match(await source(), /\n# two = 2$/);
      await page.keyboard.press("ArrowUp");
      await page.keyboard.press("End");
      const isScrolled = (to: boolean) =>
        page.waitForFunction((to) => {
          const editor = document.querySelector("#script")?.shadowRoot?.querySelector(".cm-scroller");
          return editor && editor.scrollLeft > 0 === to;
        }, to);
      await isScrolled(true);
      await page.keyboard.press("Home");
      await isScrolled(false);
    });

    test("a second run joins the charts of its pane, and a table's rows stand beside its line", async () => {
      await write('labs = read_table("labs.csv")\nlabs |> filter(crp > 1000 ?? false)\nlabs |> draw_scatter(x = age, y = crp)');
      await page.locator("#clear").click();
      await page.locator("#tab-charts").click();
      await page.locator("#charts .r8-empty").waitFor();
      for (const place of ["", "2 of 2"]) {
        await page.locator("#run").click();
        await ready();
        await page.locator("#charts canvas").first().waitFor();
        assert.equal(await page.locator("#charts .r8-place").textContent(), place);
      }
      // The first line of the console leads to the first chart, from another pane too.
      await page.locator("#tab-values").click();
      assert.ok(!(await tool("Previous Chart").isVisible()));
      await page.locator("#results .r8-show").first().click();
      assert.equal(await page.locator("#charts .r8-place").textContent(), "1 of 2");
      assert.ok(await tool("Previous Chart").isDisabled());
      await tool("Next Chart").click();
      assert.equal(await page.locator("#charts .r8-place").textContent(), "2 of 2");
      // A deleted chart comes back by its line.
      for (const _ of [1, 2]) await tool("Delete Chart").click();
      await page.locator("#charts .r8-empty").waitFor();
      assert.ok(await tool("Save Chart").isDisabled());
      await page.locator("#results .r8-show").first().click();
      await page.locator("#charts canvas").first().waitFor();
      const type = page.locator("#script .r8-type");
      await type.filter({ hasText: /^table {2}[\d,]+ × 5$/ }).first().waitFor();
      await type.filter({ hasText: "table  0 × 5" }).waitFor();
      // A change before a statement makes its rows unknown.
      await page.keyboard.press("ControlOrMeta+Home");
      await script().click({ position: { x: 5, y: 5 } });
      await page.keyboard.press("ControlOrMeta+Home");
      await page.keyboard.insertText("# Read\n");
      await type.filter({ hasText: "?" }).first().waitFor();
    });

    test("a key opens the search in the script", async () => {
      await write("one = 1\ntwo = 2\none + two");
      await page.keyboard.press("ControlOrMeta+f");
      await page.keyboard.type("two");
      await page.locator("#script .cm-searchMatch").nth(1).waitFor();
      await page.keyboard.press("Escape");
      await page.locator("#script .cm-search").waitFor({ state: "detached" });
    });

    test("a statement that ends the script leaves the cursor in a new line after it", async () => {
      await write("one = 1");
      await page.keyboard.press("ControlOrMeta+Enter");
      await page.locator("#results .r8-lines", { hasText: "one" }).first().waitFor();
      await ready();
      await page.keyboard.type("two = 2");
      assert.equal(await source(), "one = 1\ntwo = 2");
    });

    test("a function at the pointer shows its usage in colors, and its name opens its help", async () => {
      await write('labs = read_table("labs.csv")\nlabs |> summarize({n: n()}, by = site)');
      const tip = page.locator("#script .r8-tip");
      await page.locator("#script .r8-code-function", { hasText: "summarize" }).hover();
      await tip.locator("pre .r8-code-function", { hasText: "summarize" }).waitFor();
      await tip.getByText("computes one row for each group of rows").waitFor();
      assert.equal(await tip.locator("ul").count(), 0);
      const { width = 0, height = 0 } = (await page.locator("#script .cm-tooltip-hover").boundingBox()) ?? {};
      assert.ok(width > 100 && width < 560 && height > 40 && height < 240, `${width} by ${height}`);
      await tip.getByRole("button", { name: "Show the help of summarize" }).click();
      await page.locator("#help h1", { hasText: "summarize" }).waitFor();
    });

    test("Tab in the script completes a name, and indents where none stands before the cursor", async () => {
      const kept = await source();
      const list = page.locator("#script .cm-tooltip-autocomplete");
      const line = async (text: string) => {
        for (let i = 0; i < 100 && (await source()).split("\n").at(-1) !== text; i++) await page.waitForTimeout(50);
        assert.equal((await source()).split("\n").at(-1), text);
      };
      const READ = 'labs = read_table("labs.csv")\n';
      // The list shows, and has taken no key yet.
      await write(`${READ}labs |> `);
      await page.keyboard.type("fil", { delay: 30 });
      await list.waitFor();
      await page.keyboard.press("Tab");
      await line("labs |> filter()");
      // The list is closed, after a part of a name and after a bracket.
      for (const [text, done] of [["labs |> fil", "labs |> filter()"], ["labs |> filter(", null]] as const) {
        await write(READ + text);
        await page.keyboard.press("Escape");
        await list.waitFor({ state: "detached" });
        await page.keyboard.press("Tab");
        await list.waitFor();
        await page.waitForTimeout(150);
        if (done) await page.keyboard.press("Tab");
        else await page.keyboard.press("Escape");
        await line(done ?? text);
      }
      // The start of a line, a space, and a selection.
      await write("a = 1");
      await page.keyboard.press("Home");
      await page.keyboard.press("Tab");
      await line("  a = 1");
      await page.keyboard.press("Shift+Tab");
      await line("a = 1");
      await write("a = ");
      await page.keyboard.press("Tab");
      await line("  a = ");
      await write("a = b");
      await page.keyboard.press("Shift+Home");
      await page.keyboard.press("Tab");
      await line("  a = b");
      assert.equal(await list.count(), 0);
      await write(kept);
    });

    test("Tab at the prompt takes the completion of a list that just opened", async () => {
      await prompt().click();
      await page.keyboard.type("fil", { delay: 30 });
      await page.locator("#prompt .cm-tooltip-autocomplete").waitFor();
      await page.keyboard.press("Tab");
      await page.locator("#prompt .cm-line", { hasText: /^filter\(\)$/ }).waitFor({ timeout: 5000 });
      await page.keyboard.press("ControlOrMeta+a");
      await page.keyboard.press("Delete");
    });

    test("the list of functions is narrowed by words, and leads to a page and back", async () => {
      const help = page.locator("#help");
      const names = async () => (await help.locator("p:visible a").allInnerTexts()).join(" ");
      const field = help.getByLabel("Search the index");
      await page.locator("#tab-help").click();
      if ((await field.count()) === 0) await help.locator("a", { hasText: "Index" }).click();
      await field.waitFor();
      const all = await names();
      // The head of a list, which has no group, begins where the text under it does.
      const left = (of: Locator) => of.evaluate((e) => e.getBoundingClientRect().left);
      const first = help.locator("header > :visible").first();
      assert.equal(await left(first), await left(help.locator("h1")));

      await field.fill("Rows CONDITION");
      assert.equal(await names(), "filter count");
      assert.equal(await help.locator("h2:visible").count(), 2);
      await field.fill("zzz");
      assert.equal(await names(), "");
      await help.getByText("No function matches \u201czzz\u201d.").waitFor();
      await field.fill("rows condition");
      await field.press("Enter");
      await help.locator("h1", { hasText: "filter" }).waitFor();
      assert.equal(await field.count(), 0);

      await help.getByRole("button", { name: "Back" }).click();
      assert.equal(await field.inputValue(), "rows condition");
      assert.equal(await names(), "filter count");
      await field.fill("");
      assert.equal(await names(), all);
      assert.equal(await help.getByText("No function matches").count(), 0);
    });

    test("a file that is opened gets the statement that reads it, which runs", async () => {
      const buffer = Buffer.from("a,<img src=x onerror=alert(1)>\n1,2\n");
      await page.locator("#open").setInputFiles({ name: "My Data-1.csv", mimeType: "text/csv", buffer });
      await ready();
      const text = await shown(script());
      assert.match(text, /my_data_1 = read_table\("My Data-1\.csv"\)/);
      await page.locator("#script .r8-type", { hasText: "table  1 × 2" }).waitFor();
      await page.locator("#tab-values").click();
      await page.locator("#values", { hasText: "my_data_1" }).waitFor();
      assert.equal(await page.locator("img[src]").count(), 0);
    });

    test("the prompt completes a name of the script, goes on in an open line, and gives earlier texts", async () => {
      await prompt().click();
      await page.keyboard.type("my_da", { delay: 30 });
      const offered = page.locator("#prompt .cm-tooltip-autocomplete");
      await offered.waitFor();
      await page.waitForTimeout(150);
      await page.keyboard.press("Tab");
      assert.equal(await shown(prompt()), "my_data_1");
      await page.keyboard.type(" |> summarize(");
      await page.keyboard.press("Delete");
      await page.keyboard.press("Escape");
      await page.keyboard.press("Enter");
      await page.locator("#prompt .cm-line").nth(1).waitFor();
      await page.keyboard.type("{rows: n()})");
      await page.keyboard.press("Escape");
      await page.locator("#clear").click();
      await prompt().focus();
      await page.keyboard.press("Enter");
      await page.locator("#results .r8-box").first().waitFor();
      await ready();
      assert.equal((await shown(prompt())).trim(), "");
      await page.keyboard.type("a = 40 + 2");
      await page.locator("#prompt .r8-code-number", { hasText: "40" }).waitFor();
      await page.keyboard.press("Enter");
      await page.locator("#results", { hasText: "a = 40 + 2" }).waitFor();
      await ready();
      await page.keyboard.type("new");
      await page.keyboard.press("Escape");
      await page.keyboard.press("ArrowUp");
      assert.equal(await shown(prompt()), "a = 40 + 2");
      await page.keyboard.press("ArrowUp");
      assert.match(await shown(prompt()), /^my_data_1 \|> summarize\(\n/);
      await page.keyboard.press("ArrowDown");
      await page.keyboard.press("ArrowDown");
      assert.equal(await shown(prompt()), "new");
    });

    test("a click anywhere in the console writes in the prompt", async () => {
      await prompt().click();
      await page.keyboard.press("ControlOrMeta+a");
      await page.keyboard.press("Delete");
      const area = async (of: Locator) => (await of.boundingBox())!;
      const [pane, mark] = [await area(page.locator("#console")), await area(page.locator("#prompt .r8-prompt", { hasText: "r8>" }).last())];
      for (const [x, y] of [[mark.x + 4, mark.y + 8], [pane.x + 200, pane.y + pane.height - 5]] as const) {
        await script().focus();
        await page.mouse.click(x, y);
        await page.keyboard.insertText("k");
      }
      assert.equal(await shown(prompt()), "kk");
    });

    test("a question mark at the empty prompt asks for help, and two keys go back", async () => {
      const mark = (text: string) => page.locator("#prompt .r8-prompt", { hasText: text }).last().waitFor();
      await prompt().click();
      await page.keyboard.press("ControlOrMeta+a");
      await page.keyboard.press("Delete");
      for (const back of ["Backspace", "Escape"]) {
        await page.keyboard.type("?");
        await mark("help>");
        await page.keyboard.press(back);
        await mark("r8>");
      }
      await page.keyboard.type("?filt", { delay: 30 });
      assert.equal(await shown(prompt()), "filt");
      await page.locator("#prompt .cm-tooltip-autocomplete li", { hasText: "filter" }).first().waitFor();
      await page.waitForTimeout(150);
      await page.keyboard.press("Tab");
      assert.equal(await shown(prompt()), "filter");
      await page.keyboard.press("Enter");
      await page.locator("#results .r8-source", { hasText: /^\?filter$/ }).waitFor();
      await ready();
      // The help shows beside the console, which has one line for it.
      await page.locator("#help h1", { hasText: "filter" }).waitFor();
      assert.equal(await page.locator("#results .r8-statement").last().locator(".r8-lines").count(), 1);
      await page.locator("#tab-values").click();
      await page.locator("#results .r8-show", { hasText: "filter: keeps the rows" }).click();
      await page.locator("#help").waitFor();
      await prompt().click();
      // The question is a text of r8, which the arrows give.
      await mark("r8>");
      await page.keyboard.press("ArrowUp");
      assert.equal(await shown(prompt()), "?filter");
      // Within a text the mark is a character.
      await page.keyboard.type("?");
      assert.equal(await shown(prompt()), "?filter?");
      await page.keyboard.press("ControlOrMeta+a");
      await page.keyboard.press("Delete");
      // A topic that is no function has a page of its own.
      for (const topic of ["syntax", "differences"]) {
        await page.keyboard.type(`?${topic}`, { delay: 30 });
        await page.locator("#prompt .cm-tooltip-autocomplete li", { hasText: topic }).first().waitFor();
        await page.waitForTimeout(150);
        await page.keyboard.press("Tab");
        await page.keyboard.press("Enter");
        await page.locator("#help h1", { hasText: topic }).waitFor();
        await ready();
        await prompt().click();
      }
    });

    test("each statement stands over what it gave, and the ones after a mistake leave", async () => {
      const kept = await source();
      await write("# One\nfirst_one = 1\n\nb = first_one + nosuch\nc = 3");
      await page.locator("#clear").click();
      await page.locator("#run").click();
      await page.locator("#results .r8-error").waitFor();
      await ready();
      const parts = await page.locator("#results .r8-statement").evaluateAll((all) => all.map((e) => [...e.children].map((c) => c.textContent)));
      assert.deepEqual(parts.map(([source]) => source), ["first_one = 1", "b = first_one + nosuch"]);
      assert.equal(parts[0]?.[1], "first_one: 1");
      assert.equal(await page.locator("#results .r8-waiting").count(), 0);
      // The console stays at its end, over the prompt.
      const [results, field] = [await page.locator("#results").boundingBox(), await page.locator("#prompt").boundingBox()];
      assert.ok(Math.abs(results!.y + results!.height - field!.y) < 2);
      await write(kept);
    });

    test("the last of several texts typed fast has its colors, and two codes asked at once have theirs", async () => {
      await prompt().click();
      await page.keyboard.press("ControlOrMeta+a");
      await page.keyboard.press("Delete");
      const text = 'x = labs |> filter(crp > 12345 && site == "north")';
      await page.keyboard.type(text);
      await page.locator("#prompt .r8-code-number", { hasText: /^12345$/ }).waitFor({ timeout: 5000 });
      await page.locator("#prompt .r8-code-string", { hasText: /^"north"$/ }).waitFor({ timeout: 5000 });
      // A shortcut of the page on a character takes no key of an editor.
      await page.evaluate(() => {
        document.addEventListener("keydown", (e) => e.key === "~" && e.preventDefault());
      });
      await page.keyboard.type(" # ~1");
      assert.match(await shown(prompt()), /# ~1$/);
      const got = await page.evaluate(async () => {
        const [sessions, editors] = ["./session.js", "./editor.js"];
        const { Session } = (await import(sessions)) as typeof import("../src/session.ts");
        const { codeSpans } = (await import(editors)) as typeof import("../src/editor.ts");
        const session = await Session.start();
        const parts = await Promise.all(["a = 1", "b = 2\nmean(b)", "# c"].map((t) => codeSpans(session, t)));
        const taken = await codeSpans(session, "map(b, |x| x + 1)");
        session.close();
        return { parts, taken };
      });
      const b = [["b = ", null], ["2", "number"], ["\n", null], ["mean", "function"], ["(b)", null]];
      assert.deepEqual(got.parts, [[["a = ", null], ["1", "number"]], b, [["# c", "comment"]]]);
      const taken = got.taken.filter(([, kind]) => kind === "parameter");
      assert.deepEqual(taken, [["x", "parameter"], ["x", "parameter"]]);
    });

    test("a prompt tells its page of each change of the text or of the cursor, and is emptied", async () => {
      const got = await page.evaluate(async () => {
        const [sessions, editors] = ["./session.js", "./editor.js"];
        const { Session } = (await import(sessions)) as typeof import("../src/session.ts");
        const { Prompt } = (await import(editors)) as typeof import("../src/editor.ts");
        const session = await Session.start();
        const parent = document.body.appendChild(document.createElement("div"));
        const told: [string, number][] = [];
        const changed = (text: string, cursor: number) => void told.push([text, cursor]);
        const prompt = new Prompt({ session, parent, run: () => true, onChange: changed });
        prompt.view.dispatch({ changes: { from: 0, insert: "mean(b)" }, selection: { anchor: 7 } });
        prompt.view.dispatch({ selection: { anchor: 5 } });
        prompt.clear();
        prompt.destroy();
        parent.remove();
        session.close();
        return told;
      });
      assert.deepEqual(got, [["mean(b)", 7], ["mean(b)", 5], ["", 0]]);
    });

    test("the charts stand in panes that split, lock, move, and close", async () => {
      const panes = page.locator("#charts .r8-pane");
      const draw = async (call: string) => {
        await ask(`labs |> ${call}`);
        await page.keyboard.press("Enter");
        await page.locator("#charts").getByRole("img", { name: call }).waitFor();
        await ready();
      };
      const boxes = () => panes.evaluateAll((all) => all.map((of) => of.getBoundingClientRect().toJSON() as DOMRect));
      await write('labs = read_table("labs.csv")');
      await page.locator("#clear").click();
      await page.locator("#run").click();
      await ready();
      await draw("draw_histogram(age)");
      await tool("Split Charts Below").click();
      await draw("draw_histogram(crp)");
      await panes.nth(1).locator("canvas").first().waitFor();
      const [first, second] = await boxes();
      assert.ok(first && second && second.top >= first.bottom && second.left === first.left);
      // The border moves by the keys, and each chart takes the size of its pane.
      const border = page.getByRole("separator", { name: "Border between charts" });
      await border.focus();
      await page.keyboard.press("ArrowUp");
      const [smaller] = await boxes();
      assert.ok(smaller && smaller.height < first.height);
      await page.waitForFunction(() =>
        [...document.querySelectorAll("#charts .r8-surface")].every((of) => {
          const canvas = of.querySelector("canvas");
          return canvas !== null && Math.abs(canvas.clientHeight - of.clientHeight) < 2;
        }),
      );
      // A locked pane keeps its chart from the next one.
      await panes.nth(1).getByRole("button", { name: "Lock Chart" }).click();
      await draw("draw_scatter(age, crp)");
      assert.equal(await panes.nth(0).locator(".r8-place").textContent(), "2 of 2");
      await panes.nth(0).getByRole("button", { name: "Move Chart to New Pane at Right" }).click();
      await panes.nth(2).locator("canvas").first().waitFor();
      const [left, , right] = await boxes();
      assert.ok(left && right && right.left >= left.right && right.top === left.top);
      // A pane that closes gives its space back.
      await panes.nth(2).getByRole("button", { name: "Close Chart Pane" }).click();
      assert.equal(await panes.count(), 2);
      assert.equal((await boxes())[0]?.width, first.width);
      await page.locator("#clear").click();
      assert.equal(await panes.count(), 1);
    });

    test("a chart is saved as an SVG or a PNG image", async () => {
      await ask("labs |> draw_histogram(age)");
      await page.keyboard.press("Enter");
      await ready();
      await page.locator("#charts canvas").first().waitFor();
      for (const [format, start] of [["SVG", "<svg"], ["PNG", "\u0089PNG"]] as const) {
        await tool("Save Chart").click();
        const [saved] = await Promise.all([
          page.waitForEvent("download"),
          page.getByRole("button", { name: `${format} image` }).click(),
        ]);
        assert.equal(saved.suggestedFilename(), `chart.${format.toLowerCase()}`);
        assert.ok(readFileSync(await saved.path()).toString("latin1").startsWith(start));
      }
      // The menu leaves the page by an event that follows its closing.
      await page.locator(".r8-formats").waitFor({ state: "detached" });
    });

    test("the results leave the page and come back, and let go of what is taken out", async () => {
      const got = await page.evaluate(async () => {
        const [sessions, panes] = ["./session.js", "./panes.js"];
        const { Session } = (await import(sessions)) as typeof import("../src/session.ts");
        const { Results } = (await import(panes)) as typeof import("../src/panes.ts");
        const session = await Session.start();
        await session.addFile("t.csv", new Blob(["x,y\n1,2\n2,4\n3,9\n"]));
        const of = new Results({ session, empty: "Nothing" });
        const place = document.body.appendChild(document.createElement("div"));
        const given: import("../src/documents.ts").OutputDocument[] = [];
        const text = "t = read_table(\"t.csv\")\nt\nt |> draw_scatter(x, y)";
        const take = of.beginRun(text);
        await session.run(text, (one) => void (given.push(one), take(one)));
        const canvas = async () => {
          for (let i = 0; i < 100 && !place.querySelector("canvas"); i++) await new Promise((r) => setTimeout(r, 50));
          return place.querySelectorAll("canvas").length > 0;
        };
        place.append(of.element);
        const drawn = [await canvas()];
        of.element.remove();
        await new Promise((r) => setTimeout(r, 200));
        place.append(of.element);
        drawn.push(await canvas());
        const table = given.find((one) => one.kind === "table")!;
        of.remove(table);
        const lines = [...of.element.querySelectorAll(".r8-source")].map((e) => e.textContent);
        const page = await session.page(table.output_id, { offset: 0, count: 1 }, { offset: 0, count: 1 }).then((one) => one.kind, () => "refused");
        for (const one of given) of.remove(one);
        const left = of.element.textContent;
        session.close();
        place.remove();
        return { drawn, lines, page, left };
      });
      assert.deepEqual(got.drawn, [true, true]);
      assert.equal(got.lines.length, 2);
      assert.notEqual(got.page, "table");
      assert.equal(got.left, "Nothing");
    });

    test("a table stands in the box of the prompt, in the width of its place", async () => {
      const boxes = await page.evaluate(async () => {
        const [sessions, panes] = ["./session.js", "./panes.js"];
        const { Session } = (await import(sessions)) as typeof import("../src/session.ts");
        const { Results } = (await import(panes)) as typeof import("../src/panes.ts");
        const session = await Session.start();
        const names = Array.from({ length: 12 }, (_, i) => `column_${i}`);
        await session.addFile("wide.csv", new Blob([`${names}\n${names.map((_, i) => i)}\n`]));
        const of = new Results({ session });
        const place = document.body.appendChild(document.createElement("div"));
        place.append(of.element);
        const widest = () =>
          Math.max(...[...place.querySelectorAll(".r8-line")].map((line) => (line.textContent ?? "").trimEnd().length));
        const drawn: [width: number, widest: number, scrolls: boolean][] = [];
        const drawIn = async (width: number, isDrawn: (widest: number) => boolean) => {
          place.style.width = `${width}px`;
          for (let i = 0; i < 100 && !isDrawn(widest()); i++) await new Promise((r) => setTimeout(r, 50));
          const box = place.querySelector(".r8-box")!;
          drawn.push([width, widest(), box.scrollWidth > box.clientWidth]);
        };
        place.style.width = "1600px";
        const text = 'read_table("wide.csv")';
        await session.run(text, of.beginRun(text));
        await drawIn(1600, (widest) => widest > 100);
        await drawIn(500, (widest) => widest < 80);
        session.close();
        place.remove();
        return drawn;
      });
      const [wide, narrow] = boxes;
      assert.ok(wide![1] > 100 && narrow![1] < 80, JSON.stringify(boxes));
      assert.deepEqual(boxes.map(([, , scrolls]) => scrolls), [false, false]);
    });

    test("a file that is dropped is read by the cell that the keys run, and a stop ends the read", async () => {
      await write("# %% One\na = 1\n# %% Two\n");
      await page.locator("#clear").click();
      await page.evaluate(() => {
        const rows = Array.from({ length: 1_500_000 }, (_, i) => `p${i},${i % 40}`);
        const dataTransfer = new DataTransfer();
        dataTransfer.items.add(new File([`id,crp\n${rows.join("\n")}\n`], "long.csv"));
        const event = new DragEvent("drop", { dataTransfer, bubbles: true, cancelable: true });
        document.querySelector("#console")?.dispatchEvent(event);
      });
      await script({ hasText: 'long = read_table("long.csv")' }).waitFor();
      await ready();
      await page.locator("#clear").click();
      assert.equal(await page.locator(".r8-banner").count(), 0);
      const runCell = async () => {
        await script().focus();
        await page.keyboard.press("ControlOrMeta+End");
        await page.keyboard.press("ArrowUp");
        await page.keyboard.press("Shift+Enter");
      };
      await runCell();
      await page.locator("#stop:enabled").click();
      const stopped = page.locator("#results .r8-error", { hasText: "The statement was stopped." });
      await stopped.waitFor();
      await ready();
      assert.ok(!(await page.locator("#results").innerText()).includes("a = 1"));
      // The key stops it as well, from the script and from the prompt.
      for (const place of [script(), prompt()]) {
        await page.locator("#clear").click();
        await runCell();
        await place.focus();
        await page.locator("#stop:enabled").waitFor();
        await page.keyboard.press("Control+c");
        await stopped.waitFor();
        await ready();
      }
    });

    test("a statement that runs long shows its time, until it ends", async () => {
      const got = await page.evaluate(async (address) => {
        const { Results } = (await import(address)) as typeof import("../src/panes.ts");
        const results = new Results({ session: {} as import("../src/session.ts").Session });
        document.body.append(results.element);
        const place = { line: 0, character: 0 };
        const at = { start: place, end: place };
        const line = () => results.element.querySelector(".r8-progress")?.textContent;
        const wait = (time: number) => new Promise((done) => setTimeout(done, time));
        const take = results.beginRun("a = 1");
        take({ kind: "started", statement_index: 0, at });
        const first = line();
        await wait(700);
        const long = line();
        take({ kind: "value", statement_index: 0, lines: [[["1", "plain"]]] });
        const last = results.element.querySelector(".r8-statement")?.lastElementChild?.className;
        await wait(500);
        const later = line();
        take({ kind: "ended", statement_index: 0, state: "value" });
        const ended = line();
        // A run that fails ends no statement.
        results.beginRun("b = 1")({ kind: "started", statement_index: 0, at });
        await wait(700);
        results.clear();
        const cleared = line();
        results.beginRun("b = 1")({ kind: "started", statement_index: 0, at });
        results.endRun();
        await wait(700);
        const idle = line();
        results.element.remove();
        return { first, long, last, later, ended, cleared, idle };
      }, `${served.address}panes.js`);
      assert.match(got.long ?? "", /^0\.\d sRunning$/);
      assert.equal(got.last, "r8-progress");
      assert.match(got.later ?? "", /^1 sRunning$/);
      for (const none of [got.first, got.ended, got.cleared, got.idle]) assert.equal(none, undefined);
    });

    test("a key empties the prompt while nothing runs", async () => {
      await ask("mean(crp");
      await page.keyboard.press("Control+c");
      assert.equal((await shown(prompt())).trim(), "");
    });

    test("a narrow screen shows the console and the charts under the script, and nothing beside the screen", async () => {
      await page.setViewportSize({ width: 390, height: 780 });
      const [script, side] = [await page.locator("#script").boundingBox(), await page.locator("#side").boundingBox()];
      assert.ok(script && side && side.y >= script.y + script.height - 1, JSON.stringify({ script, side }));
      const wide = await page.evaluate(() => document.documentElement.scrollWidth);
      assert.equal(wide, 390);
      await page.setViewportSize({ width: 1280, height: 800 });
    });

    test("a long line that is scrolled stands beside the numbers of the lines", async () => {
      const kept = (await script().innerText()).replaceAll("\u00a0", " ");
      await write(`x = "${"long ".repeat(60)}"`);
      await page.keyboard.press("End");
      const scroller = page.locator("#script .cm-scroller");
      // A browser scrolls to the cursor in a later frame.
      await page.waitForFunction(() => {
        const root = document.querySelector("#script")?.shadowRoot;
        return (root?.querySelector(".cm-scroller")?.scrollLeft ?? 0) > 100;
      }, undefined, { timeout: 5000 });
      const [scrolled, numbers, text] = await scroller.evaluate((e) => [
        e.scrollLeft,
        e.querySelector(".cm-gutters")!.getBoundingClientRect().right,
        e.querySelector(".cm-content")!.getBoundingClientRect().left,
      ]);
      assert.ok(scrolled > 100);
      assert.ok(numbers <= text + 1, `${numbers} and ${text}`);
      // The start of the line brings its number back, also where the editor stands within the page.
      await page.evaluate(() => (document.body.style.paddingLeft = "80px"));
      await page.keyboard.press("Home");
      await page.waitForFunction(() => {
        const root = document.querySelector("#script")?.shadowRoot;
        return root?.querySelector(".cm-scroller")?.scrollLeft === 0;
      }, undefined, { timeout: 5000 });
      await page.evaluate(() => (document.body.style.paddingLeft = ""));
      await write(kept);
    });

    test("an undo takes back an opened script or file, and keeps the text typed just before", async () => {
      const before = await shown(script());
      const open = (name: string, text: string) =>
        page.locator("#open").setInputFiles({ name, mimeType: "text/plain", buffer: Buffer.from(text) });
      const holds = (text: string) => script({ hasText: text }).waitFor();
      const undo = async () => {
        await script().click();
        await page.keyboard.press("ControlOrMeta+z");
      };
      await write("k = 1");
      await open("own.r8", "m = 2");
      await holds("m = 2");
      // The page takes no other file until it has the values after this one.
      await ready();
      await undo();
      await holds("k = 1");
      await open("labs.csv", "crp\n1\n");
      await holds("read_table");
      await undo();
      assert.match(await shown(script()), /^k = 1\s*(double|integer)?\s*$/);
      await write(before);
    });

    test("files that are opened while a statement runs wait for it, also where it is stopped", async () => {
      const before = await source();
      const csv = `id\n${Array.from({ length: 300_000 }, (_, i) => `x${(i * 7919) % 300_007}`).join("\n")}\n`;
      await page.locator("#open").setInputFiles({ name: "long.csv", mimeType: "text/csv", buffer: Buffer.from(csv) });
      await ready();
      await ask(`last = long${" |> sort(id, descending = id) |> sort(id)".repeat(200)}`);
      await page.keyboard.press("Enter");
      await page.locator("#stop:enabled").waitFor();
      const files = ["one.csv", "two.csv"].map((name) => ({ name, mimeType: "text/csv", buffer: Buffer.from("x\n1\n") }));
      await page.locator("#open").setInputFiles(files);
      for (const { name } of files) await page.getByText(`\`${name}\` opens when the statement ends or you stop it.`).waitFor();
      await page.locator("#stop").click();
      for (const name of ["one", "two"]) await page.locator("#results").getByText(`${name}: 1 row`).waitFor();
      await ready();
      await write(before);
    });

    test("the script stays where the page loads again", async () => {
      await page.reload();
      await ready();
      assert.match(await script().innerText(), /long/);
    });

    test("the page asks no other server, and reports no error", () => {
      assert.deepEqual(asked.filter((url) => !/^(data|blob):/.test(url) && !url.startsWith(served.address)), []);
      assert.deepEqual(errors, []);
    });
  });
}
