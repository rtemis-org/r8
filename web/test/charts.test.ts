/**
 * The charts of a notebook in browsers without a window, by the script that the kernel holds,
 * on a page that adds each output as Jupyter does, and by the renderer of the extension of VS
 * Code: `R8_BROWSERS` names the browsers. The renderer's packages are those that `just check`
 * installs in editors/vscode.
 */

import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { after, before, describe, test } from "node:test";
import { build } from "esbuild";
import { type Browser, type Page, chromium, firefox, webkit } from "playwright-core";

const ROOT = resolve(import.meta.dirname, "../..");
const PACKED = readFileSync(`${ROOT}/rust/crates/rtemis-r8-shell/src/kernel/charts.js.gz`);
const BROWSERS = { chromium, firefox, webkit };
const names = (process.env.R8_BROWSERS ?? "chromium").split(",") as (keyof typeof BROWSERS)[];

const SCATTER = {
  type: "scatter",
  data: { columns: { age: [31, 45, 52], crp: [1.2, 3.4, 8.1] }, levels: {}, types: {} },
  config: { x: "age", y: ["crp"], xlab: "Age", ylab: "CRP" },
};
const AGAIN = "This chart is not drawn. Run the notebook again to draw it.";

/** The output of a chart, with the packed script where `isFirst`. */
function output(id: string, chart: object, isFirst = false): string {
  const text = JSON.stringify(JSON.stringify(chart)).replaceAll("<", "\\u003c");
  const script = `(async () => {
    const packed = Uint8Array.from(atob("${PACKED.toString("base64")}"), (c) => c.charCodeAt(0));
    const plain = new Blob([packed]).stream().pipeThrough(new DecompressionStream("gzip"));
    const script = document.createElement("script");
    script.textContent = await new Response(plain).text();
    document.head.append(script);
  })()`;
  return (
    `<div class="r8-chart" id="${id}">${AGAIN}</div>` +
    `<script>(globalThis.r8charts ??= []).push(["${id}", ${text}])</script>` +
    (isFirst ? `<script>${script}</script>` : "")
  );
}

const paper = (body: string, color = "#ffffff") =>
  `<!doctype html><body style="background: ${color}"><main style="width: 600px">${body}</main>`;

for (const name of names) {
  describe(`charts of a notebook, ${name}`, () => {
    let browser: Browser;
    let page: Page;
    const errors: string[] = [];
    before(async () => {
      browser = await BROWSERS[name].launch();
      page = await browser.newPage();
      page.on("pageerror", (e) => errors.push(String(e)));
    });
    after(() => browser?.close());

    /** The width of the drawing of a chart, and the red of its corner. */
    const drawing = (id: string) =>
      page.evaluate((id) => {
        const canvas = document.querySelector<HTMLCanvasElement>(`#${id} canvas`);
        const color = canvas?.getContext("2d")?.getImageData(1, 1, 1, 1).data;
        return [canvas?.clientWidth, color?.[0]];
      }, id);

    test("charts before and after the script are drawn, in the colors of the page", async () => {
      const body = output("a", SCATTER) + output("b", SCATTER, true) + output("c", SCATTER);
      await page.setContent(paper(body, "#101010"));
      for (const id of ["a", "b", "c"]) await page.locator(`#${id} canvas`).first().waitFor();
      assert.deepEqual(await drawing("a"), [600, 16]);
      assert.deepEqual(await drawing("c"), [600, 16]);
      await page.evaluate(() => document.body.setAttribute("style", "background: white"));
      await page.waitForFunction(() => {
        const canvas = document.querySelector<HTMLCanvasElement>("#b canvas");
        return canvas?.getContext("2d")?.getImageData(1, 1, 1, 1).data[0] === 255;
      });
    });

    test("a chart follows its width, and a cell that comes back is drawn again", async () => {
      await page.evaluate(() => document.querySelector("main")?.setAttribute("style", "width: 400px"));
      await page.waitForFunction(() => document.querySelector("#a canvas")?.clientWidth === 400);
      const canvases = await page.evaluate(async () => {
        const element = document.getElementById("a") as HTMLElement;
        const { parentElement } = element;
        const frames = () => new Promise((done) => setTimeout(done, 300));
        element.remove();
        await frames();
        const away = element.querySelectorAll("canvas").length;
        parentElement?.append(element);
        await frames();
        return [away, element.querySelectorAll("canvas").length];
      });
      assert.deepEqual(canvases, [0, 1]);
    });

    test("a chart that cannot be drawn says what to do", async () => {
      const hidden = `<div hidden id="tab">${output("later", SCATTER)}</div>`;
      const other = output("other", { ...SCATTER, type: "sketch<img src=x>" }, true);
      const broken = output("broken", { ...SCATTER, data: null });
      await page.setContent(paper(hidden + other + broken));
      await page.getByText("cannot draw a chart of the type").waitFor();
      assert.match(
        (await page.textContent("#other")) ?? "",
        /^This version of r8 cannot draw a chart of the type "sketch<img src=x>"\. Update r8, and/,
      );
      await page.getByText("could not be drawn").waitFor();
      assert.equal(await page.textContent("#later"), AGAIN);
      await page.evaluate(() => document.getElementById("tab")?.removeAttribute("hidden"));
      await page.locator("#later canvas").first().waitFor();
      assert.equal(await page.locator("img").count(), 0);
    });

    test("a page without the script keeps the sentence, and nothing fails", async () => {
      await page.goto("about:blank");
      await page.setContent(paper(output("lost", SCATTER)));
      assert.equal(await page.textContent("#lost"), AGAIN);
      assert.deepEqual(errors, []);
    });
  });
}

test("the renderer of VS Code draws in the editor's colors, and lets an output go", async () => {
  const { outputFiles } = await build({
    entryPoints: [`${ROOT}/editors/vscode/src/chart/notebook/renderer.ts`],
    bundle: true,
    format: "esm",
    write: false,
  });
  const module = `data:text/javascript;base64,${Buffer.from(outputFiles[0]?.text ?? "").toString("base64")}`;
  const browser = await chromium.launch();
  try {
    const page = await browser.newPage();
    await page.setContent('<body class="vscode-dark"><div id="cell" style="width: 500px"></div>');
    const got = await page.evaluate(
      async ({ module, chart, other }) => {
        const cell = document.getElementById("cell") as HTMLElement;
        const renderer = (await import(module)).activate();
        const drawn = async () => {
          await new Promise((done) => setTimeout(done, 300));
          const canvases = cell.querySelectorAll("canvas");
          const color = canvases[0]?.getContext("2d")?.getImageData(1, 1, 1, 1).data[0];
          return [canvases.length, canvases[0]?.clientWidth, color];
        };
        renderer.renderOutputItem({ id: "1", text: () => chart }, cell);
        const first = await drawn();
        renderer.renderOutputItem({ id: "1", text: () => chart }, cell);
        document.body.className = "vscode-light";
        const again = await drawn();
        renderer.disposeOutputItem("1");
        const gone = await drawn();
        renderer.renderOutputItem({ id: "2", text: () => other }, cell);
        return { first, again, gone, told: cell.textContent };
      },
      { module, chart: JSON.stringify(SCATTER), other: '{"type": "sketch"}' },
    );
    assert.deepEqual(got.first, [1, 500, 0x18]);
    assert.deepEqual(got.again, [1, 500, 255]);
    assert.equal(got.gone[0], 0);
    assert.match(got.told ?? "", /cannot draw a chart of the type "sketch"\. Update the extension\.$/);
  } finally {
    await browser.close();
  }
});
