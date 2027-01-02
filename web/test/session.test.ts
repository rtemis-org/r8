/**
 * The built page in browsers without a window: `node --test test/*.test.ts` after
 * `just build`. `R8_BROWSERS=chromium,firefox` names the browsers, and Chromium alone is
 * the default.
 */

import assert from "node:assert/strict";
import { copyFileSync, mkdtempSync, readFileSync, rmSync, utimesSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { after, before, describe, test } from "node:test";
import { type Browser, type Page, chromium, firefox, webkit } from "playwright-core";
import type { EndedDocument, OutputDocument } from "../src/documents.ts";
import type { Session } from "../src/session.ts";
import { serve } from "../serve.ts";

const BUILT = resolve(import.meta.dirname, "../../target/web");
const LOST = `${BUILT}/lost.js`;
const BROWSERS = { chromium, firefox, webkit };

/** What the tests of a page call there. */
type Tools = {
  session: Session;
  given: OutputDocument[];
  dropped: string[][];
  run(text: string): Promise<OutputDocument[]>;
  told(document: OutputDocument | undefined): string;
};
declare const r8: Tools;

/** Opens a session on `page`, whose worker is the script `worker`. */
async function open(page: Page, address: string, worker: string): Promise<void> {
  await page.goto(address);
  await page.evaluate(async (worker) => {
    const script = "/session.js";
    const { Session: Opened } = (await import(script)) as { Session: typeof Session };
    const tools = { given: [], dropped: [] } as unknown as Tools;
    tools.session = await Opened.start({
      worker: new URL(worker, location.href),
      onRestored: (dropped) => tools.dropped.push(dropped),
    });
    tools.run = async (text) => {
      tools.given = [];
      await tools.session.run(text, (d) => tools.given.push(d));
      return tools.given;
    };
    tools.told = (d) =>
      (d && "lines" in d ? (d.lines ?? []) : [])
        .map((line) => line.map(([text]) => text).join(""))
        .join("\n");
    Object.assign(globalThis, { r8: tools });
  }, worker);
}

const names = (process.env.R8_BROWSERS ?? "chromium").split(",") as (keyof typeof BROWSERS)[];
before(() => copyFileSync(resolve(import.meta.dirname, "lost.js"), LOST));
after(() => rmSync(LOST));

for (const name of names) {
  for (const isShared of [true, false]) {
    describe(`${name}, ${isShared ? "with" : "without"} shared memory`, () => {
      let browser: Browser;
      let page: Page;
      let served: Awaited<ReturnType<typeof serve>>;
      const asked: string[] = [];
      const errors: string[] = [];

      before(async () => {
        served = await serve(BUILT, isShared);
        browser = await BROWSERS[name].launch();
        page = await browser.newPage();
        page.on("request", (r) => asked.push(r.url()));
        page.on("pageerror", (e) => errors.push(String(e)));
        page.on("console", (m) => m.type() === "error" && errors.push(`${m.text()} ${m.location().url}`));
      });
      after(async () => {
        await browser?.close();
        served?.server.close();
      });

      test("a file is read, and its table is turned page by page", async () => {
        await page.goto(served.address);
        await page.waitForFunction(() => document.getElementById("state")?.textContent === "Ready");
        const rows = Array.from({ length: 120 }, (_, i) => `p${i},${i === 3 ? "" : i / 8}`);
        const buffer = Buffer.from(["id,crp", ...rows, ""].join("\n"));
        await page.setInputFiles("#open", { name: "labs.csv", mimeType: "text/csv", buffer });
        await page.getByRole("button", { name: "Save labs.csv" }).waitFor();
        await page.fill("#text", 'labs = read_table("labs.csv")\nlabs\nnosuch');
        await page.click("#run");
        await page.locator(".r8-error").first().waitFor();
        assert.equal(await page.locator("tbody tr").count(), 50);
        assert.equal(await page.locator("td.r8-role-missing").count(), 1);
        for (const colorScheme of ["light", "dark"] as const) {
          await page.emulateMedia({ colorScheme });
          const [drawn, stated] = await page.evaluate(async (scheme) => {
            const script = "/session.js";
            const { Session: Opened } = (await import(script)) as { Session: typeof Session };
            const other = await Opened.start();
            const { styles } = await other.roleStyles();
            other.close();
            const colorOf = (e: Element | null) => e && getComputedStyle(e).color;
            const probe = document.body.appendChild(document.createElement("i"));
            const roles = ["type_string", "type_number", "missing"];
            const stated = roles.map((role) => {
              probe.style.cssText = styles[role]?.[scheme] ?? "";
              return colorOf(probe);
            });
            probe.remove();
            const parts = roles.map((role) => document.querySelector(`thead .r8-role-${role}`));
            const cell = document.querySelector("td.r8-role-missing");
            return [[...parts, cell].map(colorOf), [...stated, stated[2]]];
          }, colorScheme);
          assert.deepEqual(drawn, stated, colorScheme);
          assert.equal(new Set(drawn).size, 3);
        }
        await page.getByRole("button", { name: "Rows after" }).click();
        await page.getByRole("cell", { name: "p99", exact: true }).waitFor();
        assert.match((await page.textContent("#values")) ?? "", /labs: table, 120 rows/);
        const [saved] = await Promise.all([
          page.waitForEvent("download"),
          page.getByRole("button", { name: "Save labs.csv" }).click(),
        ]);
        assert.equal(saved.suggestedFilename(), "labs.csv");
      });

      test("a table is laid out as the prompt prints it", async () => {
        await open(page, served.address, "/worker.js");
        const lines = await page.evaluate(async () => {
          const rows = Array.from({ length: 30 }, (_, i) => `p${i},${i}`).join("\n");
          await r8.session.addFile("wide.csv", new Blob([`id,crp\n${rows}\n`]));
          await r8.run('wide = read_table("wide.csv")\nwide');
          const table = r8.given.find((d) => d.kind === "table");
          const { lines } = await r8.session.layout(table?.output_id ?? 0);
          return lines.map((line) => line.map(([text]) => text).join(""));
        });
        assert.equal(lines[0], "<raven table> 30 rows × 2 columns");
        assert.ok(lines.some((line) => line.startsWith("│ 30 │ p29")));
        assert.ok(!lines.some((line) => line.startsWith("│ 15 │")));
        assert.match(lines.at(-1) ?? "", /^12 rows not shown/);
      });

      test("a written Parquet file reads back with the same values", async () => {
        await open(page, served.address, "/worker.js");
        const pages = await page.evaluate(async () => {
          await r8.session.addFile("labs.csv", new Blob(["id,crp\na,1.5\nb,\nc,3.25\n"]));
          await r8.run('labs = read_table("labs.csv")\nlabs |> write_table("out.parquet")');
          await r8.run('labs\nread_table("out.parquet")');
          return r8.given.filter((d) => d.kind === "table").map((t) => t.columns);
        });
        assert.equal(pages.length, 2);
        assert.deepEqual(pages[1], pages[0]);
        assert.deepEqual(pages[0]?.[1]?.cells, ["1.50", null, "3.25"]);
      });

      test("commands, completions, and help answer", async () => {
        const got = await page.evaluate(async () => {
          const at = { line: 0, character: 12 };
          return {
            log: (await r8.run(":log"))[0],
            help: await r8.session.help("filter"),
            banner: await r8.session.banner(),
            complete: await r8.session.completions("labs |> filt", at),
            called: await r8.session.completions("labs |> filt(crp > 1)", at),
            call: await r8.session.callHelp("labs |> filter(", { line: 0, character: 15 }),
            columns: await r8.session.columns("labs", 1, 5),
            whole: await r8.session.isComplete("labs"),
            open: await r8.session.isComplete("labs |> filter("),
          };
        });
        assert.equal(got.log?.kind, "log");
        assert.equal(got.help.kind, "help");
        const { logo, width, colors, lines } = got.banner;
        assert.equal(logo.length, 7);
        assert.ok(logo.every((line) => line.length <= width));
        assert.deepEqual(colors, ["#6CA3A0", "#F08904"]);
        const [name, core, ...rest] = lines.map((line) => line.map(([text]) => text).join(""));
        assert.match(name ?? "", /^r8 \d+\.\d+\.\d+  the r8 shell/);
        assert.match(core ?? "", /^rtemis-r8 \d+\.\d+\.\d+$/);
        const keys = "? for help, Ctrl+C to interrupt";
        assert.deepEqual(rest, ["WebAssembly, 1 thread", keys, "https://r8.rtemis.org"]);
        // A function closes its bracket, and uses one that follows.
        const start = { line: 0, character: 8 };
        const of = (d: typeof got.complete) => {
          const { about, ...rest } = d.completions[0] ?? { about: "" };
          return rest;
        };
        const filter = { text: "filter(", at: { start, end: { line: 0, character: 12 } } };
        assert.deepEqual(of(got.complete), { ...filter, closing: ")" });
        const over = { start, end: { line: 0, character: 13 } };
        assert.deepEqual(of(got.called), { ...filter, at: over, closing: "" });
        assert.equal(got.call.function, "filter");
        assert.deepEqual([got.columns.n_columns, got.columns.columns[0]?.name], [2, "crp"]);
        assert.deepEqual([got.whole, got.open], [true, false]);
      });

      test("an editor on the page has the language server, and a chart gives its document", async () => {
        const given = await page.evaluate(async () => {
          const { session } = r8;
          await session.addFile("editor.csv", new Blob(["id,crp\na,1.5\nb,2.5\n"]));
          await session.sendLspMessage({
            id: 1,
            method: "initialize",
            params: {
              capabilities: {},
              workspaceFolders: [{ uri: "file:///files", name: "files" }],
              initializationOptions: { readColumns: true },
            },
          });
          const text = 'labs = read_table("editor.csv")\nlabs |> filter(crpp > 1)\n';
          const uri = "file:///files/a.r8";
          const textDocument = { uri, languageId: "r8", version: 1, text };
          const opened = await session.sendLspMessage({ method: "textDocument/didOpen", params: { textDocument } });
          const help = await session.sendLspMessage({ id: 2, method: "r8/help", params: { function: "filter" } });
          const charts: OutputDocument[] = [];
          await session.run('read_table("editor.csv") |> draw_histogram(crp)', (d) => charts.push(d));
          await session.removeFile("editor.csv");
          return { opened: JSON.stringify(opened), help, chart: charts.find((d) => d.kind === "chart") };
        });
        assert.match(given.opened, /The table has no column `crpp`/);
        assert.equal((given.help[0]?.result as { name: string }).name, "filter");
        assert.ok(given.chart?.kind === "chart");
        assert.equal(JSON.parse(given.chart.chart_json).type, "histogram");
      });

      test("a file of the disk is read where it is, and asked for again once it changed", async () => {
        const folder = mkdtempSync(join(tmpdir(), "r8-web-"));
        const place = join(folder, "labs.csv");
        const rows = Array.from({ length: 80_000 }, (_, i) => `p${i},${i % 97},${i}.5`);
        writeFileSync(place, `id,n,crp\n${rows.join("\n")}\n`);
        try {
          await open(page, served.address, "/worker.js");
          await page.evaluate(() => {
            const input = Object.assign(document.createElement("input"), { type: "file", id: "disk" });
            document.body.append(input);
          });
          await page.locator("#disk").setInputFiles(place);
          const read = () =>
            page.evaluate(async () => {
              const { session } = r8;
              const file = document.querySelector<HTMLInputElement>("#disk")?.files?.[0];
              if (!file) throw new Error("no file was chosen");
              await session.addFile("labs.csv", file);
              const shown = async (text: string) => r8.told((await r8.run(text)).at(-1));
              const last = async () => {
                const table = await session.readTable("labs.csv");
                const end = await table.slice({ offset: table.rowCount - 1, count: 1 });
                const [n, crp] = await end.arrays(["n", "crp"]);
                return [table.rowCount, n?.values?.[0], crp?.values?.[0]];
              };
              const got = await last();
              const size = (await session.readFile("labs.csv")).size === file.size;
              // A small read at the end, then one at the start: the footer of a Parquet file.
              await shown('read_table("labs.csv") |> write_table("labs.parquet")');
              const parquet = await session.readFile("labs.parquet");
              await session.addFile("again.parquet", new File([parquet], "again.parquet"));
              const again = (await session.readTable("again.parquet")).rowCount;
              return { got, size, again };
            });
          const got = await read();
          assert.deepEqual(got, { got: [80_000, 79_999 % 97, 79_999.5], size: true, again: 80_000 });
          // A write takes the name, and the file of the disk keeps its bytes.
          const written = await page.evaluate(async () => {
            const { session } = r8;
            await r8.run('read_table("again.parquet") |> filter(crp < 2) |> write_table("labs.csv", overwrite = true)');
            const rows = (await session.readTable("labs.csv")).rowCount;
            return { rows, disk: document.querySelector<HTMLInputElement>("#disk")?.files?.[0]?.size };
          });
          assert.equal(written.rows, 2);
          writeFileSync(place, "id,n,crp\nq,1,2\n");
          // WebKit compares the time of a file in whole seconds, so the change is of a later one.
          const later = new Date(Date.now() + 2000);
          utimesSync(place, later, later);
          const refused = await page.evaluate(async () => {
            const file = document.querySelector<HTMLInputElement>("#disk")?.files?.[0];
            if (!file) throw new Error("no file was chosen");
            await r8.session.addFile("labs.csv", file);
            const why = await r8.session.readTable("labs.csv").then(
              () => "",
              (error: Error) => error.message,
            );
            return { why, goesOn: (await r8.run("1 + 1")).map(r8.told).join("") };
          });
          assert.match(refused.why, /`labs\.csv` does not read: it may have changed or moved .* choose it again/);
          assert.match(refused.goesOn, /2/);
        } finally {
          rmSync(folder, { recursive: true });
        }
      });

      test("a file of the disk that changed after its first File() gives no earlier hash", async () => {
        const folder = mkdtempSync(join(tmpdir(), "r8-web-"));
        const place = join(folder, "s1.txt");
        writeFileSync(place, "ACGT");
        try {
          await open(page, served.address, "/worker.js");
          await page.evaluate(() => {
            const input = Object.assign(document.createElement("input"), { type: "file", id: "disk" });
            document.body.append(input);
          });
          await page.locator("#disk").setInputFiles(place);
          const first = await page.evaluate(async () => {
            const file = document.querySelector<HTMLInputElement>("#disk")?.files?.[0];
            if (!file) throw new Error("no file was chosen");
            await r8.session.addFile("s1.txt", file);
            // A session keeps no hash of a file that changed in the last two seconds.
            await new Promise((done) => setTimeout(done, 2500));
            return (await r8.run('File("s1.txt")')).map(r8.told).join("");
          });
          assert.match(first, /s1\.txt/);
          writeFileSync(place, "TGCA");
          const later = new Date(Date.now() + 2000);
          utimesSync(place, later, later);
          const second = await page.evaluate(async () => (await r8.run('File("s1.txt")')).map(r8.told).join(""));
          assert.match(second, /may have changed or moved .* choose it again/);
        } finally {
          rmSync(folder, { recursive: true });
        }
      });

      test("a table is opened, filtered, and summarized by values, and its cells are arrays", async () => {
        await open(page, served.address, "/worker.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          const rows = ["a,1.5,low", "b,,O'Neil", "c,3.25,O'Neil", "d,9,low"];
          await session.addFile("labs.csv", new Blob([["id,mean crp,site", ...rows].join("\n")]));
          const labs = await session.readTable("labs.csv");
          const crp = { val: ["mean crp"] };
          const high = await labs.filter({ "??": [{ ">": [crp, 2] }, false] });
          const one = await high.filter({ in: [{ val: ["site"] }, ["O'Neil"]] });
          const bySite = await high.summarize({ mean: { mean: [crp] } }, { by: ["site"] });
          const sorted = await labs.sort(["mean crp"], { descending: ["mean crp"] });
          const [order] = await sorted.arrays(["id"]);
          const doubled = await sorted.set({ twice: { "*": [crp, 2] } });
          const [twice] = await doubled.arrays(["twice"]);
          const refused = await labs.filter({ ">": [{ val: ["crp"] }, 2] }).then(
            () => null,
            (e) => ({ name: e.name, text: e.message, code: e.document.code }),
          );
          const undecided = await labs.filter({ ">": [crp, 2] }).then(
            () => null,
            (e) => e.document.code,
          );
          const noValue = await labs.set({ n: { parse_double: [{ val: ["site"] }] } }).then(
            () => null,
            (e) => e.document.rows_without_value,
          );
          const [cells, ids] = await labs.arrays(["mean crp", "id"]);
          await r8.run('labs = read_table("labs.csv")');
          const named = await session.table("labs");
          await labs.release();
          const gone = await labs.columns().catch((e) => e.message);
          const [means] = await bySite.arrays(["mean"]);
          return {
            sizes: [labs, high, one, bySite, named].map((t) => [t.rowCount, t.columnCount]),
            told: high.messages.length,
            forms: [labs, high].map((t) => t.textForm),
            order: order?.kind === "character" && new TextDecoder().decode(order.values),
            twice: twice?.kind === "double" && [...twice.values].slice(0, 3),
            page: (await one.page({ offset: 0, count: 9 }, { offset: 0, count: 1 })).columns[0]?.cells,
            columns: (await high.columns(1, 1))[0],
            refused,
            undecided,
            noValue,
            gone,
            values: cells?.kind === "double" && [...cells.values],
            valid: cells?.valid && [...cells.valid],
            offsets: ids?.kind === "character" && [...ids.offsets],
            means: means?.kind === "double" && [...means.values].sort(),
          };
        });
        assert.deepEqual(got.sizes, [
          [4, 3],
          [2, 3],
          [1, 3],
          [2, 2],
          [4, 3],
        ]);
        assert.equal(got.told, 0);
        assert.equal(got.undecided, "condition_missing");
        assert.deepEqual(got.forms, [{ delimiter: ",", header: true }, undefined]);
        assert.equal(got.order, "dcab");
        assert.deepEqual(got.twice, [18, 6.5, 3]);
        assert.deepEqual(got.page, ["c"]);
        assert.deepEqual([got.columns?.name, got.columns?.sensitive], ["mean crp", false]);
        assert.equal(got.refused?.name, "R8Error");
        assert.match(got.refused?.text ?? "", /`crp`/);
        const reason = "a string that is not a number";
        assert.deepEqual(got.noValue, { reason, first_row_number: 1, n_rows: 4 });
        assert.match(got.gone as unknown as string, /^r8 no longer holds this table/);
        assert(got.values);
        assert.deepEqual([got.values[0], got.values[2], got.values[3]], [1.5, 3.25, 9]);
        assert.deepEqual(got.valid, [0b1101]);
        assert.deepEqual(got.offsets, [0, 1, 2, 3, 4]);
        assert.deepEqual(got.means, [3.25, 9]);
      });

      test("a table of arrays gives them back, also after a restart", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          const text = "id,crp,day\na,1.5,2026-01-02\nb,,2026-01-03\n\u00e9,3.25,\n";
          await session.addFile("labs.csv", new Blob([text]));
          const labs = await session.readTable("labs.csv");
          const names = ["id", "crp", "day"];
          const given = await labs.arrays(names);
          const crp = given[1];
          if (crp?.kind !== "double") throw new Error("a column of doubles");
          const made = await session.tableFromArrays(given);
          const more = await made.set({
            dose: { ...crp, unit: "mg", sensitive: true },
            twice: { "*": [{ val: ["crp"] }, 2] },
          });
          const read = async () => {
            const cells = [];
            for (const table of [labs, made, more]) {
              const page = await table.page({ offset: 0, count: 3 }, { offset: 0, count: 3 });
              cells.push(page.columns.map((c) => c.cells));
            }
            const twice = (await more.arrays(["twice"]))[0];
            const [dose] = await more.columns(3, 1);
            const doubled = twice?.kind === "double" && [...twice.values].filter((_, i) => i !== 1);
            return { cells, doubled, dose: [dose?.unit, dose?.sensitive] };
          };
          const before = await read();
          await made.release();
          await r8.run("x = 1 # lost");
          const why = (error: Error) => error.message;
          const after = await more.arrays(["id", "crp"]);
          const code = {
            name: "arm",
            kind: "factor" as const,
            length: 1,
            values: new Int32Array([2]),
            valid: null,
            levels: ["a"],
            isOrdered: false,
          };
          const refused = await session.tableFromArrays([code]).then(() => "", why);
          const twiceNamed = await session.tableFromArrays([crp, crp]).then(() => "", why);
          const ids = after[0]?.kind === "character" && new TextDecoder().decode(after[0].values);
          const valid = after[1]?.valid && [...after[1].valid];
          return { before, ids, valid, refused, twiceNamed };
        });
        const [labs, made, more] = got.before.cells;
        assert.deepEqual([made, more], [labs, labs]);
        assert.deepEqual(got.before.doubled, [3, 6.5]);
        assert.deepEqual(got.before.dose, ["mg", true]);
        assert.deepEqual([got.ids, got.valid], ["ab\u00e9", [0b101]]);
        assert.match(got.refused, /^Row 1 of the column `arm` must hold the code of a level/);
        assert.match(got.twiceNamed, /Two columns are named `crp`/);
      });

      test("a table is changed, written, read, and named, also after a restart", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          await session.addFile("labs.csv", new Blob(["id,crp\na,1.5\nb,2\nc,3.25\n"]));
          const labs = await session.readTable("labs.csv");
          const high = await labs.filter({ ">": [{ val: ["crp"] }, 1.75] });
          const nine = {
            name: "crp",
            kind: "double" as const,
            length: 1,
            values: new Float64Array([9]),
            valid: null,
          };
          const written = await high.writeCells([1], { crp: nine });
          const renamed = await written.rename(["crp"], ["dose"]);
          const doses = await (await renamed.select(["dose", "id"])).drop(["id"]);
          const why = (error: Error) => error.message;
          const refused = [
            await written.rename(["crp"], ["a", "b"]).then(() => "", why),
            await written.rename(["crp", "id"], ["a", "a"]).then(() => "", why),
          ];
          const two = { crp: { val: ["crp"] }, twice: { "*": [{ val: ["crp"] }, 2] } };
          const wide = await written.set(two, { types: { crp: "double" } });
          const long = await (await wide.unpivot(["crp", "twice"], { namesTo: "of" })).sort(["id"]);
          const head = await long.slice({ offset: 1, count: 2 });
          const last = await long.slice({ offset: 0, count: 1 });
          const bound = await head.bindRows(last);
          await last.release();
          const once = await bound.deduplicate({ by: ["id"] });
          const pairs = await wide.pairwiseCor(["crp", "twice"], { coefficient: "spearman" });
          const sampled = await labs.sample(2);
          const ends = await labs.rowsAtExtremes(["crp"]);
          await renamed.write("high.r8d");
          await renamed.write("high.r8d", { overwrite: true });
          const told = await renamed.writeTable("high.csv", { descriptor: true });
          const line = r8.told(await session.bind("high", renamed));
          await r8.run("n = high |> summarize({n: n()})");
          const all = { offset: 0, count: 9 };
          const state = async () => ({
            files: (await session.files()).map((f) => f.name).sort(),
            names: (await session.values()).values.map((v) => v.name).sort(),
            doses: (await doses.page(all, all)).columns.map((c) => c.cells),
            again: (await (await session.read("high.r8d")).page(all, all)).columns.map((c) => c.cells),
            table: (await (await session.readTable("high.csv")).page(all, all)).columns.map((c) => c.cells),
            bound: (await (await session.table("high")).page(all, all)).columns.map((c) => c.cells),
            head: (await head.page(all, all)).columns.map((c) => c.cells),
            hash: await head.hash(),
            both: (await bound.page(all, all)).columns.map((c) => c.cells),
            once: (await once.page(all, all)).columns.map((c) => c.cells),
            every: (await bound.deduplicate()).rowCount,
            omitted: (await (await bound.omitMissing(["id"])).requireNonmissing()).rowCount,
            sampled: (await sampled.page(all, all)).columns.map((c) => c.cells),
            again_sampled: (await (await labs.sample(2, { seed: sampled.seed })).page(all, all)).columns.map(
              (c) => c.cells,
            ),
            ends: (await ends.page(all, all)).columns.map((c) => c.cells),
            counted: await labs.distributions(["id", "crp"], { subgroup: { ">": [{ val: ["crp"] }, 1.75] } }),
            pairs: (await pairs.page(all, all)).columns.map((c) => c.cells),
          });
          const before = await state();
          await renamed.release();
          await r8.run("x = 1 # lost");
          return { before, after: await state(), refused, told: told.length, line, dropped: r8.dropped };
        });
        const { before } = got;
        assert.deepEqual(before.files, ["high.csv", "high.csv.r8h", "high.r8d", "labs.csv"]);
        assert.deepEqual(before.names, ["high", "n"]);
        assert.equal(before.doses.length, 1);
        assert.deepEqual([before.again, before.table], [before.bound, before.bound]);
        assert.match(got.line, /^high: /);
        assert.deepEqual(before.head[0], ["b", "c"]);
        assert.equal(before.head.length, 3);
        assert.deepEqual(before.both[0], [...(before.head[0] ?? []), "b"]);
        assert.equal(before.sampled[0]?.length, 2);
        assert.deepEqual(before.again_sampled, before.sampled);
        assert.deepEqual(before.ends[0], ["a", "c"]);
        const [ids, crps] = before.counted.columns;
        assert(ids && "levels" in ids && crps && "bins" in crps);
        assert.deepEqual([before.counted.n_rows, before.counted.n_subgroup_rows, ids.levels], [3, 2, ["a", "b", "c"]]);
        assert.deepEqual([ids.all_rows.counts, ids.subgroup?.counts], [[1, 1, 1], [0, 1, 1]]);
        assert.equal(crps.subgroup?.counts.length, crps.bins.length);
        // The first row of each id, and then of each row that is equal in every column.
        assert.deepEqual([before.once[0], before.every], [["b", "c"], 3]);
        assert.equal(before.omitted, 3);
        assert.deepEqual(before.pairs.map((cells) => cells?.[0]), ["crp", "twice", "1", "2"]);
        assert.match(before.hash, /^sha256:[0-9a-f]{64}$/);
        assert.match(got.refused[0] ?? "", /^`to` holds another number of names than the 1 column/);
        assert.match(got.refused[1] ?? "", /^`to` names `a` twice\./);
        assert(got.told > 0);
        assert.deepEqual(got.after, before);
        assert.deepEqual(got.dropped, [[]]);
      });

      test("a statement that ends r8 leaves every name, output, and file as it was", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          const text = async (name: string) => (await session.readFile(name)).text();
          await session.addFile("labs.csv", new Blob(["id,crp\na,1\nb,2\n"]));
          await r8.run('old = read_table("labs.csv")\nold');
          await session.addFile("labs.csv", new Blob(["id,crp\nc,7\n"]));
          await r8.run('new = read_table("labs.csv")');
          await r8.run('old |> write_table("labs.csv", overwrite = true)');
          await r8.run('again = read_table("labs.csv")\nnew\nold');
          const before = [await session.values(), await text("labs.csv")];
          const given = await r8.run("a = 1\nb = 2 # lost");
          const after = [await session.values(), await text("labs.csv")];
          const pages = [];
          for (const output of [1, 2, 3, 4]) {
            const one = await session.page(output, { offset: 0, count: 5 }, { offset: 0, count: 1 });
            pages.push(one.kind === "table" ? one.columns[0]?.cells : r8.told(one));
          }
          return { before, after, pages, end: given.at(-1), told: r8.told(given.at(-1)), dropped: r8.dropped };
        });
        assert.deepEqual(got.after, got.before);
        assert.deepEqual(got.pages.slice(0, 3), [["a", "b"], ["c"], ["a", "b"]]);
        assert.match(String(got.pages[3]), /^This output was cleared/);
        const end = got.end as EndedDocument;
        assert.deepEqual([end.state, end.statement_index], ["lost", 0]);
        assert.match(got.told, /gave no value, and each name keeps its value\.\n/);
        assert.deepEqual(got.dropped, [[]]);
      });

      test("a name that is not restored is named, and nothing reads an earlier value", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          // A file that the page can read once, as one that the user deletes afterwards.
          const gone = new Blob(["id,crp\nz,9.25\n"]);
          await session.addFile("a.csv", new Blob(["id,crp\na,1\n"]));
          // A block of two arguments is one statement with two places in r8's log.
          await r8.run("args {\n  low: integer = 1,\n  high: integer = 2,\n}");
          await r8.run('labs = read_table("a.csv")\nkept = labs\nn = 1');
          await session.addFile("a.csv", gone);
          await r8.run('labs = read_table("a.csv")\nlabs |> write_table("b.csv")');
          await r8.run('copy = read_table("b.csv")\nn = 2');
          const whole = Worker.prototype.postMessage;
          Worker.prototype.postMessage = function (question) {
            const isGone = question.content?.size === gone.size;
            whole.call(this, isGone ? { ...question, content: null } : question);
          };
          const given = await r8.run("x = 1 # lost");
          Worker.prototype.postMessage = whole;
          const { values } = await session.values();
          const files = (await session.files()).map((f) => f.name);
          // The next restart restores no earlier value of the name either.
          await r8.run("x = 1 # lost");
          const again = (await session.values()).values.map((v) => v.name);
          const read = r8.told((await r8.run("labs")).find((d) => d.kind === "error"));
          const told = r8.told(given.at(-1));
          return { told, values: values.map((v) => v.name), files, again, read };
        });
        assert.match(got.told, /The values of `labs` and `copy` were lost\.\n/);
        assert.deepEqual(got.values.sort(), ["high", "kept", "low", "n"]);
        assert.deepEqual(got.again.sort(), ["high", "kept", "low", "n"]);
        assert.match(got.read, /`labs`/);
        assert.deepEqual(got.files, []);
      });

      test("a restart gives the arguments of a script their values again", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          const take = () => {};
          const script = "args {\n  low: integer = 1,\n  high: integer = 2,\n}\nboth = low + high";
          await session.run(script, take, { low: "5" });
          await r8.run("x = 1 # lost");
          const again = r8.told((await r8.run("both")).find((d) => d.kind === "value"));
          await session.run(script, take);
          const defaults = r8.told((await r8.run("both")).find((d) => d.kind === "value"));
          return { again, defaults };
        });
        assert.deepEqual(got, { again: "7", defaults: "3" });
      });

      test("a drawn table numbers the rows of each page as r8 does", async () => {
        await open(page, served.address, "/worker.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          const script = "/view.js";
          const { drawDocument } = (await import(script)) as typeof import("../src/view.ts");
          const rows = Array.from({ length: 120 }, (_, i) => i + 1);
          await session.addFile("n.csv", new Blob([`n\n${rows.join("\n")}\n`]));
          const given = await r8.run('read_table("n.csv")');
          const table = given.find((d) => d.kind === "table");
          const drawn = table && drawDocument(table, { turn: (...of) => session.page(...of) });
          if (!drawn) return null;
          document.body.append(drawn);
          const first = () => {
            const row = [...(drawn.querySelector("tbody tr")?.children ?? [])];
            return row.map((c) => c.textContent);
          };
          const firsts = [first()];
          for (const label of ["Rows after", "Rows after", "Rows before"]) {
            const before = String(first());
            const buttons = [...drawn.querySelectorAll("button")];
            buttons.find((b) => b.textContent === label)?.click();
            while (String(first()) === before) await new Promise((done) => setTimeout(done, 5));
            firsts.push(first());
          }
          drawn.remove();
          await r8.run('read_table("n.csv") |> filter(n < 3)');
          const small = r8.given.find((d) => d.kind === "table");
          const whole = small && drawDocument(small, { turn: (...of) => session.page(...of) });
          const [column] = small?.columns ?? [];
          const many = small && column && { ...small, columns: [{ ...column, missing: 14500 }] };
          const missing = many && drawDocument(many)?.querySelector("thead .r8-role-missing");
          // A `Table` is no output: a page of it names none that `release()` could take.
          const all = await session.readTable("n.csv");
          const part = await all.page({ offset: 0, count: 5 }, { offset: 0, count: 1 });
          const ofTable = drawDocument(part, { turn: (...of) => session.page(...of) });
          return {
            firsts,
            buttons: whole?.querySelectorAll("button").length,
            missing: missing?.textContent,
            named: "output_id" in part,
            ofTable: ["tbody tr", "button"].map((of) => ofTable?.querySelectorAll(of).length),
          };
        });
        assert.equal(got?.named, false);
        assert.deepEqual(got?.ofTable, [5, 0]);
        assert.deepEqual(got?.firsts, [["1", "1"], ["51", "51"], ["101", "101"], ["51", "51"]]);
        assert.equal(got?.buttons, 0);
        assert.equal(got?.missing, "14,500 missing");
      });

      test("a table has plots after the command, which a restart keeps", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          await session.addFile("labs.csv", new Blob(["crp\n1\n2\n2\n"]));
          await r8.run('labs = read_table("labs.csv")');
          const plot = async () => {
            const table = (await r8.run("labs")).find((d) => d.kind === "table");
            return table?.kind === "table" ? table.columns[0]?.plot : null;
          };
          const before = await plot();
          await r8.run(":distributions on");
          await r8.run(":distributions");
          const on = await plot();
          await r8.run("x = 1 # lost");
          return { before, on, after: await plot() };
        });
        assert.equal(got.before, undefined);
        assert.match(got.on?.[1] ?? "", /█/);
        assert.deepEqual(got.after, got.on);
      });

      test("a session that started over keeps its tables, and a restart restores no name from before", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          await session.addFile("labs.csv", new Blob(["id,crp\na,1\nb,2\n"]));
          await r8.run('labs = read_table("labs.csv")\nn = 1\nlabs\nlabs |> write_table("copy.csv")');
          const held = await session.table("labs");
          await r8.run(":distributions on");
          const refused = await r8.run(":reset");
          const reset = (await r8.run(":reset"))[0];
          await session.addFile("labs.csv", new Blob(["id,crp\nc,7\n"]));
          await r8.run('high = read_table("copy.csv")\nlabs = read_table("labs.csv")\nlabs\nm = 2');
          const state = async () => {
            const cells = [];
            for (const output of [1, 2]) {
              const one = await session.page(output, { offset: 0, count: 5 }, { offset: 0, count: 2 });
              if (one.kind !== "table") throw new Error(r8.told(one));
              cells.push(one.columns.map((c) => [c.cells, c.plot]));
            }
            const { values } = await session.values();
            return { cells, values, held: (await held.columns()).length };
          };
          const before = await state();
          const end = (await r8.run("x = 1 # lost")).at(-1);
          return { refused, reset, before, after: await state(), told: r8.told(end), dropped: r8.dropped };
        });
        assert.equal(got.refused[0]?.kind === "message" && got.refused[0].severity, "error");
        assert.equal(got.reset?.kind === "message" && got.reset.is_reset, true);
        assert.deepEqual(got.before.values.map((v) => v.name).sort(), ["high", "labs", "m"]);
        assert.deepEqual(got.before.cells.map(([id]) => id), [[["a", "b"], undefined], [["c"], undefined]]);
        assert.equal(got.before.held, 2);
        assert.deepEqual(got.after, got.before);
        assert.match(got.told, /each name keeps its value/);
        assert.deepEqual(got.dropped, [[]]);
      });

      test("a removed name stays removed after a restart, also where its value is lost", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          const gone = new Blob(["crp\n9.25\n"]);
          const names = async () => (await session.values()).values.map((v) => v.name).sort();
          await r8.run("a = 1\nb = 2\nremove(a)");
          await r8.run("x = 1 # lost");
          const whole = await names();
          await session.addFile("a.csv", gone);
          await r8.run('labs = read_table("a.csv")\nhigh = 1\nremove(labs, high)\nb = 3');
          const post = Worker.prototype.postMessage;
          Worker.prototype.postMessage = function (question) {
            const isGone = question.content?.size === gone.size;
            post.call(this, isGone ? { ...question, content: null } : question);
          };
          const end = (await r8.run("x = 1 # lost")).at(-1);
          Worker.prototype.postMessage = post;
          const once = await names();
          await r8.run("x = 1 # lost");
          return { whole, once, again: await names(), told: r8.told(end) };
        });
        assert.deepEqual([got.whole, got.once, got.again], [["b"], ["b"], ["b"]]);
        assert.doesNotMatch(got.told, /labs|high/);
      });

      test("a removed file leaves its table, which a restart reads again", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          await session.addFile("labs.csv", new Blob(["crp\n1\n2\n"]));
          await r8.run('labs = read_table("labs.csv")');
          await session.removeFile("labs.csv");
          const state = async () => {
            const files = (await session.files()).map((f) => f.name);
            return [files, (await session.values()).values.map((v) => v.name)];
          };
          const before = await state();
          await r8.run("x = 1 # lost");
          const again = await session.removeFile("labs.csv").then(() => "removed", () => "refused");
          return { before, after: await state(), again, dropped: r8.dropped };
        });
        assert.deepEqual(got.before, [[], ["labs"]]);
        assert.deepEqual(got.after, got.before);
        assert.equal(got.again, "refused");
        assert.deepEqual(got.dropped, [[]]);
      });

      test("a written file is read once from r8, and goes with its removal", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          await session.addFile("labs.csv", new Blob(["crp\n1\n2\n"]));
          const labs = await session.readTable("labs.csv");
          const text = async (name: string) => (await session.readFile(name)).text();
          const names = async () => (await session.files()).map((f) => f.name).sort();
          const asked: string[] = [];
          const { postMessage } = Worker.prototype;
          Worker.prototype.postMessage = function (this: Worker, ...given: [unknown]) {
            const { ask, name } = given[0] as { ask: string; name?: string };
            // The page itself asks for the files, at a time of its own.
            if (ask !== "files") asked.push(`${ask} ${name ?? ""}`);
            return postMessage.apply(this, given);
          };
          await labs.writeTable("out.csv");
          const out = await text("out.csv");
          await session.removeFile("out.csv");
          const once = asked.splice(0);
          // A later statement reads the file, and another writes it anew.
          await labs.writeTable("kept.csv");
          await r8.run('kept = read_table("kept.csv")');
          await session.removeFile("kept.csv");
          await labs.writeTable("two.csv");
          await r8.run('read_table("labs.csv") |> filter(crp > 1) |> write_table("two.csv", overwrite = true)');
          const two = await text("two.csv");
          asked.splice(0);
          await r8.run("x = 1 # lost");
          const again = asked.filter((a) => a.startsWith("write"));
          Worker.prototype.postMessage = postMessage;
          const kept = (await session.table("kept")).rowCount;
          return { out, once, two, again, kept, files: await names(), after: await text("two.csv") };
        });
        assert.equal(got.out, "crp\n1\n2\n");
        assert.deepEqual(got.once, ["call write_table", "read out.csv", "remove out.csv"]);
        assert.equal(got.two, "crp\n2\n");
        assert.deepEqual(got.again, ["write labs.csv", "write kept.csv", "write two.csv"]);
        assert.equal(got.kept, 2);
        assert.deepEqual([got.files, got.after], [["labs.csv", "two.csv"], got.two]);
        assert.deepEqual(await page.evaluate(() => r8.dropped), [[]]);
      });

      test("a file of texts gets the levels of its factors, which a restart keeps", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          await session.addFile("t.csv", new Blob(["site,n\nmid,1\nlow,2\n,3\n"]));
          await r8.run('read_table("t.csv") |> write_table("made.parquet")');
          const file = await session.readFile("made.parquet");
          await session.removeFile("made.parquet");
          const names = async () => (await session.files()).map((f) => f.name).sort();
          const why = (error: Error) => error.message;
          const few = { levels: { site: { levels: ["mid"] } } };
          const refused = await session.addFile("t.parquet", file, few).then(() => "", why);
          const left = await names();
          const levels = { site: { levels: ["low", "mid", "high"], isOrdered: true } };
          await session.addFile("t.parquet", file, { levels });
          const added = await names();
          await r8.run('t = read_table("t.parquet", descriptor = "t.parquet.r8h")');
          const before = await session.levels("t");
          await r8.run("x = 1 # lost");
          const after = await session.levels("t");
          const again = await names();
          await session.removeFile("t.parquet");
          return { refused, left, levels, added, before, after, again, last: await names() };
        });
        assert.match(got.refused, /^The column `site` of `t\.parquet` holds "low", which is none/);
        assert.deepEqual(got.left, ["t.csv"]);
        assert.deepEqual(got.added, ["t.csv", "t.parquet", "t.parquet.r8h"]);
        assert.deepEqual([got.before, got.after], [got.levels, got.levels]);
        assert.deepEqual([got.again, got.last], [got.added, ["t.csv"]]);
        assert.deepEqual(await page.evaluate(() => r8.dropped), [[]]);
      });

      test("a file of texts opens with the levels of its factors, which a restart keeps", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          await session.addFile("t.csv", new Blob(["site,n\nmid,1\nlow,2\n,3\n"]));
          const site = { levels: ["low", "mid", "high"], isOrdered: true };
          const few = session.readTable("t.csv", { levels: { site: { levels: ["mid"] } } });
          const refused = await few.then(() => "", (error: Error) => error.message);
          const table = await session.readTable("t.csv", { levels: { site } });
          const state = async () => {
            const [made] = await table.arrays(["site"]);
            if (made?.kind !== "factor") throw new Error("no factor");
            return { levels: made.levels, isOrdered: made.isOrdered, codes: [...made.values] };
          };
          const before = await state();
          await r8.run("x = 1 # lost");
          const files = (await session.files()).map((f) => f.name);
          return { refused, before, after: await state(), files };
        });
        assert.match(got.refused, /^The column `site` of `t\.csv` holds "low", which is none/);
        assert.deepEqual(got.before.levels, ["low", "mid", "high"]);
        assert.equal(got.before.isOrdered, true);
        assert.deepEqual(got.before.codes.slice(0, 2), [1, 0]);
        assert.deepEqual(got.after, got.before);
        assert.deepEqual(got.files, ["t.csv"]);
      });

      test("a file opens with the columns named and the rows chosen, and lists those that do not read", async () => {
        await open(page, served.address, "/worker.js");
        const place = "../../rust/crates/rtemis-r8-io/tests/fixtures/arrow_unread.parquet";
        const bytes = [...readFileSync(new URL(place, import.meta.url))];
        const got = await page.evaluate(async (bytes) => {
          const { session } = r8;
          await session.addFile("nested.parquet", new Blob([new Uint8Array(bytes)]));
          const unread = await session.unreadColumns("nested.parquet");
          const whole = session.readTable("nested.parquet");
          const refused = await whole.then(() => "", (error: Error) => error.message);
          const table = await session.readTable("nested.parquet", { columns: ["x", "id"] });
          await session.addFile("ages.csv", new Blob(["id,age\na,41\nb,70\nc,\n"]));
          await r8.run('read_table("ages.csv") |> write_table("ages.parquet")');
          const old: unknown[] = [];
          const filter = { "??": [{ ">": [{ val: ["age"] }, 60] }, false] };
          for (const file of ["ages.csv", "ages.parquet"]) {
            const some = await session.readTable(file, { columns: ["id"], filter });
            const [ids] = await some.arrays(["id"]);
            old.push([some.rowCount, (await some.columns()).length, String(ids?.values?.[0])]);
          }
          const names = (await table.columns()).map((c) => c.name);
          return { unread, refused, rows: table.rowCount, names, old };
        }, bytes);
        assert.deepEqual(got.old, [[1, 1, "98"], [1, 1, "98"]]);
        assert.deepEqual(got.unread.map((c) => c.name), ["s", "l", "ts"]);
        assert.equal(got.unread[0]?.reason, "lists or records");
        assert.match(got.refused, /holds 3 columns that R8 does not read/);
        assert.deepEqual([got.rows, got.names], [2, ["x", "id"]]);
      });

      test("a stop ends the statement, and the session goes on", async () => {
        await open(page, served.address, "/worker.js");
        const got = await page.evaluate(async () => {
          const rows = Array.from({ length: 1_500_000 }, (_, i) => `p${i},${i % 40}`);
          await r8.session.addFile("long.csv", new Blob([`id,crp\n${rows.join("\n")}\n`]));
          await r8.run("a = 1");
          const run = r8.run('long = read_table("long.csv")');
          await new Promise((done) => setTimeout(done, 60));
          const from = performance.now();
          r8.session.interrupt();
          const end = (await run).at(-1);
          const took = performance.now() - from;
          return { end, took, told: r8.told(end), values: await r8.session.values(), restarts: r8.dropped.length };
        });
        assert.equal((got.end as EndedDocument).state, "interrupted");
        assert.match(got.told, /^The statement was stopped\. It gave no value, and each name keeps/);
        assert.deepEqual(got.values.values.map((v) => v.line), ["integer, 1"]);
        assert.equal(got.restarts, isShared ? 0 : 1);
        if (isShared) assert.ok(got.took < 1000, `${got.took} ms`);
      });

      test("the tables of a page stay where r8 starts again", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          await session.addFile("labs.csv", new Blob(["id,crp\na,1\nb,2\nc,9\nd,\n"]));
          const labs = await session.readTable("labs.csv");
          const high = await labs.filter({ "??": [{ ">": [{ val: ["crp"] }, 1] }, false] });
          const mean = await high.summarize({ mean: { mean: [{ val: ["crp"] }] } });
          await r8.run('x = read_table("labs.csv")\ny = x |> filter(crp > 5 ?? false)');
          const [first, lost] = [await session.table("x"), await session.table("y")];
          const ofLost = await lost.filter({ ">": [{ val: ["crp"] }, 1] });
          await r8.run("x = 3");
          await labs.release();
          const told = (call: Promise<unknown>) => call.then(() => "", (e: Error) => e.message);
          const cells = async () => {
            const given = [];
            for (const table of [high, mean, first]) {
              const [one] = await table.arrays([table === mean ? "mean" : "crp"]);
              const { values, valid } = one ?? {};
              given.push([table.rowCount, [...(values ?? [])].map(String), valid && [...valid]]);
            }
            return given;
          };
          const before = await cells();
          // The statement of `y` fails when it runs again.
          const post = Worker.prototype.postMessage;
          Worker.prototype.postMessage = function (question) {
            const isLost = question.text?.startsWith("y =");
            post.call(this, isLost ? { ...question, text: "y = none" } : question);
          };
          const ended = await told(session.readTable("# lost"));
          Worker.prototype.postMessage = post;
          const after = await cells();
          await r8.run("b = 2 # lost");
          return {
            before,
            after,
            again: await cells(),
            ended,
            gone: [await told(labs.columns()), await told(lost.columns()), await told(ofLost.columns())],
            values: (await session.values()).values.map((v) => v.name),
          };
        });
        assert.deepEqual(got.before.map(([rows]) => rows), [2, 1, 4]);
        assert.deepEqual(got.after, got.before);
        assert.deepEqual(got.again, got.before);
        assert.match(got.ended, /^r8 stopped during this call/);
        for (const told of got.gone) assert.match(told, /^r8 no longer holds this table/);
        assert.deepEqual(got.values, ["x"]);
      });

      test("a stop ends a call over a table, whose tables stay", async () => {
        await open(page, served.address, "/worker.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          const rows = Array.from({ length: 1_500_000 }, (_, i) => `p${i},${i % 40}`);
          await session.addFile("long.csv", new Blob([`id,crp\n${rows.join("\n")}\n`]));
          await session.addFile("labs.csv", new Blob(["id,crp\na,1\nb,2\n"]));
          const labs = await session.readTable("labs.csv");
          const call = session.readTable("long.csv").catch((e: Error) => [e.name, e.message]);
          await new Promise((done) => setTimeout(done, 60));
          session.interrupt();
          const told = await call;
          const [ids] = await labs.arrays(["id"]);
          return { told, cells: [...(ids?.values ?? [])].map(String), restarts: r8.dropped.length };
        });
        const expected = ["InterruptedError", "This call was stopped before it gave an answer.\n  Suggestion: make the call again"];
        assert.deepEqual(got.told, expected);
        assert.deepEqual(got.cells, ["97", "98"]);
        assert.equal(got.restarts, isShared ? 0 : 1);
      });

      test("a stop ends the first run or call that waits, and it does not start", async () => {
        await open(page, served.address, "/worker.js");
        const got = await page.evaluate(async () => {
          const { session } = r8;
          await session.addFile("labs.csv", new Blob(["id,crp\na,1\nb,2\n"]));
          // With nothing to stop, the next statement runs.
          session.interrupt();
          await r8.run("a = 1");
          const before = session.values();
          const given: OutputDocument[][] = [[], []];
          const runs = ["a = 2", "b = 3"].map((text, i) => session.run(text, (d) => given[i]?.push(d)));
          session.interrupt();
          session.interrupt();
          await Promise.all([before, ...runs]);
          const [first, second] = given.map((run) => run.at(-1));
          const values = session.values();
          const call = session.readTable("labs.csv").catch((e: Error) => e.name);
          session.interrupt();
          const { rowCount } = await session.readTable("labs.csv");
          return {
            first,
            told: r8.told(first),
            second,
            lines: (await values).values.map((v) => `${v.name}: ${v.line}`),
            call: await call,
            rowCount,
            restarts: r8.dropped.length,
          };
        });
        assert.equal((got.first as EndedDocument).state, "interrupted");
        assert.match(got.told, /^The statement was stopped\. It gave no value, and each name keeps/);
        assert.equal((got.second as EndedDocument).state, "value");
        assert.deepEqual(got.lines.sort(), ["a: integer, 1", "b: integer, 3"]);
        assert.deepEqual([got.call, got.rowCount, got.restarts], ["InterruptedError", 2, 0]);
      });

      test("a stop while the session is restored names what is left out", async () => {
        await open(page, served.address, "/lost.js");
        const got = await page.evaluate(async () => {
          const rows = Array.from({ length: 1_500_000 }, (_, i) => `p${i},${i % 40}`);
          await r8.session.addFile("long.csv", new Blob([`id,crp\n${rows.join("\n")}\n`]));
          await r8.run('a = 1\nlong = read_table("long.csv")\nb = 2');
          // Within the read, which starts once the module is loaded and the file is written.
          let starts = 0;
          const told = Worker.prototype.postMessage;
          Worker.prototype.postMessage = function (question) {
            told.call(this, question);
            if (question.text?.startsWith("long =") && ++starts === 1) {
              setTimeout(() => r8.session.interrupt(), 60);
            }
          };
          const end = (await r8.run("x = 1 # lost")).at(-1);
          Worker.prototype.postMessage = told;
          return { end, told: r8.told(end), values: await r8.session.values(), dropped: r8.dropped };
        });
        assert.equal((got.end as EndedDocument).state, "lost");
        assert.match(got.told, /The values of `long` and `b` were lost\./);
        assert.deepEqual(got.values.values.map((v) => v.name), ["a"]);
        assert.deepEqual(got.dropped, [['long = read_table("long.csv")', "b = 2"]]);
      });

      test("the page asks no other server, and reports no error", () => {
        const other = asked.filter((u) => !u.startsWith(served.address) && !u.startsWith("blob:"));
        assert.deepEqual(other, []);
        // WebKit reports the read that is refused, of the file that changed, on Linux without its address.
        const refused = /WebKitBlobResource|blob:|^Failed to load resource\s*$/;
        const others = errors.filter((e) => name !== "webkit" || !refused.test(e));
        assert.deepEqual(others, []);
      });
    });
  }
}

