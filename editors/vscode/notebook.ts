// Builds the scripts that Jupyter runs into the crate of the shell, whose program sends the
// first and installs the second: `node notebook.ts`. `charts.js.gz` draws the charts of a
// notebook, with the licenses of the packages in it, and `viewer.js` is the extension of
// JupyterLab that shows tables. The Python package installs that one as well, from the folder
// `python/jupyter`. With `--check`, it fails where the repository holds another script than these
// sources and this lock file give.

import { createHash } from "node:crypto";
import { mkdirSync, readdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { gunzipSync, gzipSync } from "node:zlib";
import { build } from "esbuild";
import { noticesOf } from "./notices.ts";

const FOLDER = "../../rust/crates/rtemis-r8-shell/src";
const EXTENSION = "../../python/jupyter/data/share/jupyter/labextensions/@rtemis/r8-viewer";

/** The script of `entry` with what it imports, after the licenses of the packages in it. */
async function scriptOf(entry: string, define: Record<string, string> = {}): Promise<string> {
  const { outputFiles, metafile } = await build({
    entryPoints: [entry],
    bundle: true,
    minify: true,
    platform: "browser",
    target: "es2022",
    format: "iife",
    legalComments: "none",
    define,
    metafile: true,
    write: false,
  });
  const [outputs] = Object.values(metafile.outputs);
  const held = Object.entries(outputs?.inputs ?? {}).flatMap(([file, { bytesInOutput }]) =>
    bytesInOutput > 0 ? [file] : [],
  );
  const text = outputFiles[0]?.text ?? "";
  if (!held.some((file) => file.startsWith("node_modules/"))) {
    return text;
  }
  const notices = noticesOf((folder) => held.some((file) => file.startsWith(`${folder}/`)));
  return `/*!\n${notices.replaceAll("*/", "* /")}*/\n${text}`;
}

const page = await scriptOf("src/table/page/page.ts");
const viewer = await scriptOf("src/table/jupyter/viewer.ts", { PAGE: JSON.stringify(page) });
// A browser keeps a script by its name, so another script has another name.
const entry = `remoteEntry.${createHash("sha256").update(viewer).digest("hex").slice(0, 16)}.js`;
const about = {
  name: "@rtemis/r8-viewer",
  // The version of what the viewer and a session of Python tell each other.
  version: "1.0.0",
  jupyterlab: { extension: true, _build: { load: `static/${entry}`, extension: "./extension" } },
};
const scripts = {
  [`${FOLDER}/charts.js.gz`]: await scriptOf("src/chart/notebook/page.ts"),
  [`${FOLDER}/viewer.js`]: viewer,
  [`${EXTENSION}/static/${entry}`]: viewer,
  [`${EXTENSION}/package.json`]: `${JSON.stringify(about, null, 2)}\n`,
};
const isCheck = process.argv.includes("--check");
if (!isCheck) {
  rmSync(EXTENSION, { recursive: true, force: true });
  mkdirSync(`${EXTENSION}/static`, { recursive: true });
}
const held = readdirSync(`${EXTENSION}/static`);
for (const [place, script] of Object.entries(scripts)) {
  const isPacked = place.endsWith(".gz");
  if (place.endsWith(entry) && isCheck && !held.includes(entry)) {
    console.error(`${EXTENSION} holds an earlier viewer. Run \`just notebook\`, and commit it.`);
    process.exitCode = 1;
  } else if (!isCheck) {
    writeFileSync(place, isPacked ? gzipSync(script, { level: 9 }) : script);
  } else if ((isPacked ? gunzipSync(readFileSync(place)) : readFileSync(place)).toString() !== script) {
    console.error(`${place} is not what the sources give. Run \`just notebook\`, and commit it.`);
    process.exitCode = 1;
  }
}
