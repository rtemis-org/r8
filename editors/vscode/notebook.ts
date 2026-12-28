// Builds the scripts that Jupyter runs into the crate of the shell, whose program sends the
// first and installs the second: `node notebook.ts`. `charts.js.gz` draws the charts of a
// notebook, with the licenses of the packages in it, and `viewer.js` is the extension of
// JupyterLab that shows tables. With `--check`, it fails where the crate holds another script
// than these sources and this lock file give.

import { readFileSync, writeFileSync } from "node:fs";
import { gunzipSync, gzipSync } from "node:zlib";
import { build } from "esbuild";
import { noticesOf } from "./notices.ts";

const FOLDER = "../../rust/crates/rtemis-r8-shell/src";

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
const scripts = {
  "charts.js.gz": await scriptOf("src/chart/notebook/page.ts"),
  "viewer.js": await scriptOf("src/table/jupyter/viewer.ts", { PAGE: JSON.stringify(page) }),
};
for (const [name, script] of Object.entries(scripts)) {
  const place = `${FOLDER}/${name}`;
  const isPacked = name.endsWith(".gz");
  if (!process.argv.includes("--check")) {
    writeFileSync(place, isPacked ? gzipSync(script, { level: 9 }) : script);
  } else if ((isPacked ? gunzipSync(readFileSync(place)) : readFileSync(place)).toString() !== script) {
    console.error(`${place} is not what the sources give. Run \`just notebook\`, and commit it.`);
    process.exitCode = 1;
  }
}
