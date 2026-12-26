// Builds the script that draws the charts of a notebook, with the licenses of the packages in
// it, into the crate of the shell, whose kernel sends it: `node notebook.ts`. With `--check`,
// it fails where the crate holds another script than these sources and this lock file give.

import { readFileSync, writeFileSync } from "node:fs";
import { gunzipSync, gzipSync } from "node:zlib";
import { build } from "esbuild";
import { noticesOf } from "./notices.ts";

const PLACE = "../../rust/crates/rtemis-r8-shell/src/kernel/charts.js.gz";

const { outputFiles, metafile } = await build({
  entryPoints: ["src/chart/notebook/page.ts"],
  bundle: true,
  minify: true,
  platform: "browser",
  target: "es2022",
  format: "iife",
  legalComments: "none",
  metafile: true,
  write: false,
});
const [outputs] = Object.values(metafile.outputs);
const held = Object.entries(outputs?.inputs ?? {}).flatMap(([file, { bytesInOutput }]) =>
  bytesInOutput > 0 ? [file] : [],
);
const notices = noticesOf((folder) => held.some((file) => file.startsWith(`${folder}/`)));
const script = `/*!\n${notices.replaceAll("*/", "* /")}*/\n${outputFiles[0]?.text}`;

if (process.argv.includes("--check")) {
  if (gunzipSync(readFileSync(PLACE)).toString() !== script) {
    console.error(`${PLACE} is not what the sources give. Run \`just notebook\`, and commit it.`);
    process.exit(1);
  }
} else {
  writeFileSync(PLACE, gzipSync(script, { level: 9 }));
}
