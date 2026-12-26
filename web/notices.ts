/**
 * Prints the licenses and the notices of what the module holds: the Rust crates that are
 * compiled into it, and the libraries of Emscripten that it links. `just module` writes
 * them beside the module, with the notices of Rust's standard library, which Rust ships
 * as one page. `node notices.ts <folder of Emscripten>`.
 */

import { execFileSync } from "node:child_process";
import { existsSync, readdirSync, readFileSync } from "node:fs";
import { dirname, join } from "node:path";

type Package = { name: string; version: string; license: string | null; manifest_path: string };

/** The licenses of Emscripten and of its libraries that the module links. */
const LIBRARIES = [
  "LICENSE",
  "system/lib/libc/musl/COPYRIGHT",
  "system/lib/compiler-rt/LICENSE.TXT",
  "system/lib/libcxx/LICENSE.TXT",
  "system/lib/libcxxabi/LICENSE.TXT",
  "system/lib/libunwind/LICENSE.TXT",
];

const METADATA = ["metadata", "--locked", "--format-version", "1", "--features", "rtemis-r8-web/zstd"];

const cargo = (...given: string[]) =>
  execFileSync("cargo", given, {
    cwd: join(import.meta.dirname, "../rust"),
    encoding: "utf8",
    maxBuffer: 1 << 28,
  });

/** The crates of the module, each as `name version`, without those that only build it. */
const compiled = new Set(
  cargo(
    ...["tree", "--locked", "--package", "rtemis-r8-web", "--features", "zstd"],
    ...["--target", "wasm32-unknown-emscripten", "--edges", "normal,no-proc-macro"],
    ...["--prefix", "none", "--format", "{p}"],
  )
    .split("\n")
    .flatMap((line) => line.match(/^(\S+) v(\S+)/)?.slice(1, 3).join(" ") ?? []),
);
const { packages } = JSON.parse(cargo(...METADATA)) as {
  packages: Package[];
};

/** The crates of r8, whose license is the repository's. */
const own = /^rtemis-r8/;

/** Each text, with the names of what it covers. */
const texts = new Map<string, string[]>();
function add(name: string, file: string): void {
  const text = readFileSync(file, "utf8").trim();
  texts.set(text, [...(texts.get(text) ?? []), name]);
}

for (const { name, version, license, manifest_path } of packages) {
  if (own.test(name) || !compiled.delete(`${name} ${version}`)) continue;
  const folder = dirname(manifest_path);
  const files = readdirSync(folder).filter((f) => /^(licen[cs]e|copying|copyright|notice|unlicense)/i.test(f));
  // The C code of zstd states its license in its own folder.
  if (existsSync(join(folder, "zstd/LICENSE"))) files.push("zstd/LICENSE");
  for (const file of files) add(`${name} ${version} (${license}), ${file}`, join(folder, file));
  if (files.length === 0) throw new Error(`${name} ${version} has no license file.`);
}
const unread = [...compiled].filter((crate) => !own.test(crate));
if (unread.length > 0) throw new Error(`cargo metadata lacks ${unread.join(", ")}.`);
const [emscripten = ""] = process.argv.slice(2);
for (const file of LIBRARIES) add(`Emscripten, ${file}`, join(emscripten, file));
for (const [text, names] of texts) console.log(`==> ${names.join("\n    ")} <==\n\n${text}\n`);
