// Prints the licenses and the notices of the packages that the extension holds: those of the
// lock file but the ones of development.

import { readdirSync, readFileSync } from "node:fs";

const lock = JSON.parse(readFileSync("package-lock.json", "utf8")) as {
  packages: Record<string, { dev?: boolean }>;
};
for (const [folder, { dev }] of Object.entries(lock.packages)) {
  if (folder === "" || dev) {
    continue;
  }
  const files = readdirSync(folder, { recursive: true, encoding: "utf8" }).filter((file) =>
    /^(licenses\/)?(licen[cs]e|copyright|notice|thirdpartynotice)[^/]*(?<!\.js)$/i.test(file),
  );
  const texts = files.filter((file) => file !== "licenses");
  if (!texts.some((file) => /licen[cs]e/i.test(file))) {
    throw new Error(`${folder} has no license file, which the extension must hold.`);
  }
  for (const file of texts.sort()) {
    const text = readFileSync(`${folder}/${file}`, "utf8").trim();
    console.log(`==> ${folder.replace("node_modules/", "")}/${file} <==\n\n${text}\n`);
  }
}
