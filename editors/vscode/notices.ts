// Gives the licenses and the notices of packages of the lock file. `node notices.ts` prints
// those of the packages that the extension holds: all but the ones of development.

import { readdirSync, readFileSync } from "node:fs";

const lock = JSON.parse(readFileSync("package-lock.json", "utf8")) as {
  packages: Record<string, { dev?: boolean }>;
};

/** The texts of the packages whose folder, such as `node_modules/echarts`, `isHeld` admits. */
export function noticesOf(isHeld: (folder: string) => boolean): string {
  const notices: string[] = [];
  for (const [folder, { dev }] of Object.entries(lock.packages)) {
    if (folder === "" || dev || !isHeld(folder)) {
      continue;
    }
    const files = readdirSync(folder, { recursive: true, encoding: "utf8" }).filter((file) =>
      /^(licenses\/)?(licen[cs]e|copyright|notice|thirdpartynotice)[^/]*(?<!\.js)$/i.test(file),
    );
    const texts = files.filter((file) => file !== "licenses");
    if (!texts.some((file) => /licen[cs]e/i.test(file))) {
      throw new Error(`${folder} has no license file, which what holds the package must hold.`);
    }
    for (const file of texts.sort()) {
      const text = readFileSync(`${folder}/${file}`, "utf8").trim();
      notices.push(`==> ${folder.replace("node_modules/", "")}/${file} <==\n\n${text}\n`);
    }
  }
  return notices.join("\n");
}

if (import.meta.filename === process.argv[1]) {
  console.log(noticesOf(() => true));
}
