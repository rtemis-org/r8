// The text of statements as r8's prompt takes it from an editor.

import * as path from "node:path";

/** The key F20, which clears the line at r8's prompt and goes back from the system's
 * shell, and stops no statement that runs. */
const CLEAR = "\x1b[57383u";

/** Why the extension cannot run `program`, which answers `--version` with `told`: it is
 * another program, such as Android's `r8`, or an r8 without the key F20, which would run
 * a script's statements in the system's shell. */
export function faultOfVersion(program: string, told: string): string | undefined {
  const [, major, minor] = /^r8 (\d+)\.(\d+)\.\d+/.exec(told) ?? [];
  if (major === undefined) {
    return `\`${program}\` is another program than r8. Write the full path of r8 in the setting \`r8.path\`.`;
  }
  return Number(major) === 0 && Number(minor) < 8
    ? `r8 must be version 0.8.0 or later, not ${told.trim().slice(3)}. Update \`${program}\`.`
    : undefined;
}

/** `text` where r8's prompt runs it as statements, nothing where it is empty, or why it
 * cannot be sent. A text that begins with `;`, `:`, or `?` is a command of the prompt,
 * `;` one of the system's shell, which no script holds. A control character could end
 * the paste, and what follows would be keys. */
export function runnable(text: string): string | { fault?: string } {
  const all = text.replace(/\r\n?/g, "\n");
  const lines = all.trim();
  if (lines === "") {
    return {};
  }
  const command = /^[;:?]/.exec(lines)?.[0];
  if (command !== undefined) {
    return {
      fault: `A script must hold statements alone, and this text begins with \`${command}\`, as a command of the terminal does. Type the command in r8's terminal. Nothing was run.`,
    };
  }
  const control = /[\x00-\x08\x0b-\x1f\x7f-\x9f]/.exec(lines);
  if (control !== null) {
    const line = all.slice(0, all.indexOf(lines) + control.index).split("\n").length;
    const code = control[0].charCodeAt(0).toString(16).toUpperCase().padStart(4, "0");
    return {
      fault: `Line ${line} of the text holds an invisible character, U+${code}, which r8 does not read. Write the line again without it. Nothing was run.`,
    };
  }
  return lines;
}

/** What a key writes at the cursor. */
export type Insert = "Section" | "Cell" | "Pipe" | "MissingOperator";
export const INSERTS: readonly Insert[] = ["Section", "Cell", "Pipe", "MissingOperator"];

/** The text of `what` after the text `before` of its line in a file of `language`, with `$0`
 * where the cursor goes: a second space is left out. The operator that replaces a missing value
 * is `??` in r8 and `%??%` in R. */
export function insertAt(what: Insert, before: string, language = "r8"): string {
  const operator = language === "r8" ? "??" : "%??%";
  const text = { Section: "# $0 ----", Cell: "# %% $0", Pipe: " |> $0", MissingOperator: ` ${operator} $0` }[what];
  return /(^|\s)$/.test(before) ? text.trimStart() : text;
}

/** The places of the cells among the parts of a script, whose first lines are `lines`. The
 * others are sections, and the statements before the first mark. */
export function cellsAmong(lines: readonly string[]): number[] {
  return lines.flatMap((line, place) => (/^\s*# %%(\s|$)/.test(line) ? [place] : []));
}

/** `text` marked as one paste, between the key that clears the line and Enter. */
export function sent(text: string): string {
  return `${CLEAR}\x1b[200~${text}\x1b[201~\r`;
}

/** The path of `file` as a script writes it, with `/` between its parts: from `folder` where
 * the file is in it, or else the full one. `of` holds the rules of the system's paths. */
export function pathInScript(file: string, folder: string | undefined, of: typeof path = path): string {
  const way = folder === undefined ? file : of.relative(folder, file);
  const isInside = way !== ".." && !way.startsWith(`..${of.sep}`) && !of.isAbsolute(way);
  const found = (isInside ? way : file).split(of.sep).join("/");
  // r8 reads `~/` as the user's home.
  return found.startsWith("~") ? `./${found}` : found;
}

const NAME = /`[^`]+`|[\p{L}_][\p{L}\p{N}_.]*/gu;

/** The name of a session at the place `at` of `line`, without its backticks, where one
 * stands. */
export function nameAt(line: string, at: number): string | undefined {
  const found = [...line.matchAll(NAME)].find((m) => m.index <= at && at <= m.index + m[0].length);
  return found?.[0].replaceAll("`", "");
}

/** The name that `text` is, without its backticks; nothing for another expression. */
export function nameOf(text: string): string | undefined {
  const name = nameAt(text, 0);
  return name === text || `\`${name}\`` === text ? name : undefined;
}
