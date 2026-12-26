// The key Enter gives the next line the indentation of `r8 format`.

import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { test } from "node:test";

type Rule = {
  beforeText: string;
  afterText?: string;
  previousLineText?: string;
  action: { indent: "none" | "indent" | "outdent" };
};

const file = new URL("../language-configuration.json", import.meta.url);
const rules: Rule[] = JSON.parse(readFileSync(file, "utf8")).onEnterRules;

/** The spaces of the line after `line`, which stands after `previous`: by the first rule
 * that matches, as VS Code reads them, and else by the open bracket at the end. */
function spacesAfter(line: string, previous: string): number {
  const rule = rules.find(
    (r) =>
      new RegExp(r.beforeText).test(line) &&
      new RegExp(r.afterText ?? "").test("") &&
      new RegExp(r.previousLineText ?? "").test(previous),
  );
  const step = { none: 0, indent: 2, outdent: -2 };
  const own = line.length - line.trimStart().length;
  return own + (rule ? step[rule.action.indent] : /[([{]$/.test(line) ? 2 : 0);
}

// Laid out by `r8 format`.
const SCRIPT = `labs = read_table("labs.csv")
adults = labs |>
  filter(age >= 18)
high = read_table(
  "labs.csv",
  keep_text_in = "crp",
) |>  # one row a visit
  # the city of each site
  join(sites, by = "site") |>
  filter(crp > 10) |>
  summarize(
    {
      n: n(),
    },
    by = "site",
  )
join(
  codes |>
    filter(is_active),
  by = "code",
)
labs |>
  set(
    {
      a: 1,
    },
  ) |>
  sort("a")
labs
`;

test("Enter indents as the formatter does", () => {
  const lines = SCRIPT.trimEnd().split("\n");
  lines.slice(1).forEach((next, i) => {
    // A closing bracket goes back to the line of its opening one as it is typed.
    if (/^\s*[)\]}]/.test(next)) return;
    const line = lines[i] ?? "";
    const spaces = next.length - next.trimStart().length;
    assert.equal(spacesAfter(line, lines[i - 1] ?? ""), spaces, `after: ${line}`);
  });
});
