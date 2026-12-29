// The colors of r8 in a fenced block of Markdown, by the tokenizer of VS Code.

import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { createRequire } from "node:module";
import { test } from "node:test";
import oniguruma from "vscode-oniguruma";
import textmate from "vscode-textmate";

type Grammar = { scopeName: string; path: string; injectTo?: string[] };
const { contributes } = JSON.parse(readFileSync("package.json", "utf8")) as {
  contributes: { grammars: Grammar[] };
};

/** A document whose fenced blocks have no colors, in place of VS Code's grammar of Markdown. */
const hostOf = (scopeName: string) =>
  textmate.parseRawGrammar(
    JSON.stringify({
      scopeName,
      patterns: [{ name: "markup.fenced_code.block.markdown", begin: "^\\s*(`{3,})", end: "^\\s*\\1\\s*$" }],
    }),
    "host.json",
  );

const wasm = readFileSync(createRequire(import.meta.url).resolve("vscode-oniguruma/release/onig.wasm"));
await oniguruma.loadWASM(new Uint8Array(wasm).buffer);
const registry = new textmate.Registry({
  onigLib: Promise.resolve({
    createOnigScanner: (patterns) => new oniguruma.OnigScanner(patterns),
    createOnigString: (text) => new oniguruma.OnigString(text),
  }),
  loadGrammar: async (scope) => {
    const ours = contributes.grammars.find((g) => g.scopeName === scope);
    return ours ? textmate.parseRawGrammar(readFileSync(ours.path, "utf8"), ours.path) : hostOf(scope);
  },
  getInjections: (scope) =>
    contributes.grammars.filter((g) => g.injectTo?.includes(scope)).map((g) => g.scopeName),
});

/** The colored parts of r8 in `text`, each with the first two words of its scope. */
async function colored(text: string, host = "text.html.markdown"): Promise<string[]> {
  const grammar = await registry.loadGrammar(host);
  assert.ok(grammar);
  let state = textmate.INITIAL;
  return text.split("\n").flatMap((line) => {
    const { tokens, ruleStack } = grammar.tokenizeLine(line, state);
    state = ruleStack;
    return tokens.flatMap(({ scopes, startIndex, endIndex }) => {
      const scope = scopes.find((s) => s.endsWith(".r8") && !/^(meta|source)\./.test(s));
      return scope ? [`${scope.split(".").slice(0, 2).join(".")} ${line.slice(startIndex, endIndex)}`] : [];
    });
  });
}

/** Those of `lines` in a block of r8. */
const inBlock = (...lines: string[]) => colored(["```r8", ...lines, "```", "a = 1"].join("\n"));

test("the parts of a statement have the colors that a script gives them", async () => {
  assert.deepEqual(await inBlock("high = labs |> filter(crp > @cutoff && site == \"a # b\")  # 2 sites"), [
    "entity.name filter",
    "variable.other @cutoff",
    "string.quoted \"a # b\"",
    "comment.line # 2 sites",
  ]);
  assert.deepEqual(await inBlock("x1 = [1, 2.5e-3, true, missing]", "if x1 > 10 { a } else { `b 1` }"), [
    "constant.numeric 1",
    "constant.numeric 2.5e-3",
    "variable.other true",
    "variable.other missing",
    "keyword.control if",
    "constant.numeric 10",
    "keyword.control else",
  ]);
  // A word of a declaration is a name elsewhere.
  assert.deepEqual(await inBlock("metadata { title: \"a\" }", "rule = metadata", "namespace labs", "const x = y", "const == x"), [
    "keyword.control metadata",
    "string.quoted \"a\"",
    "keyword.control namespace",
    "keyword.control const",
  ]);
  assert.deepEqual(await inBlock("args {", "  #[unit(\"mg/L\")]", "  a: double = 5,", "}", "b = args"), [
    "keyword.control args",
    "keyword.control unit",
    "string.quoted \"mg/L\"",
    "constant.numeric 5",
  ]);
  assert.deepEqual(await inBlock("/// Counts", "#[key]", "true_x = in_x", "labs |> n"), [
    "comment.line /// Counts",
    "keyword.control key",
    "entity.name n",
  ]);
});

test("a passage of prose is Markdown to the line with its mark", async () => {
  const text = [
    "a = 1",
    '""""',
    "* The b's: x = 2 # c",
    "```r",
    '"""',
    "x = 3",
    '""""',
    "b = 4",
    '"""',
    "x",
    '"""',
    'c = ""',
  ];
  const mark = "comment.block";
  assert.deepEqual(await colored(text.join("\n"), "source.r8"), [
    "constant.numeric 1",
    `${mark} """"`,
    `${mark} """"`,
    "constant.numeric 4",
    `${mark} """`,
    `${mark} """`,
    'string.quoted ""',
  ]);
});

test("a string that is not closed ends with its line, and a block with its fence", async () => {
  assert.deepEqual(await inBlock("a = \"b", "c = 1"), ["string.quoted \"b", "constant.numeric 1"]);
  assert.deepEqual(await colored("~~~r8\n1\n~~~\n2"), ["constant.numeric 1"]);
});

test("the fence names r8 as Markdown, Quarto, and Pandoc write it", async () => {
  const fences = ["```r8", "``` r8", "````r8", "```r8 title=\"a\"", "```{r8}", "```{r8, echo=false}", "```{.r8 #a}", "  ```r8"];
  for (const host of ["text.html.markdown", "text.html.quarto"]) {
    for (const fence of fences) {
      const close = fence.replace(/(`+).*/, "$1");
      assert.deepEqual(await colored(`${fence}\n1\n${close}\n2`, host), ["constant.numeric 1"], fence);
    }
  }
  for (const fence of ["```r", "```r80", "```{r}", "```{r8x}", "```"]) {
    assert.deepEqual(await colored(`${fence}\n1\n\`\`\``), [], fence);
  }
  // A block that shows Markdown keeps its own colors.
  assert.deepEqual(await colored("````md\n```r8\n1\n```\n````"), []);
});
