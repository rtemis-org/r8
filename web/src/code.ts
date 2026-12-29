/** The colors of r8's code, which the language server of a session gives. */

import type { LspMessage, Session } from "./session.ts";

/** What a part of a code is, by its place in the legend that the server states. */
const KINDS = ["comment", "function", "keyword", "number", "string", "name", "parameter", "type"] as const;
export type CodeKind = (typeof KINDS)[number];

/** A part of a code on one line, whose places count from 0. */
export type CodeToken = { line: number; character: number; length: number; kind: CodeKind };

/** A part of a code, and what it is, `null` for one without a color. */
export type CodeSpan = [text: string, kind: CodeKind | null];

/** The parts of a code that have a color, from the server's numbers, five for each. */
export function tokensOf(data: number[]): CodeToken[] {
  const found: CodeToken[] = [];
  let [line, character] = [0, 0];
  for (let i = 0; i + 4 < data.length; i += 5) {
    const [lines = 0, start = 0, length = 0, of = 0, isConstant = 0] = data.slice(i, i + 5);
    character = lines === 0 ? character + start : start;
    line += lines;
    // A constant, such as `true`, has the color of a number, as at r8's prompt.
    const kind = isConstant ? "number" : KINDS[of];
    if (kind) found.push({ line, character, length, kind });
  }
  return found;
}

/** The server's code for a request before `initialize`, as after a restart of r8. */
const NOT_READY = -32002;
/** The texts asked about, each of which has an address of its own: two answers can overlap. */
let count = 0;

/** The colored parts of `text`, a code of its own beside the scripts of an editor. */
export async function codeTokens(session: Session, text: string): Promise<CodeToken[]> {
  const tell = (method: string, params: object) => session.sendLspMessage({ method, params } as LspMessage);
  const textDocument = { uri: `file:///files/code-${(count += 1)}.r8` };
  const ask = async () => {
    await tell("textDocument/didOpen", { textDocument: { ...textDocument, languageId: "r8", version: 1, text } });
    const method = "textDocument/semanticTokens/full";
    const given = await session.sendLspMessage({ id: "colors", method, params: { textDocument } } as LspMessage);
    await tell("textDocument/didClose", { textDocument });
    return given.find((m) => m.id === "colors") as
      | { result?: { data?: number[] } | null; error?: { code: number } }
      | undefined;
  };
  let answer = await ask();
  if (answer?.error?.code === NOT_READY) {
    const start = { id: "start", method: "initialize", params: { capabilities: {} } };
    await session.sendLspMessage(start as LspMessage);
    answer = await ask();
  }
  return tokensOf(answer?.result?.data ?? []);
}

/** `text` in parts, in order, `[text, kind]` each, with `null` as the kind of one without a color. */
export async function codeSpans(session: Session, text: string): Promise<CodeSpan[]> {
  const lines = text.split("\n");
  const starts = [0];
  for (const line of lines) starts.push((starts.at(-1) ?? 0) + line.length + 1);
  const parts: CodeSpan[] = [];
  let at = 0;
  for (const { line, character, length, kind } of await codeTokens(session, text)) {
    const from = (starts[line] ?? 0) + character;
    if (from > at) parts.push([text.slice(at, from), null]);
    parts.push([text.slice(from, from + length), kind]);
    at = from + length;
  }
  if (at < text.length) parts.push([text.slice(at), null]);
  return parts;
}
