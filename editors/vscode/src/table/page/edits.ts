// The changes of the text in the field of a condition. Nothing here draws.

import type { Completion, Condition } from "../messages.ts";

/** What the keys of brackets and quotes do at the cursor. In a string that was begun before r8
 * answered, `outside` holds the opening halves that apply after its end. */
export type Keys = Pick<Condition, "opens" | "over" | "is_pair"> & { outside?: Condition["opens"] };

/** A part of the text to replace, with the cursor after it, in positions of the text. */
export type Edit = { from: number; to: number; text: string; cursor: number };

/** `parts` for the text `next`, until r8 answers: what stands before and after a change keeps
 * its color, and the change has none. */
export function recolored(parts: Condition["parts"], next: string): Condition["parts"] {
  const last = parts.map(([text]) => text).join("");
  const most = Math.min(last.length, next.length);
  let before = 0;
  while (before < most && last[before] === next[before]) {
    before += 1;
  }
  let after = 0;
  while (after < most - before && last.at(-1 - after) === next.at(-1 - after)) {
    after += 1;
  }
  const slice = (from: number, to: number) => {
    let start = 0;
    return parts.flatMap(([text, part]): Condition["parts"] => {
      const kept = text.slice(Math.max(from - start, 0), Math.max(to - start, 0));
      start += text.length;
      return kept === "" ? [] : [[kept, part]];
    });
  };
  const changed = next.slice(before, next.length - after);
  const middle: Condition["parts"] = changed === "" ? [] : [[changed, "plain"]];
  return [...slice(0, before), ...middle, ...slice(last.length - after, last.length)];
}

/** The edit that a key makes at `cursor` in place of its own: an opening half takes its
 * closing half along, a closing half moves over the same character, and Backspace between
 * two halves removes both. */
export function pairEdit(of: Keys, cursor: number, inputType: string, key: string | null): Edit | undefined {
  if (inputType === "deleteContentBackward") {
    return of.is_pair ? { from: cursor - 1, to: cursor + 1, text: "", cursor: cursor - 1 } : undefined;
  }
  if (inputType !== "insertText" || key === null) {
    return undefined;
  }
  if (key === of.over) {
    return { from: cursor, to: cursor, text: "", cursor: cursor + 1 };
  }
  const closing = of.opens[key];
  return closing === undefined ? undefined : { from: cursor, to: cursor, text: key + closing, cursor: cursor + 1 };
}

/** What the keys do after `key` was typed, with `next` after the cursor, until r8 answers;
 * `undefined` where that does not follow from what they did before. A new pair has the cursor
 * between its halves, a move over a closing half can stand before a further one, and any other
 * character but `\\`, a bracket, and the start of a comment changes nothing. In a string and in
 * a name in backticks, brackets and `#` are characters as any other. */
export function keysAfter(keys: Keys, key: string | null, next: string): Keys | undefined {
  const { opens, over } = keys;
  if (key === null || key === "\\") {
    return undefined;
  }
  const isInside = over !== null && isQuote(over);
  if (key === over) {
    const after = isInside ? keys.outside : opens;
    const isEnd = next === "" || /[)\]}\s]/.test(next);
    return isEnd && after !== undefined ? { opens: after, over: next.trim() || null, is_pair: false } : undefined;
  }
  if (isInside) {
    return { ...keys, is_pair: false };
  }
  const closing = opens[key];
  if (closing !== undefined) {
    const inside = { opens: {}, over: closing, is_pair: true, outside: opens };
    return isQuote(key) ? inside : { opens, over: closing, is_pair: true };
  }
  return /["`#()[\]{}]/.test(key) ? undefined : { opens, over, is_pair: false };
}

const isQuote = (key: string) => key === '"' || key === "`";

/** The edit that takes a completion: the cursor stands before its closing half. */
export function completionEdit({ text, at: [from, to], closing }: Completion): Edit {
  return { from, to, text: text + closing, cursor: from + text.length };
}
