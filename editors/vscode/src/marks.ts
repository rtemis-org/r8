// The results of statements beside their lines: where each one stands through the edits of
// its text, and whether it is out of date. No function here needs the editor.

import type { Input, Statement } from "./results.ts";

type Place = { line: number; character: number };
/** A change of a text, whose range counts lines and characters from 0. */
export type Edit = { range: { start: Place; end: Place }; text: string };

/** The lines of a statement that ran, in the text `uri`. */
type Mark = {
  uri: string;
  first: number;
  last: number;
  /** The lines as they ran. */
  ran: string;
  /** Whether they differ from those that ran. */
  isEdited: boolean;
  /** Whether it has left the script: another run took its lines, or they were deleted. */
  isGone: boolean;
  /** Whether the user took its result from beside it. */
  isCleared: boolean;
};

/** A statement that ended, which has no mark where it was typed in the terminal. */
type Run = { statement: Statement; mark?: Mark };

/** A text that was sent, and the line at which each of its lines stands. */
type Sent = { uri: string; text: string; at: number[] };

/** What one terminal ran. */
type Session = {
  /** The texts that it has not begun. */
  sent: Sent[];
  runs: Run[];
  /** The number of its last input, how many statements of it are taken, and its text
   * while it runs. */
  input: number;
  taken: number;
  source?: Sent;
};

/** A statement that drew a chart, in the text `uri`, which the number `id` tells from others.
 * `text` is the statement as it drew last. */
type Drawer = { uri: string; first: number; last: number; text: string; id: number };

/** What stands at the end of the line `line`. */
export type Shown = {
  line: number;
  state: "running" | Statement["state"];
  /** Why it is out of date, or nothing where it is current. */
  cause?: string;
  text: string;
  /** What the prompt printed beside the value. */
  messages: string[];
};

/** The characters of a value or an error at most. */
const WIDEST = 80;
const MOST_RUNS = 5000;

/** The results of every terminal, of which each is known by a `T`. */
export class Marks<T> {
  readonly #sessions = new Map<T, Session>();
  /** The statements that drew charts, in any terminal. */
  #drawers: Drawer[] = [];
  #drawerCount = 0;

  /** Keeps a text that was sent to `terminal`, whose lines are those of `uri` from `line`
   * on. A part of a line has no `line`, and its results stand nowhere. */
  send(terminal: T, text: string, uri: string, line?: number): void {
    const at = line === undefined ? [] : text.split("\n").map((_, i) => line + i);
    this.#sessionOf(terminal).sent.push({ uri, text, at });
  }

  /** Forgets the texts that `terminal` has not begun, which do not run. */
  drop(terminal: T): void {
    this.#sessionOf(terminal).sent.length = 0;
  }

  /** Takes an input of `terminal` that began, gave a result, or ended. `read` gives the
   * lines of an open text. */
  take(terminal: T, input: Input, read: (uri: string) => string[] | undefined): void {
    const session = this.#sessionOf(terminal);
    if (session.input !== input.number) {
      session.input = input.number;
      session.taken = 0;
      const at = session.sent.findIndex((s) => s.text === input.text?.trim());
      session.source = session.sent.splice(0, at + 1).at(-1);
    }
    for (const statement of input.statements.slice(session.taken)) {
      const mark = session.source && markOf(session.source, statement);
      if (mark !== undefined) {
        this.#replace(mark);
        compare(mark, read(mark.uri));
      }
      session.runs.push({ statement, mark });
    }
    session.runs.splice(0, session.runs.length - MOST_RUNS);
    session.taken = input.statements.length;
    if (input.hasEnded) {
      session.source = undefined;
    }
  }

  /** What tells the statement that draws a chart from others: the one at the lines `lines` of
   * the text that `terminal` runs. It is the same for each run of the statement, in any
   * terminal, after edits of the text and after a reset. A statement has none where it was
   * typed in the terminal. */
  drawer(terminal: T, lines: Statement["lines"], text: string): string | undefined {
    const { source } = this.#sessionOf(terminal);
    const [first, last] = lines?.map((line) => source?.at[line]) ?? [];
    if (source === undefined || first === undefined || last === undefined) {
      return undefined;
    }
    const { uri } = source;
    const found = this.#drawers.find((d) => d.uri === uri && d.first <= last && first <= d.last);
    return this.#draws(found, { uri, first, last, text });
  }

  /** What tells the statement `text` at the lines `lines` of the file `uri`, which `:run`
   * reads, from others. A file can change where no editor shows it, so that another
   * statement stands at the lines of an earlier one: only the same text at the same lines
   * is the same statement. */
  drawerOfFile(uri: string, [first, last]: [number, number], text: string): string {
    const isSame = (d: Drawer) => d.uri === uri && d.first === first && d.last === last && d.text === text;
    const found = this.#drawers.find(isSame);
    // No two statements stand at one line.
    this.#drawers = this.#drawers.filter((d) => d === found || d.uri !== uri || d.last < first || last < d.first);
    return this.#draws(found, { uri, first, last, text });
  }

  /** The number of the statement `found`, which stands at `place`, or of a new one there. */
  #draws(found: Drawer | undefined, place: Omit<Drawer, "id">): string {
    const drawer = Object.assign(found ?? { id: ++this.#drawerCount }, place);
    if (found === undefined) {
      this.#drawers.push(drawer);
    }
    return String(drawer.id);
  }

  /** Moves what stands in `uri` through its edits, after which it has these lines. */
  edit(uri: string, edits: readonly Edit[], lines: string[]): void {
    const isLeft = (d: Drawer) =>
      edits.every((e) => moveLines(d, e)) && lines.slice(d.first, d.last + 1).some((l) => l.trim() !== "");
    this.#drawers = this.#drawers.filter((d) => d.uri !== uri || isLeft(d));
    for (const { sent, source, runs } of this.#sessions.values()) {
      for (const s of [...sent, ...(source ? [source] : [])]) {
        if (s.uri === uri) {
          s.at = s.at.map((line) => edits.reduce((l, e) => moved(l, e) ?? e.range.start.line, line));
        }
      }
      for (const { mark } of runs) {
        if (mark?.uri === uri) {
          for (const e of edits) {
            mark.isGone = !moveLines(mark, e) || mark.isGone;
          }
          compare(mark, lines);
        }
      }
    }
  }

  /** Drops the results of `uri` whose lines changed while no editor held it. */
  open(uri: string, lines: string[]): void {
    for (const { mark } of this.#runs()) {
      if (mark?.uri === uri && !mark.isGone && !mark.isEdited) {
        compare(mark, lines);
        mark.isGone ||= mark.isEdited;
      }
    }
  }

  /** Takes the results of `terminal` away, whose session started over: the positions of its
   * statements start at 0 again. The texts that it has not begun stay. */
  reset(terminal: T): void {
    this.#sessionOf(terminal).runs.length = 0;
  }

  /** Forgets a terminal that has closed. */
  close(terminal: T): void {
    this.#sessions.delete(terminal);
  }

  /** Takes each result from beside its line. */
  clear(): void {
    for (const { mark } of this.#runs()) {
      if (mark !== undefined) {
        mark.isCleared = true;
      }
    }
  }

  /** What stands beside the lines of `uri`, at most one at a line. */
  shown(uri: string): Shown[] {
    const all = new Map<number, Shown>();
    for (const session of this.#sessions.values()) {
      const old = outOfDate(session.runs);
      for (const run of session.runs) {
        const { statement, mark } = run;
        if (mark?.uri === uri && !mark.isGone && !mark.isCleared) {
          const isFailed = statement.state === "failed";
          all.set(mark.last, {
            line: mark.last,
            state: statement.state,
            cause: old.get(run),
            text: statement.text,
            messages: isFailed ? statement.messages.slice(0, -1) : statement.messages,
          });
        }
      }
    }
    for (const { source } of this.#sessions.values()) {
      const line = source?.uri === uri ? source.at.at(-1) : undefined;
      if (line !== undefined) {
        all.set(line, { line, state: "running", text: "", messages: [] });
      }
    }
    return [...all.values()].sort((a, b) => a.line - b.line);
  }

  #sessionOf(terminal: T): Session {
    let session = this.#sessions.get(terminal);
    if (session === undefined) {
      session = { sent: [], runs: [], input: 0, taken: 0 };
      this.#sessions.set(terminal, session);
    }
    return session;
  }

  *#runs(): Iterable<Run> {
    for (const { runs } of this.#sessions.values()) {
      yield* runs;
    }
  }

  /** Ends the marks on the lines that `mark` takes. */
  #replace({ uri, first, last }: Mark): void {
    for (const { mark } of this.#runs()) {
      if (mark?.uri === uri && mark.first <= last && first <= mark.last) {
        mark.isGone = true;
      }
    }
  }
}

/** The lines of `statement` in the text that held it. */
function markOf({ uri, text, at }: Sent, { lines }: Statement): Mark | undefined {
  const [first, last] = lines?.map((line) => at[line]) ?? [];
  if (lines === null || first === undefined || last === undefined) {
    return undefined;
  }
  const ran = text.split("\n").slice(lines[0], lines[1] + 1).join("\n");
  return { uri, first, last, ran, isEdited: false, isGone: false, isCleared: false };
}

/** Compares the lines of `mark` with those that ran. A mark that is gone keeps what held
 * when it went, and one whose lines are blank goes. */
function compare(mark: Mark, lines: string[] | undefined): void {
  if (!mark.isGone && lines !== undefined) {
    const text = lines.slice(mark.first, mark.last + 1).join("\n").trim();
    mark.isEdited = text !== mark.ran.trim();
    mark.isGone = text === "";
  }
}

/** Moves the lines of `part` through `edit`, and gives whether one of them is left. */
function moveLines(part: { first: number; last: number }, edit: Edit): boolean {
  const { line, character } = edit.range.start;
  const [first, last] = [moved(part.first, edit), moved(part.last, edit)];
  part.first = first ?? line;
  // The line before a deleted one is the last that is left.
  part.last = Math.max(part.first, last ?? (character === 0 ? line - 1 : line));
  return first !== undefined || last !== undefined;
}

/** The line at which the line `line` stands after `edit`, or nothing where the edit
 * deleted it. */
function moved(line: number, { range: { start, end }, text }: Edit): number | undefined {
  const added = text.split("\n").length - 1;
  if (line < start.line) {
    return line;
  }
  if (line > end.line) {
    return line + added - (end.line - start.line);
  }
  if (line === end.line && (end.character === 0 || line > start.line)) {
    return start.line + added;
  }
  if (text.trim() === "" && end.line > start.line && (line > start.line || start.character === 0)) {
    return undefined;
  }
  return Math.min(line, start.line + added);
}

/** The runs of one terminal that are out of date, each with the reason: its lines were
 * edited, or it read another value than the script gives it. */
function outOfDate(runs: readonly Run[]): Map<Run, string> {
  const old = new Map<Run, string>();
  const at = new Map<number, Run>();
  const binders = new Map<string, Run[]>();
  for (const run of runs) {
    const { name, log_index } = run.statement;
    if (log_index !== undefined) {
      at.set(log_index, run);
      if (name !== null) {
        const all = binders.get(name) ?? [];
        all.push(run);
        binders.set(name, all);
      }
    }
  }
  for (const run of runs) {
    let cause = run.mark?.isEdited ? "This statement was edited after it ran. Run it again." : undefined;
    for (const read of run.statement.reads.map((p) => at.get(p))) {
      const name = read?.statement.name;
      if (read !== undefined && typeof name === "string") {
        cause ??= changeOf(name, read, run, binders.get(name) ?? []);
        cause ??= old.has(read) ? staleOf(name, read, run) : undefined;
      }
    }
    if (cause !== undefined) {
      old.set(run, cause);
    }
  }
  return old;
}

/** The reason where the value of `name` that `read` gave `run` is itself out of date. */
function staleOf(name: string, { mark }: Run, run: Run): string {
  const isHere = mark !== undefined && !mark.isGone && mark.uri === run.mark?.uri;
  return isHere
    ? `It read \`${name}\` from line ${mark.first + 1}, whose result is out of date. Run that line first, and then this statement again.`
    : `It read \`${name}\`, whose value is out of date. Give \`${name}\` its value again first, and then run this statement again.`;
}

/** Why the value of `name` that `read` gave `run` is not the script's, or nothing where it
 * is. The script's value comes from the statement nearest above `run` among the `binders` of
 * the name. Where none is above, it is the last one bound, by hand or in any script. */
function changeOf(name: string, read: Run, run: Run, binders: readonly Run[]): string | undefined {
  const { mark } = run;
  const placeOf = ({ mark: m }: Run) => (m && m.uri === mark?.uri ? m.first : -1);
  const lineOf = (b: Run) => (b.mark?.isGone ? -1 : placeOf(b));
  const above = binders.filter((b) => mark && lineOf(b) >= 0 && lineOf(b) < mark.first);
  if (mark === undefined || above.length === 0) {
    // A statement that binds the name that it reads, as `a = a + 1`, leaves its value.
    const isOwn = (b: Run) => (mark ? lineOf(b) === mark.first : b.statement.name === run.statement.name);
    const isChanged = binders.some((b) => logIndex(b) > logIndex(read) && !isOwn(b));
    return isChanged ? `\`${name}\` was given another value after this statement ran. ${AGAIN}` : undefined;
  }
  const nearest = above.reduce((a, b) => (lineOf(b) >= lineOf(a) ? b : a));
  if (nearest === read) {
    return undefined;
  }
  const place = placeOf(read);
  const line = (nearest.mark?.first ?? 0) + 1;
  if (place >= 0 && place < mark.first) {
    return `Line ${line} gave \`${name}\` again after this statement ran. ${AGAIN}`;
  }
  const source =
    read.mark === undefined
      ? `the \`${name}\` that was typed in the terminal`
      : place < 0
        ? `the \`${name}\` of another script`
        : place === mark.first
          ? `\`${name}\` as its own earlier run had left it`
          : `the \`${name}\` of line ${place + 1}, further down`;
  return `It read ${source}. Run line ${line}, which gives \`${name}\`, and then this statement again.`;
}

const AGAIN = "Run this statement again.";

const logIndex = (run: Run) => run.statement.log_index ?? 0;

/** What stands beside a line: the type of its statement, its result, or both where the
 * result is out of date. */
export type Beside<T> = { line: number; type?: T; result?: Shown };

/** What stands beside each line that has a type or a result. */
export function besideOf<T extends { line: number }>(types: readonly T[], results: readonly Shown[]): Beside<T>[] {
  const beside = new Map<number, Beside<T>>(results.map((r) => [r.line, { line: r.line, result: r }]));
  for (const type of types) {
    const result = beside.get(type.line)?.result;
    if (result === undefined || result.cause !== undefined) {
      beside.set(type.line, { line: type.line, type, result });
    }
  }
  return [...beside.values()];
}

/** The words that stand beside a line, such as `out of date: table, 3 rows × 6 columns`. */
export function labelOf({ state, cause, text, messages }: Shown): string {
  const cut = text.length > WIDEST ? `${[...text].slice(0, WIDEST - 1).join("")}…` : text;
  const line = { running: state, interrupted: "stopped", value: cut, failed: `failed: ${cut}` }[state];
  const count = messages.length === 1 ? "1 message" : `${messages.length} messages`;
  const told = state !== "interrupted" && messages.length > 0 ? count : "";
  return (cause === undefined ? "" : "out of date: ") + [line, told].filter((t) => t !== "").join(", ");
}
