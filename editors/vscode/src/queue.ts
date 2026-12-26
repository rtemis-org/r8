// The texts for a terminal whose r8 starts or runs a statement. Until r8's prompt reads what
// the terminal gets, the terminal writes it on the screen as it comes.

/** How long a text waits at most, in milliseconds, for an r8 that tells nothing, which then
 * reads it as well. */
export const LONGEST = {
  /** For the first prompt of a new terminal. */
  start: 5_000,
  /** For r8 to tell that it runs the text before, which one that is not whole never does. */
  sign: 500,
  /** For the end of a statement. */
  run: 60_000,
};

export class Queue<T> {
  readonly #waiting = new Map<T, { texts: string[]; late: NodeJS.Timeout }>();
  readonly #write: (terminal: T, text: string) => void;

  constructor(write: (terminal: T, text: string) => void) {
    this.#write = write;
  }

  /** Holds the texts for `terminal` until its prompt stands, for `longest` at most. */
  hold(terminal: T, longest: number): void {
    const texts = this.drop(terminal);
    const late = setTimeout(() => this.release(terminal), longest);
    this.#waiting.set(terminal, { texts, late });
  }

  /** Writes `text` to `terminal`, after those that wait. */
  send(terminal: T, text: string): void {
    const waiting = this.#waiting.get(terminal);
    if (waiting === undefined) {
      this.#write(terminal, text);
      this.hold(terminal, LONGEST.sign);
    } else {
      waiting.texts.push(text);
    }
  }

  /** The prompt of `terminal` stands: writes the first text that waits for it. */
  release(terminal: T): void {
    const [next, ...others] = this.drop(terminal);
    if (next !== undefined) {
      this.send(terminal, next);
      this.#waiting.get(terminal)?.texts.push(...others);
    }
  }

  /** Forgets `terminal`, and gives the texts that waited for it. */
  drop(terminal: T): string[] {
    const waiting = this.#waiting.get(terminal);
    clearTimeout(waiting?.late);
    this.#waiting.delete(terminal);
    return waiting?.texts ?? [];
  }
}
