// The texts for a terminal whose r8 has not started. Until r8's prompt reads what the
// terminal gets, the terminal writes it on the screen as it comes.

/** How long a text waits for the prompt at most, in milliseconds. An r8 that tells nothing
 * reads it then as well. */
export const LONGEST_WAIT = 5000;

export class Queue<T> {
  readonly #waiting = new Map<T, { texts: string[]; late: NodeJS.Timeout }>();
  readonly #write: (terminal: T, text: string) => void;
  readonly #wait: number;

  constructor(write: (terminal: T, text: string) => void, wait = LONGEST_WAIT) {
    this.#write = write;
    this.#wait = wait;
  }

  /** Holds the texts for `terminal`, a new one, until its prompt stands. */
  hold(terminal: T): void {
    const late = setTimeout(() => this.release(terminal), this.#wait);
    this.#waiting.set(terminal, { texts: [], late });
  }

  /** Writes `text` to `terminal`, after those that wait. */
  send(terminal: T, text: string): void {
    const waiting = this.#waiting.get(terminal);
    if (waiting === undefined) {
      this.#write(terminal, text);
    } else {
      waiting.texts.push(text);
    }
  }

  /** The prompt of `terminal` stands: writes what waits for it, in its order. */
  release(terminal: T): void {
    const texts = this.drop(terminal);
    if (texts.length > 0) {
      this.#write(terminal, texts.join(""));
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
