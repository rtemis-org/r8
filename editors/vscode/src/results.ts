// What the statements that ran in a terminal gave, as r8's prompt tells it.

/** A statement that ended. */
export type Statement = {
  /** Its first and last line in the text of its input, from 0, or none where a file that
   * `:run` read holds it. */
  lines: [number, number] | null;
  state: "value" | "failed" | "interrupted";
  /** Its value in one line, or the first sentence of its error. */
  text: string;
  /** The messages that the prompt printed, a whole error last. */
  messages: string[];
  /** The name that it bound. */
  name: string | null;
  /** Its place in the log of the session, from 0, which one that gave no value lacks. */
  log_index?: number;
  /** The places in the log of the statements whose values it read. */
  reads: number[];
};

/** A chart that a statement drew: the document as JSON text, which the page alone reads. */
export type Drawn = {
  input: number;
  lines: [number, number] | null;
  /** The file that `:run` reads, and the lines of the statement in it, from 0. */
  script?: { path: string; lines: [number, number] } | null;
  /** The text of the statement. */
  title?: string;
  /** The statement after those that its values come from, which draw the chart again. */
  code?: string;
  document: string;
};

/** A text that the prompt ran. */
export type Input = {
  /** From 1, in the order in which the texts ran. */
  number: number;
  /** The text as the prompt read it, or none where the window was loaded after it began. */
  text?: string;
  statements: Statement[];
  /** Whether no statement of it follows. */
  hasEnded: boolean;
};

const MOST_INPUTS = 1000;

/** The inputs of one terminal, oldest first, of which the last ones stay. */
export class Inputs {
  readonly all: Input[] = [];

  /** Whether the last input has not ended. */
  get isRunning(): boolean {
    return this.all.at(-1)?.hasEnded === false;
  }

  /** Takes a message of r8, and gives the input that it changed. */
  take(method: string, message: { input: number }): Input | undefined {
    let input = this.all.at(-1);
    if (input?.number !== message.input) {
      input = { number: message.input, statements: [], hasEnded: false };
      this.all.push(input);
      this.all.splice(0, this.all.length - MOST_INPUTS);
    }
    if (method === "r8/input") {
      input.text = (message as unknown as { text: string }).text;
    } else if (method === "r8/statement") {
      const { input: _, ...statement } = message as { input: number } & Statement;
      input.statements.push(statement);
    } else if (method === "r8/ready") {
      input.hasEnded = true;
    } else {
      return undefined;
    }
    return input;
  }
}
