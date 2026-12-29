// The start and the stop of the language server, one after another. A server that the user
// stopped stays so until the user starts it.

export type ServerState =
  | { kind: "starting" }
  | { kind: "running"; version: string; program: string }
  | { kind: "stopped" }
  | { kind: "failed"; reason: string };

/** A server that started, and what ends it. */
export type Opened<Client> = { client: Client; state: ServerState; close: () => Promise<void> };

/** Starts a server, or gives why none started. `tell` takes each later state of it, such as that
 * of a server that ended by itself. */
export type Open<Client> = (tell: (state: ServerState) => void) => Promise<Opened<Client> | { reason: string }>;

export class ServerControl<Client> {
  readonly #open: Open<Client>;
  readonly #changed: (state: ServerState) => void;
  #opened: Opened<Client> | undefined;
  #state: ServerState = { kind: "stopped" };
  #isStoppedByUser = false;
  /** The start or the stop asked for last, which the next one waits for. */
  #last: Promise<void> = Promise.resolve();

  constructor(open: Open<Client>, changed: (state: ServerState) => void) {
    this.#open = open;
    this.#changed = changed;
  }

  get state(): ServerState {
    return this.#state;
  }

  /** The client of the server while it runs. */
  get client(): Client | undefined {
    return this.#state.kind === "running" ? this.#opened?.client : undefined;
  }

  /** Starts the server for a command that needs it, where the user has not stopped it. */
  startIfWanted(): Promise<void> {
    return this.#isStoppedByUser ? this.#last : this.start();
  }

  /** Starts the server where none runs. */
  start(): Promise<void> {
    this.#isStoppedByUser = false;
    return this.#after(async () => {
      if (this.#state.kind !== "running" && this.#state.kind !== "starting") {
        await this.#close();
        await this.#begin();
      }
    });
  }

  restart(): Promise<void> {
    this.#isStoppedByUser = false;
    return this.#after(async () => {
      await this.#close();
      await this.#begin();
    });
  }

  /** Starts the server again with other settings, but not one that the user stopped. */
  restartIfWanted(): Promise<void> {
    return this.#isStoppedByUser ? this.#last : this.restart();
  }

  stop(): Promise<void> {
    this.#isStoppedByUser = true;
    return this.#after(async () => {
      await this.#close();
      this.#tell({ kind: "stopped" });
    });
  }

  #after(step: () => Promise<void>): Promise<void> {
    this.#last = this.#last.then(step);
    return this.#last;
  }

  async #begin(): Promise<void> {
    this.#tell({ kind: "starting" });
    let isCurrent = false;
    let opened: Opened<Client> | undefined;
    const later = (state: ServerState) => {
      if (isCurrent && this.#opened === opened) {
        this.#tell(state);
      }
    };
    const found = await this.#open(later).catch((e: unknown) => ({
      reason: e instanceof Error ? e.message : String(e),
    }));
    if ("reason" in found) {
      this.#tell({ kind: "failed", reason: found.reason });
      return;
    }
    opened = found;
    this.#opened = found;
    isCurrent = true;
    this.#tell(found.state);
  }

  async #close(): Promise<void> {
    const opened = this.#opened;
    this.#opened = undefined;
    // A server that has ended already refuses a stop.
    await opened?.close().catch(() => {});
  }

  #tell(state: ServerState): void {
    this.#state = state;
    this.#changed(state);
  }
}
