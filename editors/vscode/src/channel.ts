// What each statement gave in r8's terminals, held in memory alone.

import { randomBytes } from "node:crypto";
import * as vscode from "vscode";
import type { MessageConnection } from "vscode-jsonrpc/node";
import { type Hello, Listener } from "./listener.ts";
import { type Drawn, type Input, Inputs } from "./results.ts";
import type { Arranged } from "./table/messages.ts";

const KEY = "r8.channel";
const SECRET = "R8_EDITOR_SECRET";
/** The secrets kept over a reload of the window, which a terminal can outlive. */
const MOST_SECRETS = 20;

/** An input that began, gave the result of a statement, or ended. */
export type Change = { terminal: vscode.Terminal; input: Input };

/** A table that `:view` shows, by the number under which r8 keeps it. */
export type View = { terminal: vscode.Terminal; output: number; text: string };

/** What an arrangement of the rows of the table `output` gave. */
export type OfTable = { terminal: vscode.Terminal; output: number; arranged: Arranged };

/** Shows a chart that a statement in `terminal` drew. */
export type ShowDrawn = (terminal: vscode.Terminal, drawn: Drawn) => Promise<void>;

/** Opens the channel, whose charts `show` takes. */
export function registerChannel(context: vscode.ExtensionContext, show: ShowDrawn): Channel {
  const channel = new Channel(context, show);
  context.subscriptions.push(channel);
  return channel;
}

/** The title of the session of `terminal`, or null for none. */
export type Titled = { terminal: vscode.Terminal; title: string | null };

export class Channel implements vscode.Disposable {
  readonly #context: vscode.ExtensionContext;
  readonly #show: ShowDrawn;
  readonly #listener = new Listener(
    (hello, method, message) => void this.#take(hello, method, message),
    (hello, connection) => void this.#hold(hello, connection),
  );
  readonly #inputs = new Map<vscode.Terminal, Inputs>();
  readonly #terminals = new WeakMap<Hello, Promise<vscode.Terminal | undefined>>();
  /** The secret of each terminal that spoke, which its options lack after a reload. */
  readonly #secrets = new WeakMap<vscode.Terminal, string>();
  readonly #changed = new vscode.EventEmitter<Change>();
  /** The connection over which the r8 of each terminal answers, while it runs. */
  readonly #answering = new Map<vscode.Terminal, MessageConnection>();
  readonly #sessionsChanged = new vscode.EventEmitter<void>();
  readonly #standing = new vscode.EventEmitter<vscode.Terminal>();
  readonly #resets = new vscode.EventEmitter<vscode.Terminal>();
  readonly #titles = new vscode.EventEmitter<Titled>();
  readonly #viewed = new vscode.EventEmitter<View>();
  readonly #arranged = new vscode.EventEmitter<OfTable>();
  readonly #askedHelp = new vscode.EventEmitter<string>();
  readonly #closed: vscode.Disposable;
  #address: string | undefined;

  readonly onDidChange = this.#changed.event;
  /** The prompt of a terminal stands, and reads what the terminal gets. */
  readonly onDidStand = this.#standing.event;
  /** The session of a terminal started over, by `:reset`. */
  readonly onDidReset = this.#resets.event;
  /** `:title` gave the session of a terminal a title, or a reset took it away. */
  readonly onDidTitle = this.#titles.event;
  /** `:view` gave a table. */
  readonly onDidView = this.#viewed.event;
  /** The rows of a tab's table are arranged, or r8 refused to. */
  readonly onDidArrange = this.#arranged.event;
  /** `?filter` asked for the page of a help. */
  readonly onDidAskHelp = this.#askedHelp.event;
  /** An r8 started or ended. */
  readonly onDidChangeSessions = this.#sessionsChanged.event;

  constructor(context: vscode.ExtensionContext, show: ShowDrawn) {
    this.#context = context;
    this.#show = show;
    this.#closed = vscode.window.onDidCloseTerminal((terminal) => {
      this.#inputs.delete(terminal);
      const { env } = terminal.creationOptions as vscode.TerminalOptions;
      const secret = this.#secrets.get(terminal) ?? env?.[SECRET] ?? "";
      if (this.#listener.secrets.delete(secret)) {
        void this.#keep();
      }
    });
    // Without an address, r8 runs in its terminal as in any other one.
    this.#open().catch((error) => console.error("r8's terminals have no channel.", error));
  }

  dispose(): void {
    this.#listener.close();
    this.#closed.dispose();
    this.#changed.dispose();
    this.#standing.dispose();
    this.#resets.dispose();
    this.#titles.dispose();
    this.#viewed.dispose();
    this.#arranged.dispose();
    this.#askedHelp.dispose();
    this.#sessionsChanged.dispose();
  }

  /** The inputs that ran in `terminal`, oldest first. */
  inputsOf(terminal: vscode.Terminal): readonly Input[] {
    return this.#inputs.get(terminal)?.all ?? [];
  }

  /** Whether the r8 of `terminal` runs a statement. */
  isRunning(terminal: vscode.Terminal): boolean {
    return this.#inputs.get(terminal)?.isRunning ?? false;
  }

  /** The terminals whose r8 answers, in the order of the window's list. */
  get sessions(): readonly vscode.Terminal[] {
    return vscode.window.terminals.filter((t) => this.#answering.has(t));
  }

  /** What the r8 of `terminal` answers, or nothing where it has ended or does not know the
   * question. */
  async ask<T>(terminal: vscode.Terminal, method: string, params: object): Promise<T | undefined> {
    try {
      return (await this.#answering.get(terminal)?.sendRequest<T | null>(method, params)) ?? undefined;
    } catch {
      return undefined;
    }
  }

  /** The variables of a new terminal, by which its r8 finds the extension. */
  environment(): Record<string, string> {
    if (this.#address === undefined) {
      return {};
    }
    const secret = randomBytes(32).toString("hex");
    this.#listener.secrets.add(secret);
    void this.#keep();
    return { R8_EDITOR_ADDRESS: this.#address, [SECRET]: secret };
  }

  /** The place of the window's address and secrets in the editor's encrypted store. The
   * store is one for all windows, and the workspace's state holds the window's part. */
  async #place(): Promise<string> {
    const { workspaceState } = this.#context;
    let id = workspaceState.get<string>(KEY);
    if (id === undefined) {
      id = `${KEY}.${crypto.randomUUID()}`;
      await workspaceState.update(KEY, id);
    }
    return id;
  }

  async #open(): Promise<void> {
    const text = await this.#context.secrets.get(await this.#place());
    const held = text && (JSON.parse(text) as { address: string; secrets: string[] });
    for (const secret of held ? held.secrets : []) {
      this.#listener.secrets.add(secret);
    }
    this.#address = await this.#listener.listen(held ? held.address : undefined);
    await this.#keep();
  }

  async #keep(): Promise<void> {
    const secrets = [...this.#listener.secrets].slice(-MOST_SECRETS);
    const held = JSON.stringify({ address: this.#address, secrets });
    await this.#context.secrets.store(await this.#place(), held);
  }

  /** The open terminal in which the r8 of `hello` runs. */
  async #terminalOf(hello: Hello): Promise<vscode.Terminal | undefined> {
    let found = this.#terminals.get(hello);
    if (found === undefined) {
      found = terminalOf(hello.process);
      this.#terminals.set(hello, found);
    }
    const terminal = await found;
    if (terminal === undefined || terminal.exitStatus !== undefined) {
      return undefined;
    }
    this.#secrets.set(terminal, hello.secret);
    return terminal;
  }

  /** Keeps the connection over which an r8 answers, until r8 closes it. */
  async #hold(hello: Hello, connection: MessageConnection): Promise<void> {
    let isOpen = true;
    let terminal: vscode.Terminal | undefined;
    connection.onClose(() => {
      isOpen = false;
      if (terminal !== undefined && this.#answering.get(terminal) === connection) {
        this.#answering.delete(terminal);
        this.#sessionsChanged.fire();
      }
    });
    terminal = await this.#terminalOf(hello);
    if (terminal !== undefined && isOpen) {
      this.#answering.set(terminal, connection);
      this.#sessionsChanged.fire();
    }
  }

  async #take(hello: Hello, method: string, message: { input: number }): Promise<void> {
    const terminal = await this.#terminalOf(hello);
    if (terminal === undefined) {
      return;
    }
    if (method === "r8/prompt") {
      this.#standing.fire(terminal);
      return;
    }
    if (method === "r8/reset") {
      this.#resets.fire(terminal);
      return;
    }
    if (method === "r8/title") {
      this.#titles.fire({ terminal, title: (message as unknown as Titled).title });
      return;
    }
    if (method === "r8/chart") {
      await this.#show(terminal, message as Drawn);
      return;
    }
    if (method === "r8/help") {
      this.#askedHelp.fire((message as unknown as { html: string }).html);
      return;
    }
    if (method === "r8/view") {
      const { output, text } = message as unknown as View;
      this.#viewed.fire({ terminal, output, text });
      return;
    }
    if (method === "r8/arranged") {
      const { output, ...arranged } = message as unknown as Arranged & { output: number };
      this.#arranged.fire({ terminal, output, arranged });
      return;
    }
    const inputs = this.#inputs.get(terminal) ?? new Inputs();
    this.#inputs.set(terminal, inputs);
    const input = inputs.take(method, message);
    if (input !== undefined) {
      this.#changed.fire({ terminal, input });
    }
  }
}

/** The terminal whose program is the process `id`. */
async function terminalOf(id: number): Promise<vscode.Terminal | undefined> {
  for (const terminal of vscode.window.terminals) {
    if ((await terminal.processId) === id) {
      return terminal;
    }
  }
  return undefined;
}
