// What each statement gave in r8's terminals, held in memory alone.

import { randomBytes } from "node:crypto";
import * as vscode from "vscode";
import type { ShowChart } from "./chart/pane.ts";
import { type Hello, Listener } from "./listener.ts";
import { type Drawn, type Input, Inputs } from "./results.ts";

const KEY = "r8.channel";
const SECRET = "R8_EDITOR_SECRET";
/** The secrets kept over a reload of the window, which a terminal can outlive. */
const MOST_SECRETS = 20;

/** An input that began, gave the result of a statement, or ended. */
export type Change = { terminal: vscode.Terminal; input: Input };

/** Opens the channel, whose charts `show` takes. */
export function registerChannel(context: vscode.ExtensionContext, show: ShowChart): Channel {
  const channel = new Channel(context, show);
  context.subscriptions.push(channel);
  return channel;
}

export class Channel implements vscode.Disposable {
  readonly #context: vscode.ExtensionContext;
  readonly #show: ShowChart;
  readonly #listener = new Listener((hello, method, message) => void this.#take(hello, method, message));
  readonly #inputs = new Map<vscode.Terminal, Inputs>();
  readonly #terminals = new WeakMap<Hello, Promise<vscode.Terminal | undefined>>();
  /** The secret of each terminal that spoke, which its options lack after a reload. */
  readonly #secrets = new WeakMap<vscode.Terminal, string>();
  readonly #changed = new vscode.EventEmitter<Change>();
  readonly #closed: vscode.Disposable;
  #address: string | undefined;

  readonly onDidChange = this.#changed.event;

  constructor(context: vscode.ExtensionContext, show: ShowChart) {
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
  }

  /** The inputs that ran in `terminal`, oldest first. */
  inputsOf(terminal: vscode.Terminal): readonly Input[] {
    return this.#inputs.get(terminal)?.all ?? [];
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

  async #take(hello: Hello, method: string, message: { input: number }): Promise<void> {
    let found = this.#terminals.get(hello);
    if (found === undefined) {
      found = terminalOf(hello.process);
      this.#terminals.set(hello, found);
    }
    const terminal = await found;
    if (terminal === undefined || terminal.exitStatus !== undefined) {
      return;
    }
    this.#secrets.set(terminal, hello.secret);
    if (method === "r8/chart") {
      const { document, title, lines } = message as Drawn;
      await this.#show(document, { title, line: lines?.[0] });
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
