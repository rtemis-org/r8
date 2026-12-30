// The view "Language Server": the state of the server `r8 lsp` in one line, and the commands
// that start and stop it.

import * as vscode from "vscode";
import {
  CloseAction,
  ErrorAction,
  type ErrorHandler,
  LanguageClient,
  type LanguageClientOptions,
  State,
} from "vscode-languageclient/node";
import type { Runnable } from "../extension.ts";
import { type Opened, ServerControl, type ServerState } from "./control.ts";

const VIEW = "r8.server";

/** The end of a server that nothing asked for. */
const ENDED = "The language server ended by itself and was not started again. Its log can say why.";

const ENDED_AT_START = "The language server ended as it started. Its log can say why.";

/** A client that leaves the messages of its start to the view, and writes them to the log. */
class Client extends LanguageClient {
  isStarted = false;

  override error(message: string, data?: unknown, showNotification?: boolean | "force"): void {
    super.error(message, data, this.isStarted ? showNotification : false);
  }
}

export type Server = ServerControl<LanguageClient>;

/** Registers the view and its commands. `find` gives the program, `options` those of a client, and
 * `changed` takes each start and each end. */
export function registerServer(
  context: vscode.ExtensionContext,
  find: () => Promise<Runnable>,
  options: () => LanguageClientOptions,
  changed: (client: LanguageClient | undefined) => void,
): Server {
  // One log for every server of the window, so that it holds why the last one ended.
  const log = vscode.window.createOutputChannel("r8 Language Server", { log: true });
  const row = new StateRow();
  const open = (tell: (state: ServerState) => void) => opened(log, find, options(), tell);
  const server: Server = new ServerControl(open, (state) => {
    row.show(state);
    if (state.kind === "failed") {
      log.error(state.reason);
      void offer(state.reason);
    }
    if (state.kind !== "starting") {
      changed(server.client);
    }
  });
  row.show(server.state);
  const command = (name: string, run: () => unknown) => vscode.commands.registerCommand(name, run);
  context.subscriptions.push(
    log,
    row,
    vscode.window.registerTreeDataProvider(VIEW, row),
    command("r8.startServer", () => server.start()),
    command("r8.restartServer", () => server.restart()),
    command("r8.stopServer", () => server.stop()),
    command("r8.showServerLog", () => log.show()),
  );
  return server;
}

/** States why the server does not run, with the log and the setting of the program. */
async function offer(reason: string): Promise<void> {
  const [settings, show] = ["Open Settings", "Show Log"];
  const chosen = await vscode.window.showErrorMessage(reason, settings, show);
  if (chosen === settings) {
    await vscode.commands.executeCommand("workbench.action.openSettings", "r8.path");
  } else if (chosen === show) {
    await vscode.commands.executeCommand("r8.showServerLog");
  }
}

async function opened(
  log: vscode.LogOutputChannel,
  find: () => Promise<Runnable>,
  options: LanguageClientOptions,
  tell: (state: ServerState) => void,
): Promise<Opened<LanguageClient> | { reason: string }> {
  const { program, fault } = await find();
  if (program === undefined) {
    return { reason: fault };
  }
  let hasEnded = false;
  let usual: ErrorHandler | undefined;
  const client: Client = new Client(
    "r8",
    "r8",
    { command: program, args: ["lsp"] },
    {
      ...options,
      outputChannel: log,
      initializationFailedHandler: () => false,
      errorHandler: {
        error: (...given) => usual?.error(...given) ?? { action: ErrorAction.Continue },
        // A server that ends as it starts would end again.
        closed: async () => {
          const next = client.isStarted ? await usual?.closed() : undefined;
          const action = next?.action ?? CloseAction.DoNotRestart;
          hasEnded = true;
          if (client.isStarted) {
            const isOver = action === CloseAction.DoNotRestart;
            tell(isOver ? { kind: "failed", reason: ENDED } : { kind: "starting" });
          }
          return { action, message: next?.message, handled: true };
        },
      },
    },
  );
  usual = client.createDefaultErrorHandler();
  const running = (): ServerState => ({
    kind: "running",
    version: client.initializeResult?.serverInfo?.version ?? "",
    program,
  });
  try {
    await client.start();
  } catch (e) {
    await client.dispose().catch(() => {});
    const told = e instanceof Error ? e.message : String(e);
    return { reason: hasEnded ? ENDED_AT_START : `The language server did not start. Its log can say why. The error was: ${told}` };
  }
  client.isStarted = true;
  const listener = client.onDidChangeState(({ newState }) => {
    // `closed` tells of each end.
    if (newState === State.Running) {
      tell(running());
    } else if (newState === State.StartFailed) {
      tell({ kind: "failed", reason: ENDED });
    }
  });
  const close = async () => {
    listener.dispose();
    await client.dispose();
  };
  return { client, state: running(), close };
}

/** The one line of the view. */
class StateRow implements vscode.TreeDataProvider<ServerState>, vscode.Disposable {
  readonly #changed = new vscode.EventEmitter<void>();
  readonly onDidChangeTreeData = this.#changed.event;
  #state: ServerState = { kind: "stopped" };

  dispose(): void {
    this.#changed.dispose();
  }

  show(state: ServerState): void {
    this.#state = state;
    // The buttons of the view follow the state.
    void vscode.commands.executeCommand("setContext", "r8.serverState", state.kind);
    this.#changed.fire();
  }

  getChildren(state?: ServerState): ServerState[] {
    return state === undefined && vscode.workspace.isTrusted ? [this.#state] : [];
  }

  getTreeItem(state: ServerState): vscode.TreeItem {
    const { label, icon, description, tooltip } = rowOf(state);
    const item = new vscode.TreeItem(label);
    item.iconPath = new vscode.ThemeIcon(icon);
    item.description = description;
    item.tooltip = tooltip;
    if (state.kind === "failed") {
      item.command = { command: "r8.showServerLog", title: "Show Log" };
    }
    return item;
  }
}

function rowOf(state: ServerState): { label: string; icon: string; description?: string; tooltip?: string } {
  switch (state.kind) {
    case "starting":
      return { label: "Starting", icon: "loading~spin" };
    case "running":
      return { label: "Running", icon: "pass", description: `r8 ${state.version}`, tooltip: state.program };
    case "stopped":
      return { label: "Stopped", icon: "circle-slash" };
    case "failed":
      return { label: "Failed", icon: "error", description: state.reason, tooltip: state.reason };
  }
}
