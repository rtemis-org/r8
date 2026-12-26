// The names of the terminals, each with the title of its session.

import * as vscode from "vscode";
import type { Channel } from "./channel.ts";

/** Names each terminal by the title of its session. VS Code renames the active terminal
 * alone, so any other one gets its name once it is active. */
export function registerTitles(context: vscode.ExtensionContext, channel: Channel): void {
  const waiting = new Map<vscode.Terminal, string>();
  const rename = (terminal?: vscode.Terminal) => {
    const name = terminal && waiting.get(terminal);
    if (terminal !== undefined && name !== undefined && terminal === vscode.window.activeTerminal) {
      waiting.delete(terminal);
      void vscode.commands.executeCommand("workbench.action.terminal.renameWithArg", { name });
    }
  };
  context.subscriptions.push(
    channel.onDidTitle(({ terminal, title }) => {
      waiting.set(terminal, title === null ? "r8" : `r8: ${title}`);
      rename(terminal);
    }),
    vscode.window.onDidChangeActiveTerminal(rename),
    vscode.window.onDidCloseTerminal((terminal) => waiting.delete(terminal)),
  );
}
