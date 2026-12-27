// The view "Values": the names of the session in r8's terminal, and the columns of its
// tables. The editor asks a view for its rows only while the view is visible.

import * as vscode from "vscode";
import type { Channel } from "../channel.ts";
import { type Columns, columnRows, type Row, rowOf, STEP, type Values } from "./rows.ts";

const VIEW = "r8.values";
const MORE = "r8.showMoreColumns";

/** Runs a statement in a terminal of r8. */
export type Run = (terminal: vscode.Terminal, statement: string) => void;

export function registerValues(context: vscode.ExtensionContext, channel: Channel, run: Run): void {
  const values = new ValuesView(channel);
  context.subscriptions.push(
    values,
    vscode.commands.registerCommand(MORE, (name: string) => values.showMore(name)),
    // The list follows once r8 has run the statement.
    vscode.commands.registerCommand("r8.removeValue", (row?: Row) => {
      if (row?.isValue && values.terminal !== undefined) {
        run(values.terminal, `remove(${row.label})`);
      }
    }),
  );
}

class ValuesView implements vscode.TreeDataProvider<Row>, vscode.Disposable {
  readonly #channel: Channel;
  readonly #changed = new vscode.EventEmitter<void>();
  readonly #view: vscode.TreeView<Row>;
  readonly #held: vscode.Disposable[];
  /** The terminal of r8 that was in front last. */
  #terminal: vscode.Terminal | undefined;
  /** The number of columns shown of each table that shows more than the first ones. */
  readonly #limits = new Map<string, number>();

  readonly onDidChangeTreeData = this.#changed.event;

  constructor(channel: Channel) {
    this.#channel = channel;
    this.#view = vscode.window.createTreeView(VIEW, { treeDataProvider: this });
    this.#held = [
      this.#view,
      this.#changed,
      this.#view.onDidCollapseElement(({ element }) => this.#limits.delete(element.label)),
      vscode.window.onDidChangeActiveTerminal(() => this.#follow()),
      channel.onDidChangeSessions(() => this.#follow()),
      channel.onDidChange(({ terminal, input }) => {
        if (terminal === this.#terminal) {
          this.#mark();
          if (input.hasEnded) {
            this.#changed.fire();
          }
        }
      }),
    ];
    this.#follow();
  }

  get terminal(): vscode.Terminal | undefined {
    return this.#terminal;
  }

  dispose(): void {
    for (const each of this.#held) {
      each.dispose();
    }
  }

  showMore(name: string): void {
    this.#limits.set(name, (this.#limits.get(name) ?? STEP) + STEP);
    this.#changed.fire();
  }

  getTreeItem(row: Row): vscode.TreeItem {
    const { Collapsed, None } = vscode.TreeItemCollapsibleState;
    const item = new vscode.TreeItem(row.label, row.opens === undefined ? None : Collapsed);
    item.id = row.id;
    item.description = row.description;
    item.tooltip = row.tooltip;
    item.contextValue = row.isValue ? "value" : undefined;
    if (row.opens !== undefined) {
      item.command = { command: "r8.viewTable", title: "View Table", arguments: [row.opens, this.#terminal] };
    }
    if (row.more !== undefined) {
      item.command = { command: MORE, title: row.label, arguments: [row.more] };
    }
    return item;
  }

  async getChildren(row?: Row): Promise<Row[]> {
    const terminal = this.#terminal;
    if (terminal === undefined) {
      return [];
    }
    if (row?.opens !== undefined) {
      const ask = (name: string, from: number) =>
        this.#channel.ask<Columns>(terminal, "r8/columns", { name, from });
      return columnRows(row.opens, this.#limits.get(row.opens) ?? STEP, ask);
    }
    const answer = await this.#channel.ask<Values>(terminal, "r8/values", {});
    if (terminal === this.#terminal) {
      this.#view.message = answer?.message ?? undefined;
    }
    return answer?.values.map(rowOf) ?? [];
  }

  /** Tells the menus whether the session shown runs a statement, during which no name of the
   * list can be removed. */
  #mark(): void {
    const isRunning = this.#terminal !== undefined && this.#channel.isRunning(this.#terminal);
    void vscode.commands.executeCommand("setContext", "r8.isRunning", isRunning);
  }

  /** Shows the session of the terminal in front, or else goes on with the one shown. */
  #follow(): void {
    const { sessions } = this.#channel;
    const last = this.#terminal;
    const shown = [vscode.window.activeTerminal, last].find((t) => t && sessions.includes(t));
    this.#terminal = shown ?? sessions[0];
    void vscode.commands.executeCommand("setContext", "r8.hasSession", this.#terminal !== undefined);
    this.#mark();
    // The terminals of r8 share one name, and VS Code writes each word of a title with a
    // capital letter, a name too.
    const place = sessions.findIndex((t) => t === this.#terminal) + 1;
    this.#view.title = sessions.length > 1 ? `Values, terminal ${place}/${sessions.length}` : "Values";
    if (this.#terminal !== last) {
      this.#limits.clear();
      this.#view.message = undefined;
      this.#changed.fire();
    }
  }
}
