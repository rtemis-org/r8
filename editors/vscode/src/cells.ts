// The buttons "Run Cell" and "Run Above" over each line `# %%` of a script.

import * as vscode from "vscode";
import { cellsAmong } from "./text.ts";

/** Gives the cells and the sections of a document in their order, as the server states
 * them, and none where no server runs. */
type PartsOf = (document: vscode.TextDocument) => Promise<vscode.Range[]>;

export class Cells implements vscode.CodeLensProvider, vscode.Disposable {
  readonly #changed = new vscode.EventEmitter<void>();
  readonly onDidChangeCodeLenses = this.#changed.event;
  readonly #partsOf: PartsOf;

  constructor(partsOf: PartsOf) {
    this.#partsOf = partsOf;
  }

  dispose(): void {
    this.#changed.dispose();
  }

  /** Asks for the cells again, from a server that has started. */
  refresh(): void {
    this.#changed.fire();
  }

  async provideCodeLenses(document: vscode.TextDocument): Promise<vscode.CodeLens[]> {
    const { version } = document;
    const parts = await this.#partsOf(document);
    if (document.version !== version) {
      return [];
    }
    const lines = parts.map((p) => document.lineAt(p.start.line).text);
    return cellsAmong(lines).flatMap((place) => {
      const part = parts[place]!;
      const at = new vscode.Range(part.start, part.start);
      const lens = (title: string, command: string, range: vscode.Range) =>
        new vscode.CodeLens(at, { title, command, arguments: [range, document] });
      const above = new vscode.Range(new vscode.Position(0, 0), part.start);
      const run = lens("Run Cell", "r8.runCell", part);
      return place === 0 ? [run] : [run, lens("Run Above", "r8.runAbove", above)];
    });
  }
}
