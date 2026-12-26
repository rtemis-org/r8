// The renderer of the charts in a notebook of the editor, which loads this module where a cell
// gives an output of the type `application/vnd.r8.chart+json`.

import { editorLook, unknownText } from "../page/look.ts";
import { chartsOf, faultText } from "./cells.ts";

type Output = { id: string; text(): string };

export function activate() {
  /** The element of each output, by which the editor names it when it goes. */
  const shown = new Map<string, HTMLElement>();
  const charts = chartsOf({
    lookOf: () =>
      editorLook(
        "--vscode-notebook-outputContainerBackgroundColor",
        "--vscode-notebook-editorBackground",
        "--vscode-editor-background",
      ),
    unknown: unknownText,
    fault: (type, reason) => faultText("r8's extension for the editor", type, reason),
  });
  const remove = (id: string) => {
    const element = shown.get(id);
    if (element) {
      charts.remove(element);
      shown.delete(id);
    }
  };
  return {
    renderOutputItem(output: Output, element: HTMLElement): void {
      shown.set(output.id, element);
      charts.add(element, output.text());
    },
    /** Lets the output `id` go, or every output where the editor names none. */
    disposeOutputItem(id?: string): void {
      for (const one of id === undefined ? [...shown.keys()] : [id]) {
        remove(one);
      }
    },
  };
}
