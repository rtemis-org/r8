// What the pages of the editor share: its colors, and the text for a chart that it cannot draw.

import type { Look } from "./draw.ts";

/** The editor's scheme, and the color behind the page: the first of the colors `names` that
 * the theme states. */
export function editorLook(...names: string[]): Look {
  const { classList } = document.body;
  const isDark =
    classList.contains("vscode-dark") ||
    (classList.contains("vscode-high-contrast") && !classList.contains("vscode-high-contrast-light"));
  const style = getComputedStyle(document.documentElement);
  const background = names.map((name) => style.getPropertyValue(name).trim()).find(Boolean);
  return isDark
    ? { scheme: "dark", background: background ?? "#181818" }
    : { scheme: "light", background: background ?? "#ffffff" };
}

export const unknownText = (type: string) =>
  `This version of r8's extension for the editor cannot draw a chart of the type "${type}". Update the extension.`;
