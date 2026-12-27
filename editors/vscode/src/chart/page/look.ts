// What the pages of the editor share: its colors, and the text for a chart that it cannot draw.

import type { Look } from "./draw.ts";

/** The red, the green, and the blue of a color of a style, and its opacity, up to 255. */
export function channelsOf(color: string): Uint8ClampedArray {
  const canvas = document.createElement("canvas");
  canvas.width = canvas.height = 1;
  const context = canvas.getContext("2d") as CanvasRenderingContext2D;
  context.fillStyle = color;
  context.fillRect(0, 0, 1, 1);
  return context.getImageData(0, 0, 1, 1).data;
}

/** The color of `channels` as `#rrggbb`, or as `#rrggbbaa` where it is not opaque: the form that
 * the ramp of a heatmap reads. */
export function hexOf(channels: Iterable<number>): string {
  const digits = Array.from(channels, (channel) => channel.toString(16).padStart(2, "0"));
  return `#${digits.join("").replace(/^(.{6})ff$/, "$1")}`;
}

/** The editor's scheme, and the color behind the page: the first of the colors `names` that
 * the theme states. */
export function editorLook(...names: string[]): Look {
  const { classList } = document.body;
  const isDark =
    classList.contains("vscode-dark") ||
    (classList.contains("vscode-high-contrast") && !classList.contains("vscode-high-contrast-light"));
  const style = getComputedStyle(document.documentElement);
  const background = names.map((name) => style.getPropertyValue(name).trim()).find(Boolean);
  const scheme = isDark ? "dark" : "light";
  return { scheme, background: hexOf(channelsOf(background ?? (isDark ? "#181818" : "#ffffff"))) };
}

export const unknownText = (type: string) =>
  `This version of r8's extension for the editor cannot draw a chart of the type "${type}". Update the extension.`;
