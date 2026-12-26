// The charts of a notebook on a page of Jupyter's or Quarto's. The kernel sends this script,
// packed with its libraries, once a session, and each chart as an element with the class
// `r8-chart`, whose identifier and stored document a script of its own adds to the queue
// `r8charts`. Charts that the page added before this script, or after it, are drawn alike.

import type { Look } from "../page/draw.ts";
import { chartsOf, faultText } from "./cells.ts";

type Added = [id: string, document: string];
declare global {
  var r8charts: { push(added: Added): unknown } | undefined;
}

/** The red, the green, and the blue of a color of a style, and its opacity, up to 255. */
function parts(color: string): Uint8ClampedArray {
  const canvas = document.createElement("canvas");
  canvas.width = canvas.height = 1;
  const context = canvas.getContext("2d") as CanvasRenderingContext2D;
  context.fillStyle = color;
  context.fillRect(0, 0, 1, 1);
  return context.getImageData(0, 0, 1, 1).data;
}

/** The background that the page shows behind `element`, and the scheme that reads on it. */
function lookOf(element: Element): Look {
  for (let at: Element | null = element.parentElement; at; at = at.parentElement) {
    const [red = 0, green = 0, blue = 0, opacity = 0] = parts(getComputedStyle(at).backgroundColor);
    if (opacity === 255) {
      const isDark = 0.299 * red + 0.587 * green + 0.114 * blue < 128;
      return { scheme: isDark ? "dark" : "light", background: `rgb(${red}, ${green}, ${blue})` };
    }
  }
  return { scheme: "light", background: "#ffffff" };
}

const charts = chartsOf({
  lookOf,
  unknown: (type) =>
    `This version of r8 cannot draw a chart of the type "${type}". Update r8, and run the notebook again.`,
  fault: (type, reason) => faultText("r8", type, reason),
});

function add([id, text]: Added): void {
  const element = document.getElementById(id);
  if (element) {
    charts.add(element, text);
  }
}

const waiting = Array.isArray(globalThis.r8charts) ? (globalThis.r8charts as Added[]) : [];
globalThis.r8charts = { push: add };
waiting.forEach(add);
