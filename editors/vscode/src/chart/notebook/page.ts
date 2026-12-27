// The charts of a notebook on a page of Jupyter's or Quarto's. The kernel sends this script,
// packed with its libraries, once a session, and each chart as an element with the class
// `r8-chart`, whose identifier and stored document a script of its own adds to the queue
// `r8charts`. Charts that the page added before this script, or after it, are drawn alike.

import type { Look } from "../page/draw.ts";
import { channelsOf, hexOf } from "../page/look.ts";
import { chartsOf, faultText } from "./cells.ts";

type Added = [id: string, document: string];
declare global {
  var r8charts: { push(added: Added): unknown } | undefined;
}

/** The background that the page shows behind `element`, and the scheme that reads on it. */
function lookOf(element: Element): Look {
  for (let at: Element | null = element.parentElement; at; at = at.parentElement) {
    const color = channelsOf(getComputedStyle(at).backgroundColor);
    const [red = 0, green = 0, blue = 0, opacity = 0] = color;
    if (opacity === 255) {
      const isDark = 0.299 * red + 0.587 * green + 0.114 * blue < 128;
      return { scheme: isDark ? "dark" : "light", background: hexOf(color) };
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
