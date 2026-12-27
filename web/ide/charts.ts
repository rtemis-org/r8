/** The charts of the page, which it loads with the first one. */

import { chartsOf, faultText } from "../../editors/vscode/src/chart/notebook/cells.ts";

const pixel = new OffscreenCanvas(1, 1).getContext("2d", { willReadFrequently: true });

/** The red, green, blue, and opacity of a color in any form that CSS has, from 0 to 255. */
function rgbOf(color: string): Uint8ClampedArray {
  if (!pixel) return new Uint8ClampedArray(4);
  pixel.clearRect(0, 0, 1, 1);
  pixel.fillStyle = color;
  pixel.fillRect(0, 0, 1, 1);
  return pixel.getImageData(0, 0, 1, 1).data;
}

/** The color behind `element`: that of the first element around it with one, or white. */
function groundOf(element: Element | null): Uint8ClampedArray {
  for (let of = element; of; of = of.parentElement) {
    const color = rgbOf(getComputedStyle(of).backgroundColor);
    if (color[3] === 255) return color;
  }
  return rgbOf("white");
}

/** Draws on the background that the page has behind the chart, in its scheme. */
export const charts = chartsOf({
  lookOf: (element) => {
    const [ground, text] = [groundOf(element), rgbOf(getComputedStyle(element).color)];
    const light = ([red, green, blue]: Uint8ClampedArray) => Number(red) + Number(green) + Number(blue);
    const background = `rgb(${[...ground.slice(0, 3)].join(", ")})`;
    return { scheme: light(ground) < light(text) ? "dark" : "light", background };
  },
  unknown: (type) => `This page cannot draw a chart of the type "${type}". The statement ran, and its other results are here.`,
  fault: (type, reason) => faultText("r8's page", type, reason),
});
