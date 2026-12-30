/** The script that draws the charts, which a page loads with its first one. */

import type { Format } from "./state.ts";

type Charts = {
  add(element: HTMLElement, document: string): void;
  remove(element: HTMLElement): void;
  image(element: HTMLElement, format: Format): string;
};

/** A chart that a page draws once its script is there. */
export type PageChart = {
  /** The chart as an image, an SVG's text or a PNG in base64, or an error that says why not. */
  image(format: Format): string;
  dispose(): void;
};

let charts: Promise<Charts> | undefined;

/** Loads `charts.js`, which stands beside this script, with the first chart. */
function loadCharts(): Promise<Charts> {
  const script = new URL("charts.js", import.meta.url).href;
  charts ??= import(script).then((module: { charts: Charts }) => module.charts);
  return charts;
}

const reason = (error: unknown) => (error instanceof Error ? error.message : String(error));

/**
 * Draws the chart of `text` in `place`, at the size of the place and in the colors of the page,
 * and calls `drawn` then. `say` gets the reason where the script did not load.
 */
export function drawChart(place: HTMLElement, text: string, say: (message: string) => void, drawn = () => {}): PageChart {
  let isGone = false;
  let loaded: Charts | undefined;
  loadCharts().then(
    (of) => {
      if (isGone) return;
      loaded = of;
      of.add(place, text);
      drawn();
    },
    (error: unknown) => {
      // The next chart loads the script again.
      charts = undefined;
      const what = "The chart was not drawn, because a part of this page did not load.";
      if (!isGone) say(`${what} Check your connection, and run the statement again. (${reason(error)})`);
    },
  );
  return {
    image(format) {
      if (!loaded) throw new Error("It is still being drawn. Save it again in a moment.");
      return loaded.image(place, format);
    },
    dispose() {
      isGone = true;
      loaded?.remove(place);
    },
  };
}
