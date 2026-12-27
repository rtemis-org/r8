/** The charts of the page, which it loads with the first one. */

import { chartsOf, faultText } from "../../editors/vscode/src/chart/notebook/cells.ts";

/** Draws on the page's own background, in its scheme. */
export const charts = chartsOf({
  lookOf: () => {
    const { backgroundColor, color } = getComputedStyle(document.documentElement);
    const light = (of: string) => (of.match(/[\d.]+/g) ?? []).slice(0, 3).reduce((sum, n) => sum + Number(n), 0);
    return { scheme: light(backgroundColor) < light(color) ? "dark" : "light", background: backgroundColor };
  },
  unknown: (type) => `This page cannot draw a chart of the type "${type}". The statement ran, and its other results are here.`,
  fault: (type, reason) => faultText("r8's page", type, reason),
});
