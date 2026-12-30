// The charts in the cells of a notebook, for a page of Jupyter's or Quarto's and for the editor.

import type { Format } from "../../../../../web/src/charts/state.ts";
import { draw, imageOf, type Look, NO_IMAGE, type Request, requestOf } from "../page/draw.ts";

/** What a page gives: the colors behind an element, and what stands in place of a chart. */
export type Place = {
  lookOf(element: Element): Look;
  /** The page cannot draw a chart of `type`. */
  unknown(type: string): string;
  /** A chart of `type` failed with the text `reason`. */
  fault(type: string, reason: string): string;
};

type Chart = { request: Request; look?: Look; drawn?: ReturnType<typeof draw> };

/** The height of a chart, in pixels. Its width is the output's. */
const HEIGHT = 400;

const reason = (error: unknown) => (error instanceof Error ? error.message : String(error));

/** The charts of a page, each in an element of its own with the class `r8-chart`. */
export function chartsOf(place: Place) {
  /** The chart of each element, which goes with the element once the page lets it go. */
  const charts = new WeakMap<Element, Chart>();
  const sizes = new ResizeObserver((entries) => {
    requestAnimationFrame(() => entries.forEach(({ target }) => show(target as HTMLElement)));
  });

  function clear(chart: Chart | undefined): void {
    chart?.drawn?.chart.dispose();
    delete chart?.drawn;
  }

  /** Shows `message` in the place of a chart, which stays there. */
  function say(element: HTMLElement, message: string): void {
    remove(element);
    element.style.height = "";
    element.textContent = message;
  }

  /** Draws the chart of `element` for its size and its page, or draws it anew where they
   * changed. An element without a size, as in a hidden tab, is drawn once it has one. */
  function show(element: HTMLElement): void {
    const chart = charts.get(element);
    if (!chart) {
      return;
    }
    // JupyterLab takes a cell that is out of sight from the page, and puts it back later.
    if (!element.isConnected) {
      clear(chart);
      return;
    }
    const size = { width: element.clientWidth, height: element.clientHeight };
    if (size.width === 0 || size.height === 0) {
      return;
    }
    const look = place.lookOf(element);
    const isSame = look.scheme === chart.look?.scheme && look.background === chart.look.background;
    if (isSame && chart.drawn?.resize(size)) {
      return;
    }
    clear(chart);
    chart.look = look;
    try {
      element.replaceChildren();
      chart.drawn = draw(element, chart.request, look, size);
    } catch (error) {
      say(element, place.fault(chart.request.type, reason(error)));
    }
  }

  /** Draws the stored document `text` in `element`, in place of an earlier chart there. */
  function add(element: HTMLElement, text: string): void {
    remove(element);
    try {
      charts.set(element, { request: requestOf(text, place.unknown) });
    } catch (error) {
      say(element, reason(error));
      return;
    }
    element.classList.add("r8-chart");
    element.style.height = `${HEIGHT}px`;
    sizes.observe(element);
  }

  function remove(element: HTMLElement): void {
    clear(charts.get(element));
    charts.delete(element);
    sizes.unobserve(element);
  }

  /** The chart of `element` as an image, an SVG's text or a PNG in base64. */
  function image(element: HTMLElement, format: Format): string {
    const chart = charts.get(element);
    if (!chart?.drawn) {
      throw new Error(NO_IMAGE);
    }
    return imageOf(chart.request, { width: element.clientWidth, height: element.clientHeight }, format);
  }

  // A theme changes the attributes of the page's root or of its body.
  const themes = new MutationObserver(() => {
    requestAnimationFrame(() => document.querySelectorAll<HTMLElement>(".r8-chart").forEach(show));
  });
  for (const root of [document.documentElement, document.body]) {
    themes.observe(root, { attributes: true });
  }
  return { add, remove, image };
}

/** What stands in place of a chart that failed, whose fault is in `where`. */
export const faultText = (where: string, type: string, reason: string) =>
  `This ${type} chart could not be drawn. The error is in ${where}, not in your statement. ` +
  `Report it at https://github.com/rtemis-org/r8/issues, and include this text: "${reason}"`;
