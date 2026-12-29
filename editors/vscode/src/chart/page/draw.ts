// A chart's document drawn by the builders of `@rtemis/draw` and ECharts.

import {
  appendLayers,
  applyRepelLabels,
  aspectHints,
  builders,
  darkThemeTokens,
  fit,
  fitAspectBox,
  fitEndpointLabels,
  heatmapHints,
  layoutSurvivalRisk,
  lightThemeTokens,
  registerRenderers,
  themeOption,
} from "@rtemis/draw";
import * as echarts from "echarts";
import type { Format } from "../../../../../web/src/charts/state.ts";

registerRenderers(echarts as never);

export type Request = {
  type: string;
  data: never;
  config: Record<string, unknown>;
  appearance?: Record<string, unknown>;
  layers?: never;
};

export type Look = { scheme: "light" | "dark"; background: string };
export type Size = { width: number; height: number };

/** Types whose layout, or whose library, a page needs code of its own for. */
const UNDRAWN = ["a3", "confusion", "scatter3d"];

/** The document in `text`, or an error whose text `unknown` gives for a type that the page
 * cannot draw, with what the reader can do there. */
export function requestOf(text: string, unknown: (type: string) => string): Request {
  const request = JSON.parse(text) as Request;
  if (!Object.hasOwn(builders, request.type) || UNDRAWN.includes(request.type)) {
    throw new Error(unknown(request.type));
  }
  return request;
}

/** Draws `request` on `surface`, or in memory as an SVG where there is none. A still chart is
 * complete when this returns. Any other one grows over the frames that follow, of which the
 * system gives none to a window behind another one. */
export function draw(
  surface: HTMLElement | null,
  request: Request,
  look: Look,
  size: Size,
  isStill = surface === null,
) {
  const { type, data, config } = request;
  const tokens = (look.scheme === "dark" ? darkThemeTokens : lightThemeTokens)({
    bg_color: look.background,
  });
  const theme = themeOption(tokens);
  const appearance = {
    ...request.appearance,
    dark: look.scheme === "dark",
    background: look.background,
    neutral: tokens.neutral_color,
    a3: tokens.a3,
  };
  const build = builders[type as keyof typeof builders] as unknown as (
    data: never,
    config: object,
    appearance: object,
  ) => Record<string, unknown>;
  const option = appendLayers({ ...build(data, config, appearance) }, request.layers) as Record<
    string,
    unknown
  >;
  // The theme paints the background.
  delete option["backgroundColor"];
  applyRepelLabels(option);
  // The table under survival curves stands by the sizes of the theme's text.
  layoutSurvivalRisk(option, tokens);
  if (isStill) {
    option["animation"] = false;
    option["series"] = [option["series"] ?? []].flat().map((s) => ({ ...s, progressive: 0 }));
  }
  // A pane is narrow, and cuts off what stands outside of it.
  if (option["tooltip"]) {
    option["tooltip"] = { ...option["tooltip"], confine: true };
  }
  const aspectOf = aspectHints[type as keyof typeof aspectHints] as
    | ((option: object, config: object) => Parameters<typeof fitAspectBox>[1] | null)
    | undefined;
  const aspect = aspectOf?.(option, config) ?? null;
  if (aspect) {
    fitAspectBox(option, aspect, size.width, size.height);
  }
  const hints = { aspect, heatmap: type === "heatmap" ? heatmapHints(data, config) : null };
  const chart = echarts.init(surface, theme, {
    ...size,
    ...(surface === null ? { renderer: "svg", ssr: true } : { renderer: "canvas" }),
  });
  chart.setOption(option);
  const isScale = type === "heatmap" || type === "spectrogram";
  const place = () => {
    fit(echarts as never, chart as never, {
      type,
      option,
      hints,
      // A legend stands where the config puts it, or else above the plot.
      members: {
        position: (config["legend_position"] as string | null | undefined) ?? "top",
        placement: (config["legend_placement"] as string | null | undefined) ?? "outside",
        title: (config["legend_title"] as string | null | undefined) ?? null,
        target: isScale ? "visualMap" : null,
      },
      bounded: true,
    });
  };
  place();
  for (const event of ["datazoom", "restore"]) {
    chart.on(event, () => fitEndpointLabels(chart as never, { option }));
  }
  return {
    chart,
    option,
    /** Fits the chart to `size`, with the zoom and the groups that the reader chose, or gives
     * false where it must be drawn again. */
    resize(size: Size): boolean {
      if (aspect !== null) {
        return false;
      }
      chart.resize(size);
      place();
      return true;
    },
  };
}

/** The chart of `request` as an image on white in the light theme, an SVG's text or a PNG in
 * base64 at twice the size. */
export function imageOf(request: Request, size: Size, format: Format): string {
  const paper: Look = { scheme: "light", background: "#ffffff" };
  if (format === "svg") {
    const { chart } = draw(null, request, paper, size);
    const svg = chart.renderToSVGString();
    chart.dispose();
    return svg;
  }
  const { chart } = draw(document.createElement("div"), request, paper, size, true);
  const url = chart.getDataURL({ type: "png", pixelRatio: 2, backgroundColor: paper.background });
  chart.dispose();
  return url.slice(url.indexOf(",") + 1);
}

/** Why a chart that a page did not draw gives no image. */
export const NO_IMAGE = "It could not be drawn, and the pane shows the reason.";
