// The page of the pane: it shows one chart in the editor's colors, and gives it as an image.

import type { Format, FromPage, ToPage } from "../messages.ts";
import { draw, type Look, type Request, requestOf } from "./draw.ts";

declare function acquireVsCodeApi(): { postMessage(message: FromPage): void };

const EMPTY = "No chart is shown yet. A statement that draws a chart shows it here.";

const editor = acquireVsCodeApi();
const element = (id: string) => document.getElementById(id) as HTMLElement;
const [title, text, surface] = [element("title"), element("text"), element("chart")];

let request: Request | undefined;
let drawn: ReturnType<typeof draw> | undefined;

/** The editor's scheme and the color behind the page. */
function look(): Look {
  const { classList, dataset } = document.body;
  const isDark =
    classList.contains("vscode-dark") ||
    (classList.contains("vscode-high-contrast") && !classList.contains("vscode-high-contrast-light"));
  const name = `--vscode-${dataset["place"]}-background`;
  const background = getComputedStyle(document.documentElement).getPropertyValue(name).trim();
  return isDark
    ? { scheme: "dark", background: background || "#181818" }
    : { scheme: "light", background: background || "#ffffff" };
}

const size = () => ({ width: surface.clientWidth, height: surface.clientHeight });

/** Shows `message` in the chart's place, or the chart where there is none. */
function say(message: string): void {
  text.textContent = message;
  text.hidden = message === "";
  surface.hidden = message !== "";
}

const reason = (error: unknown) => (error instanceof Error ? error.message : String(error));

function redraw(): void {
  drawn?.chart.dispose();
  drawn = undefined;
  if (request === undefined) {
    return;
  }
  say("");
  // A hidden page has no size, and is drawn once it has one.
  if (size().width === 0 || size().height === 0) {
    return;
  }
  try {
    drawn = draw(surface, request, look(), size());
  } catch (error) {
    say(
      `This ${request.type} chart could not be drawn. The error is in r8's extension for the ` +
        "editor, not in your statement. Report it at https://github.com/rtemis-org/r8/issues, " +
        `and include this text: "${reason(error)}"`,
    );
  }
}

function show(chart: Extract<ToPage, { show: unknown }>["show"]): void {
  title.textContent = [chart?.place, chart?.title].filter(Boolean).join(" · ");
  title.hidden = title.textContent === "";
  request = undefined;
  let fault = chart === null ? EMPTY : "";
  try {
    request = chart === null ? undefined : requestOf(chart.document);
  } catch (error) {
    fault = reason(error);
  }
  redraw();
  if (request === undefined) {
    say(fault);
  }
}

/** The shown chart as an image on white in the light theme, an SVG's text or a PNG in
 * base64 at twice the size. */
function image(format: Format): string {
  if (request === undefined || drawn === undefined) {
    throw new Error("It could not be drawn, and the pane shows the reason.");
  }
  const paper: Look = { scheme: "light", background: "#ffffff" };
  if (format === "svg") {
    const { chart } = draw(null, request, paper, size());
    const svg = chart.renderToSVGString();
    chart.dispose();
    return svg;
  }
  const { chart } = draw(document.createElement("div"), request, paper, size(), true);
  const url = chart.getDataURL({ type: "png", pixelRatio: 2, backgroundColor: paper.background });
  chart.dispose();
  return url.slice(url.indexOf(",") + 1);
}

window.addEventListener("message", ({ data }: MessageEvent<ToPage>) => {
  if ("show" in data) {
    show(data.show);
    return;
  }
  try {
    editor.postMessage({ saved: image(data.save) });
  } catch (error) {
    editor.postMessage({ fault: reason(error) });
  }
});

let frame = 0;
new ResizeObserver(() => {
  cancelAnimationFrame(frame);
  frame = requestAnimationFrame(() => {
    const { width, height } = size();
    if (width > 0 && height > 0 && !drawn?.resize({ width, height })) {
      redraw();
    }
  });
}).observe(surface);

new MutationObserver(redraw).observe(document.body, { attributeFilter: ["class"] });

editor.postMessage({ ready: true });
