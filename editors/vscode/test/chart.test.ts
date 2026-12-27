// The documents of charts, drawn in memory as the page draws them.

import assert from "node:assert/strict";
import { test } from "node:test";
import { draw, type Look, requestOf } from "../src/chart/page/draw.ts";
import { hexOf } from "../src/chart/page/look.ts";
import { CHARTS, HOSTILE } from "./charts.ts";

const LIGHT: Look = { scheme: "light", background: "#ffffff" };
const SIZE = { width: 400, height: 400 };

function svgOf(document: object, look = LIGHT): string {
  const { chart } = draw(null, requestOf(JSON.stringify(document), String), look, SIZE);
  const svg = chart.renderToSVGString();
  chart.dispose();
  return svg;
}

test("each stored document is drawn with its texts", () => {
  for (const [name, { document, texts }] of Object.entries(CHARTS)) {
    const svg = svgOf(document);
    for (const text of texts) {
      assert.ok(svg.includes(`>${text}</text>`), `${name} shows ${text}`);
    }
  }
});

test("a dark editor gives light texts on its own background", () => {
  const dark = svgOf(CHARTS.scatter.document, { scheme: "dark", background: "#123456" });
  assert.ok(dark.includes("#123456"));
  assert.notEqual(dark, svgOf(CHARTS.scatter.document));
});

test("the background of a page reaches the ramp of a heatmap in the form that it reads", () => {
  assert.equal(hexOf([24, 5, 255, 255]), "#1805ff");
  assert.equal(hexOf([24, 5, 255, 128]), "#1805ff80");
  svgOf(CHARTS.heatmap.document, { scheme: "dark", background: hexOf([24, 24, 24, 255]) });
});

test("a text of the data never becomes a part of the page", () => {
  assert.ok(!svgOf(HOSTILE).includes("<img"));
  const { chart, option } = draw(null, requestOf(JSON.stringify(HOSTILE), String), LIGHT, SIZE);
  const { formatter } = option["tooltip"] as { formatter: (point: object) => string };
  const [series] = option["series"] as { name: string; data: { name: string; value: number[] }[] }[];
  const point = series?.data[0];
  const tooltip = formatter({ ...point, seriesName: series?.name, marker: "" });
  chart.dispose();
  assert.equal(tooltip.split("&lt;img src=x onerror=alert(1)&gt;").length, 5, tooltip);
  assert.ok(!tooltip.includes("<img"));
});

test("a type that the page cannot draw is named", () => {
  for (const type of ["scatter3d", "sketch", "toString"]) {
    assert.throws(() => requestOf(JSON.stringify({ type }), (of) => `"${of}"`), new RegExp(`"${type}"`));
  }
});
