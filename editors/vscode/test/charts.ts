// Stored documents of charts, as r8 sends them, and the texts that each must show.

const DAY = 86_400_000;

export const CHARTS = {
  scatter: {
    document: {
      type: "scatter",
      data: {
        columns: {
          age: [31, 45, 52, 60, 67, 74],
          crp: [1.2, 3.4, null, 8.1, 5.6, 12],
          site: ["north", "south", "north", "south", "north", "south"],
        },
        levels: { site: ["south", "north"] },
        types: {},
      },
      config: { x: "age", y: ["crp"], group: "site", xlab: "Age", ylab: "CRP (mg/L)" },
    },
    texts: ["south", "north", "Age", "CRP (mg/L)"],
  },
  "scatter with a fit": {
    document: {
      type: "scatter",
      data: {
        columns: { dose: [1, 2, 3], crp: [3, 5, 6] },
        fits: [
          {
            y: "crp",
            x: [1, 2, 3],
            fitted: [3.2, 4.7, 6.2],
            lower: [0.5, 3.1, 3.5],
            upper: [5.9, 6.3, 8.9],
            rsq: 0.964,
          },
        ],
      },
      config: { x: "dose", y: ["crp"], fit: "glm", rsq: true, caption: "Linear fit" },
    },
    texts: ["Fit (R² = 0.964)"],
  },
  line: {
    document: {
      type: "line",
      data: {
        columns: { day: [0, DAY, 2 * DAY, 3 * DAY], crp: [40, 22, 9, 4] },
        types: { day: "time" },
      },
      config: { x: "day", y: ["crp"], ylab: "CRP (mg/L)" },
    },
    texts: ["CRP (mg/L)"],
  },
  histogram: {
    document: {
      type: "histogram",
      data: {
        edges: [0, 5, 10, 15],
        samples: [
          { name: "north", n: 10, counts: [6, 3, 1] },
          { name: "south", n: 8, counts: [2, 4, 2] },
        ],
      },
      config: { xlab: "CRP (mg/L)", ylab: "Count" },
    },
    texts: ["north", "south", "Count"],
  },
  "histogram of dates": {
    document: {
      type: "histogram",
      data: {
        // The first days of three quarters and of the next one.
        edges: [Date.UTC(2026, 0), Date.UTC(2026, 3), Date.UTC(2026, 6), Date.UTC(2026, 9)],
        samples: [{ n: 16, counts: [8, 5, 3] }],
        types: { visit: "time" },
      },
      config: { x: "visit", xlab: "Visit", ylab: "Count" },
    },
    texts: ["2026", "Apr", "Jul", "Oct", "Visit", "Count"],
  },
  density: {
    document: {
      type: "density",
      data: {
        samples: [
          { name: "north", n: 3, x: [0, 2, 4, 6], y: [0.01, 0.2, 0.2, 0.01] },
          { name: "south", n: 2, x: [1, 3, 5, 7], y: [0.02, 0.21, 0.19, 0.02] },
        ],
      },
      config: { x: "crp", group: "site", xlab: "CRP", ylab: "Density", mode: "overlap" },
    },
    texts: ["north", "south", "CRP", "Density"],
  },
  bar: {
    document: {
      type: "bar",
      data: {
        columns: {
          site: ["north", "north", "south", "south"],
          crp: [4.1, 5.2, 7.7, 6.3],
          sex: ["F", "M", "F", "M"],
        },
      },
      config: { x: "site", y: ["crp"], group: "sex", ylab: "Mean CRP" },
    },
    texts: ["north", "south", "F", "M", "Mean CRP"],
  },
  boxplot: {
    document: {
      type: "boxplot",
      data: {
        variables: ["north", "south"],
        levels: ["F", "M"],
        cells: [
          { variable: "north", level: "F", stats: [1, 3, 5, 7, 9], n: 10, range: [1, 30], mean: 7.5, points: [{ value: 30, id: "4", index: 4 }] },
          { variable: "north", level: "M", stats: [2, 4, 6, 8, 10], n: 9, range: [2, 10], mean: 6, points: [] },
          { variable: "south", level: "F", stats: [1, 2, 3, 4, 5], n: 5, range: [1, 5], mean: 3, points: [] },
        ],
      },
      config: { xlab: "Site", ylab: "CRP", boxpoints: "outliers", mean_marker: true },
    },
    texts: ["north", "south", "F", "M", "Site", "CRP"],
  },
  violin: {
    document: {
      type: "boxplot",
      data: {
        variables: ["north", "south"],
        cells: [
          { variable: "north", stats: [1, 3, 5, 7, 9], n: 10, range: [1, 9], mean: 5, profile: { position: [1, 5, 9], width: [0.2, 1, 0.2] }, points: [] },
          { variable: "south", stats: [4, 4, 4, 4, 4], n: 2, range: [4, 4], mean: 4, profile: { position: [4], width: [1] }, points: [] },
        ],
      },
      config: { xlab: "Site", ylab: "CRP", geometry: "both", boxpoints: "outliers" },
    },
    texts: ["north", "south", "Site", "CRP"],
  },
  heatmap: {
    document: {
      type: "heatmap",
      data: {
        values: [[null, 0.48], [0.48, null]],
        row_names: ["age", "crp"],
        col_names: ["age", "crp"],
      },
      config: { xlab: "column_x", ylab: "column_y", legend_title: "correlation", zlim: [-1, 1], show_values: true },
    },
    texts: ["age", "crp", "0.48"],
  },
  survival: {
    document: {
      type: "survival",
      data: {
        curves: [
          { name: "control", time: [0, 2, 5], survival: [1, 0.7, 0.4], lower: [1, 0.5, 0.2], upper: [1, 0.9, 0.7] },
          { name: "treated", time: [0, 3, 6], survival: [1, 0.9, 0.8] },
        ],
        risk: { time: [0, 2, 4, 6], counts: [[41, 38, 27, 0], [43, 42, 36, 19]] },
      },
      config: { xlab: "Months", ylab: "Survival", risk_table: true },
    },
    texts: ["control", "treated", "Months", "Survival", "At risk", "38", "19"],
  },
};

/** A cell that would change the page if it were read as HTML. */
const CELL = "<img src=x onerror=alert(1)>";

/** The cell as a group, a hover label, and the names of both axes. */
export const HOSTILE = {
  type: "scatter",
  data: {
    columns: { x: [1, 2, 3], y: [2, 3, 1], g: [CELL, CELL, "b"], label: [CELL, "p", "q"] },
  },
  config: { x: "x", y: ["y"], group: "g", hover: "label", xlab: CELL, ylab: CELL, legend_title: CELL, title: CELL },
};
