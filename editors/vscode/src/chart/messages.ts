// What the extension and the page of a chart tell each other.

/** The formats of a saved chart. */
export type Format = "svg" | "png";

/** The chart to show, or none, with its place among the charts, such as `2 of 5`; or the format in which to give the shown one. */
export type ToPage = { show: { document: string; title?: string; place?: string } | null } | { save: Format };

/** The page listens; or the shown chart in the format asked for, `png` in base64, or why
 * it has none. */
export type FromPage = { ready: true } | { saved: string } | { fault: string };
