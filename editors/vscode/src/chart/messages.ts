// What the extension and the page of the charts tell each other.

import type { Layout, Side, Size } from "./panes.ts";

/** The formats of a saved chart. */
export type Format = "svg" | "png";

/** A pane as the page shows it, with the place of its chart among the pane's charts, such as
 * `2 of 5`. */
export type Shown = {
  pane: number;
  title?: string;
  code?: string;
  place?: string;
  isLocked: boolean;
  /** The sides at which a new pane fits. */
  sides: Side[];
  /** The chart to draw, or `null` for none. A message lacks it where the page draws it already. */
  document?: string | null;
};

/** The panes to show, the active one, and what the page says over them. */
export type State = { layout: Layout; active: number; panes: Shown[]; note?: string };

/** The panes to show, or the pane whose chart to give in a format. */
export type ToPage = State | { save: Format; pane: number };

/** What the user did to a pane or to the border of a split. */
export type Act =
  | { activate: number }
  | { lock: number; isLocked: boolean }
  | { close: number }
  | { delete: number }
  | { send: number; side: Side }
  | { copy: number }
  | { move: number; share: number };

/** The page listens; or the size of its view; or an act of the user; or the chart in the format
 * asked for, `png` in base64, or why it has none. */
export type FromPage = { ready: true } | { size: Size } | Act | { saved: string } | { fault: string };
