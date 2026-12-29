// What the extension and the page of the charts tell each other.

import type { Size } from "../../../../web/src/charts/panes.ts";
import type { Act, Copy, Format, State } from "../../../../web/src/charts/state.ts";

/** The panes to show, or the pane whose chart to give in a format. */
export type ToPage = State | { save: Format; pane: number };

/** The page listens; or the size of its view; or what the user did; or the chart in the format
 * asked for, `png` in base64, or why it has none. */
export type FromPage = { ready: true } | { size: Size } | Act | Copy | { saved: string } | { fault: string };
