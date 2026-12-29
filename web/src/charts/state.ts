// What a view of charts shows, and what the user does in it.

import type { Chart } from "./history.ts";
import { type Layout, type Panes, SIDES, type Side } from "./panes.ts";

/** The formats of a saved chart. */
export type Format = "svg" | "png";

/** The formats for the chart of the document `text`, the default first. An SVG holds each point
 * as a text. */
export const formatsFor = (text: string): Format[] => (text.length > 200_000 ? ["png", "svg"] : ["svg", "png"]);

/** A pane as the view shows it, with the place of its chart among the pane's charts, such as
 * `2 of 5`. */
export type Shown = {
  pane: number;
  title?: string;
  code?: string;
  place?: string;
  isLocked: boolean;
  /** The sides at which a new pane fits. */
  sides: Side[];
  /** The chart to draw, or `null` for none. A state lacks it where the view draws it already. */
  document?: string | null;
};

/** The panes to show, the active one, and what the view says over them. */
export type State = { layout: Layout; active: number; panes: Shown[]; note?: string };

/** What the user did to a pane or to the border of a split. */
export type Act =
  | { activate: number }
  | { lock: number; isLocked: boolean }
  | { close: number }
  | { delete: number }
  | { send: number; side: Side }
  | { move: number; share: number };

/** The user's request for the code of a pane's chart, on the clipboard. */
export type Copy = { copy: number };

/** What the view says of a chart for which `Panes.add()` finds no pane. */
export const FULL =
  "The chart is not drawn, since every pane is locked and none has room for another one. Unlock or close a pane, and run the statement again.";

/** Changes `panes` as the user asked. A pane becomes active before its chart moves, or goes. */
export function apply(act: Act, panes: Panes): void {
  if ("move" in act) {
    panes.move(act.move, act.share);
  } else if ("activate" in act) {
    panes.activate(act.activate);
  } else if ("lock" in act) {
    panes.activate(act.lock);
    panes.lock(act.isLocked);
  } else if ("send" in act) {
    panes.activate(act.send);
    panes.send(act.side);
  } else if ("delete" in act) {
    panes.activate(act.delete);
    panes.delete();
  } else {
    panes.activate(act.close);
    panes.close();
  }
}

/** The state of `panes` for a view that draws the charts `drawn`, by pane, which then holds the
 * charts of the state. */
export function stateOf(panes: Panes, drawn: Map<number, Chart | undefined>, note?: string): State {
  const { layout, active, all } = panes;
  const shown = all.map(({ pane, history: { current, place }, isLocked }): Shown => {
    const isDrawn = drawn.has(pane) && drawn.get(pane) === current;
    const sides = SIDES.filter((side) => panes.canSplit(side, pane));
    const shown = { pane, title: current?.title, code: current?.code, place, isLocked, sides };
    return isDrawn ? shown : { ...shown, document: current?.document ?? null };
  });
  drawn.clear();
  for (const { pane, history } of all) drawn.set(pane, history.current);
  return { layout, active, panes: shown, note };
}
