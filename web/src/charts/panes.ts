// The panes of charts: how they divide their view, which one is active, and which one takes a
// new chart. No function here needs the editor or the page.

import { type Chart, History } from "./history.ts";

/** Where a split puts the new pane. */
export const SIDES = ["below", "right"] as const;
export type Side = (typeof SIDES)[number];

/** One pane, or two parts beside or above each other, of which `share` of the space belongs to
 * the first. Panes and splits are known by numbers, each given once. */
export type Layout = { pane: number } | Split;
type Split = { split: number; side: Side; share: number; parts: [Layout, Layout] };

export type Size = { width: number; height: number };
export type Box = Size & { left: number; top: number };

/** The border of a split, with the box that the split divides. */
export type Border = { split: number; side: Side; box: Box; within: Box };

type Pane = { history: History; isLocked: boolean };

/** The smallest pane that a split or a moved border leaves, in pixels, in which a chart still
 * reads. */
export const LEAST: Size = { width: 200, height: 150 };
/** The width of a border in pixels. */
export const BORDER = 5;
/** The characters of the documents of all panes together. */
const MOST_TEXT = 200_000_000;

export class Panes {
  /** By number, the one that was active last at the end. */
  readonly #panes = new Map<number, Pane>([[0, { history: new History(), isLocked: false }]]);
  #layout: Layout = { pane: 0 };
  #next = 1;
  /** The size of the view, which the page tells. */
  size: Size = { width: 0, height: 0 };

  get layout(): Layout {
    return this.#layout;
  }

  /** The number of the active pane. */
  get active(): number {
    return [...this.#panes.keys()].at(-1) ?? 0;
  }

  /** The active pane's charts. */
  get history(): History {
    return this.#pane(this.active).history;
  }

  get isLocked(): boolean {
    return this.#pane(this.active).isLocked;
  }

  /** The panes in the order in which they were made, each with its number. */
  get all(): ({ pane: number } & Pane)[] {
    return [...this.#panes].map(([pane, of]) => ({ pane, ...of })).sort((a, b) => a.pane - b.pane);
  }

  activate(pane: number): void {
    const found = this.#panes.get(pane);
    if (found !== undefined) {
      this.#panes.delete(pane);
      this.#panes.set(pane, found);
    }
  }

  /** Shows `chart`, and gives the number of its pane: the one that shows an earlier run of the
   * same statement, which its lock does not keep from it. Else it is the active one, or the
   * unlocked one that was active last. Where every pane is locked, it splits the active one,
   * and gives nothing where no split fits. */
  add(chart: Chart): number | undefined {
    const latest = [...this.#panes].reverse();
    const isOwn = ([, { history }]: [number, Pane]) =>
      chart.statement !== undefined && history.current?.statement === chart.statement;
    const [found] = latest.find(isOwn) ?? latest.find(([, { isLocked }]) => !isLocked) ?? [];
    const pane = found ?? this.#splitLonger();
    if (pane !== undefined) {
      this.#pane(pane).history.add(chart);
      this.#dropAbove(MOST_TEXT);
    }
    return pane;
  }

  /** Shows `chart` in the pane that holds it, which becomes active, and gives whether one does. */
  show(chart: Chart): boolean {
    const [pane] = [...this.#panes].find(([, { history }]) => history.show(chart)) ?? [];
    if (pane !== undefined) {
      this.activate(pane);
    }
    return pane !== undefined;
  }

  /** Whether both halves of `pane` are large enough. */
  canSplit(side: Side, pane = this.active): boolean {
    const box = boxesOf(this.#layout, this.size).panes.get(pane);
    const extent = extentOf(side);
    return box !== undefined && (box[extent] - BORDER) / 2 >= LEAST[extent];
  }

  /** Adds an empty pane at `side` of the active one, makes it active, and gives its number, or
   * nothing where it does not fit. */
  split(side: Side): number | undefined {
    if (!this.canSplit(side)) {
      return undefined;
    }
    const [active, pane, split] = [this.active, this.#next, this.#next + 1];
    this.#next += 2;
    this.#layout = replaced(this.#layout, (part) =>
      "pane" in part && part.pane === active ? { split, side, share: 0.5, parts: [part, { pane }] } : part,
    );
    this.#panes.set(pane, { history: new History(), isLocked: false });
    return pane;
  }

  /** Moves the shown chart of the active pane, with its lock, to a new pane at `side`, and gives
   * the number of the new pane, or nothing where there is no chart or no room. The active pane
   * stays active, so that the next chart appears beside the moved one. */
  send(side: Side): number | undefined {
    const { active } = this;
    const from = this.#pane(active);
    const sent = from.history.current && this.split(side);
    const chart = sent && from.history.take();
    if (sent && chart) {
      const to = this.#pane(sent);
      to.history.add(chart);
      to.isLocked = from.isLocked;
      from.isLocked = false;
      this.activate(active);
    }
    return sent;
  }

  /** Takes the shown chart out of the active pane, which then shows the one before it, or else
   * the next. An empty pane is unlocked. */
  delete(): void {
    const pane = this.#pane(this.active);
    pane.history.take();
    pane.isLocked &&= pane.history.current !== undefined;
  }

  /** Sets whether the active pane keeps its chart from the charts of other statements. An empty
   * pane stays unlocked. */
  lock(isLocked: boolean): void {
    const pane = this.#pane(this.active);
    pane.isLocked = isLocked && pane.history.current !== undefined;
  }

  /** Closes the active pane with its charts, whose space its neighbor takes. The pane that was
   * active before becomes active, and the last pane stays. */
  close(): void {
    const { active } = this;
    if (this.#panes.size > 1) {
      this.#panes.delete(active);
      this.#layout = replaced(this.#layout, (part) => {
        const at = "split" in part ? part.parts.findIndex((p) => "pane" in p && p.pane === active) : -1;
        return "split" in part && at >= 0 ? part.parts[at === 0 ? 1 : 0] : part;
      });
    }
  }

  /** Moves the border of `split`, so that its first part takes `share` of the space, as far as
   * every pane stays large enough. */
  move(split: number, share: number): void {
    const within = boxesOf(this.#layout, this.size).borders.find((b) => b.split === split)?.within;
    this.#layout = replaced(this.#layout, (part) => {
      if (within === undefined || !("split" in part) || part.split !== split) {
        return part;
      }
      const extent = extentOf(part.side);
      const [first, second] = part.parts.map((p) => leastOf(p, extent) / (within[extent] - BORDER)) as [number, number];
      const isRoom = first + second <= 1;
      return isRoom ? { ...part, share: Math.min(Math.max(share, first), 1 - second) } : part;
    });
  }

  #pane(pane: number): Pane {
    return this.#panes.get(pane) as Pane;
  }

  /** Splits the active pane across its longer side, or else across the other one. */
  #splitLonger(): number | undefined {
    const box = boxesOf(this.#layout, this.size).panes.get(this.active);
    const isWide = box !== undefined && box.width > box.height;
    return isWide ? (this.split("right") ?? this.split("below")) : (this.split("below") ?? this.split("right"));
  }

  /** Drops old charts until the documents hold `most` characters, each time from the pane that
   * holds the most. A shown chart stays, however long its document is. */
  #dropAbove(most: number): void {
    const histories = [...this.#panes.values()].map(({ history }) => history);
    while (histories.reduce((sum, { length }) => sum + length, 0) > most) {
      histories.sort((a, b) => b.length - a.length);
      if (!histories.some((history) => history.drop())) {
        return;
      }
    }
  }
}

const extentOf = (side: Side) => (side === "right" ? "width" : "height");

/** `layout` with each part, the innermost first, as `change` gives it. */
function replaced(layout: Layout, change: (part: Layout) => Layout): Layout {
  if ("pane" in layout) {
    return change(layout);
  }
  const [first, second] = layout.parts;
  return change({ ...layout, parts: [replaced(first, change), replaced(second, change)] });
}

/** The boxes of the panes and the borders of `layout` in a view of the size `size`. */
export function boxesOf(layout: Layout, size: Size): { panes: Map<number, Box>; borders: Border[] } {
  const panes = new Map<number, Box>();
  const borders: Border[] = [];
  const place = (part: Layout, within: Box): void => {
    if ("pane" in part) {
      panes.set(part.pane, within);
      return;
    }
    const { split, side, share, parts } = part;
    const extent = extentOf(side);
    const start = side === "right" ? "left" : "top";
    const free = Math.max(0, within[extent] - BORDER);
    const first = Math.round(free * share);
    place(parts[0], { ...within, [extent]: first });
    borders.push({ split, side, within, box: { ...within, [start]: within[start] + first, [extent]: BORDER } });
    place(parts[1], { ...within, [start]: within[start] + first + BORDER, [extent]: free - first });
  };
  place(layout, { left: 0, top: 0, ...size });
  return { panes, borders };
}

/** The least `extent` of `layout` in which each pane is large enough. */
function leastOf(layout: Layout, extent: keyof Size): number {
  if ("pane" in layout) {
    return LEAST[extent];
  }
  const { side, share, parts } = layout;
  const [first, second] = [leastOf(parts[0], extent), leastOf(parts[1], extent)];
  return extentOf(side) === extent
    ? Math.max(first / share, second / (1 - share)) + BORDER
    : Math.max(first, second);
}
