// The page of the charts: it shows each pane in its place, moves the borders between them, and
// gives the chart of a pane as an image.

import type { Act, FromPage, State, ToPage } from "../messages.ts";
import { type Border, boxesOf } from "../panes.ts";
import { PaneView, reason } from "./view.ts";

declare function acquireVsCodeApi(): { postMessage(message: FromPage): void };

const editor = acquireVsCodeApi();
const element = (id: string) => document.getElementById(id) as HTMLElement;
const [area, note] = [element("panes"), element("note")];

/** The part of a border's way that an arrow key moves it by. */
const STEP = 0.05;

let state: State | undefined;
const views = new Map<number, PaneView>();
const borders = new Map<number, { element: HTMLElement; border: Border }>();

const tell = (act: Act) => editor.postMessage(act);

function show(next: State): void {
  state = next;
  const { active, panes } = next;
  for (const [pane, view] of views) {
    if (!panes.some((shown) => shown.pane === pane)) {
      view.dispose();
      views.delete(pane);
    }
  }
  for (const { pane } of panes) {
    if (!views.has(pane)) {
      views.set(pane, new PaneView(pane, area, tell));
    }
  }
  // A chart is drawn at the size of its place.
  place();
  panes.forEach((shown, i) => views.get(shown.pane)?.show(shown, shown.pane === active, i + 1, panes.length));
  note.textContent = next.note ?? "";
  note.hidden = next.note === undefined;
}

/** Puts the panes and the borders at their places in the view. */
function place(): void {
  if (state === undefined) {
    return;
  }
  const boxes = boxesOf(state.layout, { width: area.clientWidth, height: area.clientHeight });
  for (const [pane, box] of boxes.panes) {
    views.get(pane)?.place(box);
  }
  for (const [split, { element }] of borders) {
    if (!boxes.borders.some((border) => border.split === split)) {
      element.remove();
      borders.delete(split);
    }
  }
  for (const border of boxes.borders) {
    const { split, side, box, within } = border;
    const element = borders.get(split)?.element ?? borderOf(split);
    borders.set(split, { element, border });
    element.className = `border ${side}`;
    element.setAttribute("aria-orientation", side === "right" ? "vertical" : "horizontal");
    const share = side === "right" ? (box.left - within.left) / within.width : (box.top - within.top) / within.height;
    element.setAttribute("aria-valuenow", String(Math.round(100 * share)));
    Object.assign(element.style, {
      left: `${box.left}px`,
      top: `${box.top}px`,
      width: `${box.width}px`,
      height: `${box.height}px`,
    });
  }
}

/** The border of `split`, which the pointer drags and the arrow keys move. */
function borderOf(split: number): HTMLElement {
  const element = area.appendChild(document.createElement("div"));
  element.setAttribute("role", "separator");
  element.setAttribute("aria-label", "Border between charts");
  element.tabIndex = 0;
  /** Asks for the border at a point of the view, whose middle then stands there. */
  const moveTo = (x: number, y: number) => {
    const border = borders.get(split)?.border;
    if (border !== undefined) {
      const { side, box, within } = border;
      const share =
        side === "right"
          ? (x - box.width / 2 - within.left) / (within.width - box.width)
          : (y - box.height / 2 - within.top) / (within.height - box.height);
      tell({ move: split, share });
    }
  };
  element.addEventListener("pointerdown", (e) => {
    if (e.button === 0) {
      element.setPointerCapture(e.pointerId);
    }
  });
  element.addEventListener("pointermove", (e) => {
    if (element.hasPointerCapture(e.pointerId)) {
      const { left, top } = area.getBoundingClientRect();
      moveTo(e.clientX - left, e.clientY - top);
    }
  });
  element.addEventListener("keydown", (e) => {
    const border = borders.get(split)?.border;
    const keys = border?.side === "right" ? ["ArrowLeft", "ArrowRight"] : ["ArrowUp", "ArrowDown"];
    const at = keys.indexOf(e.key);
    if (border !== undefined && at >= 0) {
      const { box, within } = border;
      const by = at === 0 ? -STEP : STEP;
      moveTo(box.left + box.width / 2 + by * within.width, box.top + box.height / 2 + by * within.height);
      e.preventDefault();
    }
  });
  return element;
}

window.addEventListener("message", ({ data }: MessageEvent<ToPage>) => {
  if (!("save" in data)) {
    show(data);
    return;
  }
  try {
    const view = views.get(data.pane);
    if (view === undefined) {
      throw new Error("Its pane was closed.");
    }
    editor.postMessage({ saved: view.image(data.save) });
  } catch (error) {
    editor.postMessage({ fault: reason(error) });
  }
});

new ResizeObserver(() => {
  const size = { width: area.clientWidth, height: area.clientHeight };
  // A hidden page has no size, and its panes keep the last one.
  if (size.width > 0 && size.height > 0) {
    place();
    editor.postMessage({ size });
  }
}).observe(area);

new MutationObserver(() => views.forEach((view) => view.redraw())).observe(document.body, { attributeFilter: ["class"] });

editor.postMessage({ ready: true });
