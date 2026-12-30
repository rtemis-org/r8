// The view of charts: each pane in its place with its buttons, its chart, and the chart's code,
// and the borders between them. The host draws the charts and keeps the panes.

import { type Border, type Box, boxesOf, SIDES, type Size } from "./panes.ts";
import type { Act, Copy, Format, Shown, State } from "./state.ts";

/** The chart that a host has drawn on a surface. */
export type Drawn = {
  /** Fits the chart to the size of its surface. */
  fit(): void;
  /** Draws the chart from its start, as a new theme needs it. */
  redraw(): void;
  /** The chart as an image, an SVG's text or a PNG in base64, or an error that says why not. */
  image(format: Format): string;
  dispose(): void;
};

/** Draws the chart of `document` on `surface`. `say` shows a message in the chart's place, or
 * the chart again for an empty one. Gives nothing where the host cannot draw such a chart, after
 * it said so. */
export type Draw = (surface: HTMLElement, document: string, say: (message: string) => void) => Drawn | undefined;

/** Takes what the user did in the view, and the view's size when it changes. */
export type Tell = (message: Act | Copy | { size: Size }) => void;

const EMPTY = "No chart is shown here. Run a statement that draws one, such as labs |> draw_histogram(age).";

/** The part of a border's way that an arrow key moves it by. */
const STEP = 0.05;

/** The strokes of the icons in a box of 16 × 16. */
const ICONS = {
  code: "M5.5 4.5l-3.5 3.5l3.5 3.5M10.5 4.5l3.5 3.5l-3.5 3.5",
  copy: "M5.5 5.5h8v8h-8zM10.5 5.5v-3h-8v8h3",
  copied: "M3 8.5l3.2 3.2l6.8-7.2",
  close: "M4 4l8 8M12 4l-8 8",
  delete: "M2.5 4.5h11M6 4.5v-2h4v2M4 4.5l.6 9h6.8l.6-9M6.7 7v4M9.3 7v4",
  locked: "M3.5 7.5h9v6h-9zM5.5 7.5v-2a2.5 2.5 0 0 1 5 0v2",
  // A pane whose new half takes the arrow.
  below: "M2.5 2.5h11v11h-11zM2.5 6.5h11M8 7.5v4M6.2 9.8l1.8 1.8l1.8-1.8",
  right: "M2.5 2.5h11v11h-11zM6.5 2.5v11M7.5 8h4M9.8 6.2l1.8 1.8l-1.8 1.8",
  unlocked: "M3.5 7.5h9v6h-9zM5.5 7.5v-3a2.5 2.5 0 0 1 4.8-1",
  previous: "M13.5 8h-11M6.5 4l-4 4l4 4",
  next: "M2.5 8h11M9.5 4l4 4l-4 4",
  splitBelow: "M2.5 2.5h11v11h-11zM2.5 8h11",
  splitRight: "M2.5 2.5h11v11h-11zM8 2.5v11",
  save: "M2.5 2.5h8.5l2.5 2.5v8.5h-11zM5 2.5v3.5h5v-3.5M4.5 13.5v-5h7v5",
};

export type IconName = keyof typeof ICONS;

function made<K extends keyof HTMLElementTagNameMap>(tag: K, name: string, parent: HTMLElement): HTMLElementTagNameMap[K] {
  const element = document.createElement(tag);
  element.className = name;
  return parent.appendChild(element);
}

class PaneView {
  readonly #tell: Tell;
  readonly #draw: Draw;
  readonly #root: HTMLElement;
  readonly #place: HTMLElement;
  readonly #show: HTMLButtonElement;
  readonly #code: HTMLElement;
  readonly #statements: HTMLElement;
  readonly #copy: HTMLButtonElement;
  readonly #delete: HTMLButtonElement;
  readonly #sends: HTMLButtonElement[];
  readonly #lock: HTMLButtonElement;
  readonly #close: HTMLButtonElement;
  readonly #text: HTMLElement;
  readonly #surface: HTMLElement;
  readonly #sized: ResizeObserver;
  #isLocked = false;
  #hasChart = false;
  #drawn: Drawn | undefined;

  constructor(pane: number, parent: HTMLElement, tell: Tell, draw: Draw) {
    this.#tell = tell;
    this.#draw = draw;
    this.#root = made("section", "r8-pane", parent);
    this.#root.tabIndex = 0;
    const header = made("header", "", this.#root);
    this.#place = made("div", "r8-place", header);
    this.#show = made("button", "", header);
    this.#show.type = "button";
    icon(this.#show, "code", "Show Code");
    this.#show.addEventListener("click", () => this.#open(this.#code.hidden !== false));
    this.#delete = this.#button(header, () => ({ delete: pane }));
    icon(this.#delete, "delete", "Delete Chart");
    this.#sends = SIDES.map((side) => this.#button(header, () => ({ send: pane, side })));
    this.#lock = this.#button(header, () => ({ lock: pane, isLocked: !this.#isLocked }));
    this.#close = this.#button(header, () => ({ close: pane }));
    this.#text = made("div", "r8-text", this.#root);
    this.#text.setAttribute("role", "status");
    this.#surface = made("div", "r8-surface", this.#root);
    this.#surface.setAttribute("role", "img");
    this.#code = made("div", "r8-code", this.#root);
    this.#statements = made("pre", "", this.#code);
    this.#statements.tabIndex = 0;
    this.#copy = this.#button(this.#code, () => ({ copy: pane }));
    icon(this.#copy, "copy", "Copy Code");
    this.#copy.addEventListener("click", () => icon(this.#copy, "copied", "Copied"));
    this.#root.addEventListener("keydown", (e) => {
      if (e.key === "Escape" && !this.#code.hidden) {
        this.#open(false);
        this.#show.focus();
      }
    });
    this.#open(false);
    // A button acts on its own pane, which need not be the active one.
    const activate = ({ target }: Event) => {
      if (!(target instanceof Element && target.closest("button"))) {
        tell({ activate: pane });
      }
    };
    this.#root.addEventListener("pointerdown", activate);
    this.#root.addEventListener("focusin", activate);
    let frame = 0;
    this.#sized = new ResizeObserver(() => {
      cancelAnimationFrame(frame);
      frame = requestAnimationFrame(() => this.#drawn?.fit());
    });
    this.#sized.observe(this.#surface);
  }

  /** Shows the pane as `shown` states it, the `at`-th of `count` panes. */
  show(shown: Shown, isActive: boolean, at: number, count: number): void {
    const { title, code, place, isLocked, sides, document: text } = shown;
    if (text !== undefined) {
      this.#take(text);
      this.#open(false);
    }
    this.#show.hidden = code === undefined;
    // A chart that the page cannot draw is one that the user may delete.
    this.#delete.hidden = !this.#hasChart;
    // The same text is not written again, since the user may have selected a part of it.
    if (this.#statements.textContent !== (code ?? "")) {
      this.#statements.textContent = code ?? "";
    }
    this.#isLocked = isLocked;
    this.#place.textContent = place ?? "";
    this.#root.classList.toggle("r8-active", isActive && count > 1);
    this.#root.classList.toggle("r8-inactive", !isActive);
    this.#root.setAttribute("aria-current", String(isActive));
    this.#root.setAttribute("aria-label", `Pane ${at} of ${count}`);
    this.#surface.setAttribute("aria-label", title === undefined ? "Chart" : `Chart: ${title}`);
    SIDES.forEach((side, i) => {
      const button = this.#sends[i] as HTMLButtonElement;
      icon(button, side, side === "below" ? "Move Chart to New Pane Below" : "Move Chart to New Pane at Right");
      button.hidden = this.#drawn === undefined;
      button.disabled = !sides.includes(side);
    });
    icon(this.#lock, isLocked ? "locked" : "unlocked", isLocked ? "Unlock Chart" : "Lock Chart");
    this.#lock.setAttribute("aria-pressed", String(isLocked));
    this.#lock.hidden = this.#drawn === undefined && !isLocked;
    icon(this.#close, "close", "Close Chart Pane");
    this.#close.hidden = count === 1;
  }

  place(box: Box): void {
    putAt(this.#root, box);
  }

  /** Draws the chart from its start, as a new theme needs it. */
  redraw(): void {
    this.#drawn?.redraw();
  }

  image(format: Format): string {
    if (this.#drawn === undefined) {
      throw new Error("It could not be drawn, and the pane shows the reason.");
    }
    return this.#drawn.image(format);
  }

  dispose(): void {
    this.#sized.disconnect();
    this.#drawn?.dispose();
    this.#drawn = undefined;
    this.#root.remove();
  }

  /** Shows the code over the chart, or the chart alone. */
  #open(isOpen: boolean): void {
    this.#code.hidden = !isOpen;
    this.#show.setAttribute("aria-expanded", String(isOpen));
    icon(this.#copy, "copy", "Copy Code");
  }

  #button(parent: HTMLElement, act: () => Act | Copy): HTMLButtonElement {
    const button = made("button", "", parent);
    button.type = "button";
    button.addEventListener("click", () => this.#tell(act()));
    return button;
  }

  /** Takes the document `text`, or none, and draws it. */
  #take(text: string | null): void {
    this.#drawn?.dispose();
    this.#hasChart = text !== null;
    this.#say(text === null ? EMPTY : "");
    this.#drawn = text === null ? undefined : this.#draw(this.#surface, text, (message) => this.#say(message));
  }

  /** Shows `message` in the chart's place, or the chart where there is none. */
  #say(message: string): void {
    this.#text.textContent = message;
    this.#text.classList.toggle("r8-empty", message === EMPTY);
    this.#text.hidden = message === "";
    this.#surface.hidden = message !== "";
  }
}

/** The panes of charts within `parent`, which has a size and a position of its own. */
export class ChartsView {
  readonly #tell: Tell;
  readonly #draw: Draw;
  readonly #area: HTMLElement;
  readonly #note: HTMLElement;
  readonly #views = new Map<number, PaneView>();
  readonly #borders = new Map<number, { element: HTMLElement; border: Border }>();
  #state: State | undefined;

  constructor(parent: HTMLElement, tell: Tell, draw: Draw) {
    this.#tell = tell;
    this.#draw = draw;
    this.#area = made("div", "r8-panes", parent);
    this.#note = made("div", "r8-note", parent);
    this.#note.setAttribute("role", "status");
    this.#note.hidden = true;
    new ResizeObserver(() => {
      const size = { width: this.#area.clientWidth, height: this.#area.clientHeight };
      // A hidden view has no size, and its panes keep the last one.
      if (size.width > 0 && size.height > 0) {
        this.#place();
        tell({ size });
      }
    }).observe(this.#area);
  }

  show(next: State): void {
    this.#state = next;
    const { active, panes } = next;
    for (const [pane, view] of this.#views) {
      if (!panes.some((shown) => shown.pane === pane)) {
        view.dispose();
        this.#views.delete(pane);
      }
    }
    for (const { pane } of panes) {
      if (!this.#views.has(pane)) {
        this.#views.set(pane, new PaneView(pane, this.#area, this.#tell, this.#draw));
      }
    }
    // A chart is drawn at the size of its place.
    this.#place();
    panes.forEach((shown, i) => this.#views.get(shown.pane)?.show(shown, shown.pane === active, i + 1, panes.length));
    this.#note.textContent = next.note ?? "";
    this.#note.hidden = next.note === undefined;
  }

  redraw(): void {
    this.#views.forEach((view) => view.redraw());
  }

  /** The chart of `pane` as an image, an SVG's text or a PNG in base64. */
  image(pane: number, format: Format): string {
    const view = this.#views.get(pane);
    if (view === undefined) {
      throw new Error("Its pane was closed.");
    }
    return view.image(format);
  }

  /** Puts the panes and the borders at their places in the view. */
  #place(): void {
    if (this.#state === undefined) {
      return;
    }
    const boxes = boxesOf(this.#state.layout, { width: this.#area.clientWidth, height: this.#area.clientHeight });
    for (const [pane, box] of boxes.panes) {
      this.#views.get(pane)?.place(box);
    }
    for (const [split, { element }] of this.#borders) {
      if (!boxes.borders.some((border) => border.split === split)) {
        element.remove();
        this.#borders.delete(split);
      }
    }
    for (const border of boxes.borders) {
      const { split, side, box, within } = border;
      const element = this.#borders.get(split)?.element ?? this.#borderOf(split);
      this.#borders.set(split, { element, border });
      element.className = `r8-border r8-${side}`;
      element.setAttribute("aria-orientation", side === "right" ? "vertical" : "horizontal");
      const share = side === "right" ? (box.left - within.left) / within.width : (box.top - within.top) / within.height;
      element.setAttribute("aria-valuenow", String(Math.round(100 * share)));
      putAt(element, box);
    }
  }

  /** The border of `split`, which the pointer drags and the arrow keys move. */
  #borderOf(split: number): HTMLElement {
    const element = made("div", "r8-border", this.#area);
    element.setAttribute("role", "separator");
    element.setAttribute("aria-label", "Border between charts");
    element.tabIndex = 0;
    /** Asks for the border at a point of the view, whose middle then stands there. */
    const moveTo = (x: number, y: number) => {
      const border = this.#borders.get(split)?.border;
      if (border !== undefined) {
        const { side, box, within } = border;
        const share =
          side === "right"
            ? (x - box.width / 2 - within.left) / (within.width - box.width)
            : (y - box.height / 2 - within.top) / (within.height - box.height);
        this.#tell({ move: split, share });
      }
    };
    element.addEventListener("pointerdown", (e) => {
      if (e.button === 0) {
        element.setPointerCapture(e.pointerId);
      }
    });
    element.addEventListener("pointermove", (e) => {
      if (element.hasPointerCapture(e.pointerId)) {
        const { left, top } = this.#area.getBoundingClientRect();
        moveTo(e.clientX - left, e.clientY - top);
      }
    });
    element.addEventListener("keydown", (e) => {
      const border = this.#borders.get(split)?.border;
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
}

/** Puts `element` into `box`. */
function putAt(element: HTMLElement, { left, top, width, height }: Box): void {
  Object.assign(element.style, {
    left: `${left}px`,
    top: `${top}px`,
    width: `${width}px`,
    height: `${height}px`,
  });
}

/** A button in `parent` with the icon `name` and the words `label`. */
export function iconButton(parent: HTMLElement, name: IconName, label: string, run: () => void): HTMLButtonElement {
  const button = made("button", "", parent);
  button.type = "button";
  button.addEventListener("click", run);
  icon(button, name, label);
  return button;
}

/** Gives `button` the icon `name` and the words `label`. */
function icon(button: HTMLButtonElement, name: IconName, label: string): void {
  if (button.dataset["icon"] !== name) {
    button.dataset["icon"] = name;
    button.title = label;
    button.setAttribute("aria-label", label);
    button.innerHTML = `<svg viewBox="0 0 16 16" aria-hidden="true"><path d="${ICONS[name]}"/></svg>`;
  }
}
