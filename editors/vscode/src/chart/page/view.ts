// One pane of the page: its buttons, one chart in the editor's colors, and the chart's code.

import type { Act, Format, Shown } from "../messages.ts";
import { faultText } from "../notebook/cells.ts";
import { type Box, SIDES } from "../panes.ts";
import { draw, type Look, type Request, requestOf } from "./draw.ts";
import { editorLook, unknownText } from "./look.ts";

const EMPTY = "No chart is shown here. Run a statement that draws one, such as labs |> draw_histogram(age).";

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
};

export const reason = (error: unknown) => (error instanceof Error ? error.message : String(error));

const look = () => editorLook(`--vscode-${document.body.dataset["place"]}-background`);

function made<K extends keyof HTMLElementTagNameMap>(tag: K, name: string, parent: HTMLElement): HTMLElementTagNameMap[K] {
  const element = document.createElement(tag);
  element.className = name;
  return parent.appendChild(element);
}

export class PaneView {
  readonly #tell: (act: Act) => void;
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
  #request: Request | undefined;
  #drawn: ReturnType<typeof draw> | undefined;

  constructor(pane: number, parent: HTMLElement, tell: (act: Act) => void) {
    this.#tell = tell;
    this.#root = made("section", "pane", parent);
    this.#root.tabIndex = 0;
    const header = made("header", "", this.#root);
    this.#place = made("div", "place", header);
    this.#show = made("button", "", header);
    this.#show.type = "button";
    icon(this.#show, "code", "Show Code");
    this.#show.addEventListener("click", () => this.#open(this.#code.hidden !== false));
    this.#delete = this.#button(header, () => ({ delete: pane }));
    icon(this.#delete, "delete", "Delete Chart");
    this.#sends = SIDES.map((side) => this.#button(header, () => ({ send: pane, side })));
    this.#lock = this.#button(header, () => ({ lock: pane, isLocked: !this.#isLocked }));
    this.#close = this.#button(header, () => ({ close: pane }));
    this.#text = made("div", "text", this.#root);
    this.#text.setAttribute("role", "status");
    this.#surface = made("div", "chart", this.#root);
    this.#surface.setAttribute("role", "img");
    this.#code = made("div", "code", this.#root);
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
      frame = requestAnimationFrame(() => this.#fit());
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
    this.#root.classList.toggle("active", isActive && count > 1);
    this.#root.classList.toggle("inactive", !isActive);
    this.#root.setAttribute("aria-current", String(isActive));
    this.#root.setAttribute("aria-label", `Pane ${at} of ${count}`);
    this.#surface.setAttribute("aria-label", title === undefined ? "Chart" : `Chart: ${title}`);
    SIDES.forEach((side, i) => {
      const button = this.#sends[i] as HTMLButtonElement;
      icon(button, side, side === "below" ? "Move Chart to New Pane Below" : "Move Chart to New Pane at Right");
      button.hidden = this.#request === undefined;
      button.disabled = !sides.includes(side);
    });
    icon(this.#lock, isLocked ? "locked" : "unlocked", isLocked ? "Unlock Chart" : "Lock Chart");
    this.#lock.setAttribute("aria-pressed", String(isLocked));
    this.#lock.hidden = this.#request === undefined && !isLocked;
    icon(this.#close, "close", "Close Chart Pane");
    this.#close.hidden = count === 1;
  }

  place({ left, top, width, height }: Box): void {
    Object.assign(this.#root.style, {
      left: `${left}px`,
      top: `${top}px`,
      width: `${width}px`,
      height: `${height}px`,
    });
  }

  /** Draws the chart from its start, as a new theme needs it. */
  redraw(): void {
    this.#drawn?.chart.dispose();
    this.#drawn = undefined;
    if (this.#request === undefined) {
      return;
    }
    this.#say("");
    // A hidden page has no size, and is drawn once it has one.
    const size = this.#size();
    if (size.width === 0 || size.height === 0) {
      return;
    }
    try {
      this.#drawn = draw(this.#surface, this.#request, look(), size);
    } catch (error) {
      this.#say(faultText("r8's extension for the editor", this.#request.type, reason(error)));
    }
  }

  /** The chart as an image on white in the light theme, an SVG's text or a PNG in base64 at
   * twice the size. */
  image(format: Format): string {
    if (this.#request === undefined || this.#drawn === undefined) {
      throw new Error("It could not be drawn, and the pane shows the reason.");
    }
    const paper: Look = { scheme: "light", background: "#ffffff" };
    if (format === "svg") {
      const { chart } = draw(null, this.#request, paper, this.#size());
      const svg = chart.renderToSVGString();
      chart.dispose();
      return svg;
    }
    const { chart } = draw(document.createElement("div"), this.#request, paper, this.#size(), true);
    const url = chart.getDataURL({ type: "png", pixelRatio: 2, backgroundColor: paper.background });
    chart.dispose();
    return url.slice(url.indexOf(",") + 1);
  }

  dispose(): void {
    this.#sized.disconnect();
    this.#drawn?.chart.dispose();
    this.#drawn = undefined;
    this.#root.remove();
  }

  /** Shows the code over the chart, or the chart alone. */
  #open(isOpen: boolean): void {
    this.#code.hidden = !isOpen;
    this.#show.setAttribute("aria-expanded", String(isOpen));
    icon(this.#copy, "copy", "Copy Code");
  }

  #button(parent: HTMLElement, act: () => Act): HTMLButtonElement {
    const button = made("button", "", parent);
    button.type = "button";
    button.addEventListener("click", () => this.#tell(act()));
    return button;
  }

  #size() {
    return { width: this.#surface.clientWidth, height: this.#surface.clientHeight };
  }

  /** Takes the document `text`, or none, and draws it. */
  #take(text: string | null): void {
    this.#request = undefined;
    this.#hasChart = text !== null;
    let fault = text === null ? EMPTY : "";
    try {
      this.#request = text === null ? undefined : requestOf(text, unknownText);
    } catch (error) {
      fault = reason(error);
    }
    this.redraw();
    if (this.#request === undefined) {
      this.#say(fault);
    }
  }

  #fit(): void {
    const { width, height } = this.#size();
    if (width > 0 && height > 0 && !this.#drawn?.resize({ width, height })) {
      this.redraw();
    }
  }

  /** Shows `message` in the chart's place, or the chart where there is none. */
  #say(message: string): void {
    this.#text.textContent = message;
    this.#text.classList.toggle("empty", message === EMPTY);
    this.#text.hidden = message === "";
    this.#surface.hidden = message !== "";
  }
}

/** Gives `button` the icon `name` and the words `label`. */
function icon(button: HTMLButtonElement, name: keyof typeof ICONS, label: string): void {
  if (button.dataset["icon"] !== name) {
    button.dataset["icon"] = name;
    button.title = label;
    button.setAttribute("aria-label", label);
    button.innerHTML = `<svg viewBox="0 0 16 16" aria-hidden="true"><path d="${ICONS[name]}"/></svg>`;
  }
}
