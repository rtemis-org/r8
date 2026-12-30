// The page of the charts: the view of the panes in the colors of the editor.

import { ChartsView, type Drawn } from "../../../../../web/src/charts/view.ts";
import type { FromPage, ToPage } from "../messages.ts";
import { faultText } from "../notebook/cells.ts";
import { draw, imageOf, NO_IMAGE, type Request, requestOf } from "./draw.ts";
import { editorLook, unknownText } from "./look.ts";

declare function acquireVsCodeApi(): { postMessage(message: FromPage): void };

const editor = acquireVsCodeApi();

const reason = (error: unknown) => (error instanceof Error ? error.message : String(error));

const look = () => editorLook(`--vscode-${document.body.dataset["place"]}-background`);

const view = new ChartsView(document.body, (message) => editor.postMessage(message), chartOn);

/** Draws the chart of `text` on `surface`, once that has a size. */
function chartOn(surface: HTMLElement, text: string, say: (message: string) => void): Drawn | undefined {
  let request: Request;
  try {
    request = requestOf(text, unknownText);
  } catch (error) {
    say(reason(error));
    return undefined;
  }
  let drawn: ReturnType<typeof draw> | undefined;
  const size = () => ({ width: surface.clientWidth, height: surface.clientHeight });
  const hasSize = () => surface.clientWidth > 0 && surface.clientHeight > 0;
  const dispose = () => {
    drawn?.chart.dispose();
    drawn = undefined;
  };
  const redraw = () => {
    dispose();
    say("");
    if (!hasSize()) {
      return;
    }
    try {
      drawn = draw(surface, request, look(), size());
    } catch (error) {
      say(faultText("r8's extension for the editor", request.type, reason(error)));
    }
  };
  redraw();
  return {
    redraw,
    dispose,
    fit() {
      if (hasSize() && !drawn?.resize(size())) {
        redraw();
      }
    },
    image(format) {
      if (drawn === undefined) {
        throw new Error(NO_IMAGE);
      }
      return imageOf(request, size(), format);
    },
  };
}

window.addEventListener("message", ({ data }: MessageEvent<ToPage>) => {
  if (!("save" in data)) {
    view.show(data);
    return;
  }
  try {
    editor.postMessage({ saved: view.image(data.pane, data.save) });
  } catch (error) {
    editor.postMessage({ fault: reason(error) });
  }
});

new MutationObserver(() => view.redraw()).observe(document.body, { attributeFilter: ["class"] });

editor.postMessage({ ready: true });
