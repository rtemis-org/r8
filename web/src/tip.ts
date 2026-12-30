/** The help that shows where the pointer rests on a name of a script. */

import { LSPPlugin } from "@codemirror/lsp-client";
import type { Extension } from "@codemirror/state";
import { type EditorView, hoverTooltip, type Tooltip } from "@codemirror/view";
import { codeSpans } from "./code.ts";
import type { Range } from "./documents.ts";
import { offset } from "./look.ts";
import type { Session } from "./session.ts";

type Hover = { range: Range; contents: { kind: "markdown"; value: string } } | null;

export type TipOptions = {
  session: Session;
  /** Shows the whole help of a function. */
  showHelp?: (topic: string) => void;
};

/**
 * Shows the usage of the function at the pointer in the colors of code, and what it does,
 * after its name, which opens its whole help. An argument shows what it takes.
 */
export function tips(options: TipOptions): Extension {
  return hoverTooltip((view, at) => tipAt(view, at, options), { hideOn: (tr) => tr.docChanged });
}

async function tipAt(view: EditorView, at: number, options: TipOptions): Promise<Tooltip | null> {
  const plugin = LSPPlugin.get(view);
  if (!plugin) return null;
  plugin.client.sync();
  const params = { textDocument: { uri: plugin.uri }, position: plugin.toPosition(at) };
  const { doc } = view.state;
  const hover = await plugin.client.request<object, Hover>("textDocument/hover", params);
  if (!hover || !view.state.doc.eq(doc)) return null;
  const [pos, end] = [offset(view.state, hover.range.start), offset(view.state, hover.range.end)];
  const dom = document.createElement("div");
  dom.className = "r8-tip";
  dom.innerHTML = plugin.docToHTML(hover.contents);
  // The help of a function begins with its name and with the code of its usage.
  const [about, usage] = [dom.querySelector("p:first-child > strong"), dom.querySelector("pre")];
  if (about?.parentElement && usage) {
    dom.replaceChildren(usage, about.parentElement);
    await color(options.session, usage);
    const { showHelp } = options;
    if (showHelp) {
      const name = button(about.textContent ?? "", () => showHelp(doc.sliceString(pos, end)));
      name.setAttribute("aria-label", `Show the help of ${name.textContent}`);
      about.replaceChildren(name);
    }
  }
  return { pos, end, above: true, create: () => ({ dom }) };
}

/** Gives a code its colors. A line breaks between two arguments, and not within one. */
async function color(session: Session, code: HTMLElement): Promise<void> {
  const text = code.textContent?.trim() ?? "";
  const parts = await codeSpans(session, text).catch(() => [[text, null] as const]);
  const drawn = parts.map(([part, kind]) => {
    const made = document.createElement("span");
    made.className = kind ? `r8-code-${kind}` : "";
    made.textContent = part.replaceAll(" = ", "\u00a0=\u00a0");
    return made;
  });
  code.replaceChildren(...drawn);
}

function button(label: string, press: () => void): HTMLButtonElement {
  const made = document.createElement("button");
  made.type = "button";
  made.textContent = label;
  made.onclick = press;
  return made;
}
