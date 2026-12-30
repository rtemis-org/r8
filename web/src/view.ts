/** Draws the documents of a session as elements of a page. */

import type {
  BannerDocument,
  OutputDocument,
  PageColumn,
  RoleStylesDocument,
  Span,
  TableDocument,
  TextDocument,
} from "./documents.ts";

/** A page of the table of an output, or of a `Table`, which is none. */
type TablePage = TableDocument | Omit<TableDocument, "output_id">;

/** The time in milliseconds without a change of its width after which a table gets lines of the
 * new one. */
const PAUSE = 150;

/** `count` rows or columns from the one at `offset`, which counts from 0. */
export type Slice = { offset: number; count: number };

export type ViewOptions = {
  /**
   * Gives another page of the table of an output, as `Session.page()` does. A table has the
   * buttons that turn its pages where this is given and the page leaves out a part of it.
   */
  turn?: (output: number, rows: Slice, columns: Slice) => Promise<TableDocument | TextDocument>;
  /** The rows of a turned page, 50 by default. */
  rows?: number;
  /** The columns of a turned page, 20 by default. */
  columns?: number;
  /**
   * Gives the table of an output as r8's prompt prints it in lines of `width` characters, as
   * `Session.layout()` does. Where this is given, the table of an output is drawn as these
   * lines, in the width that its element has on the page.
   */
  layout?: (output: number, width: number) => Promise<TextDocument>;
  /** Opens the table of an output in a viewer, for the button over it, which stands where this
   * is given. */
  openViewer?: (output: number) => void;
};

/**
 * The element of a document, or `null` for one that shows nothing: the start of a statement,
 * the end of one that gave a value, an answer to an editor, and a `kind` that this function does not know.
 *
 * A turned page replaces the content of the element. The caller lets the table go by
 * `Session.release()` once the element leaves the page. Every text enters as a text node.
 *
 * The element has the class `r8-document`. Within it, `r8-scroll` holds the `r8-table`,
 * whose cells and heads have `r8-number` in a column of numbers, and `r8-row` for the number
 * of a row; `r8-about` holds the type of a column under its name, `r8-plot` the plot of its
 * distribution, and `r8-turns` the buttons, `r8-turn`. `r8-open-viewer` is the button that opens a
 * table in a viewer. `r8-lines` holds lines of text, with
 * `r8-error` for an error and `r8-box` for a table in its box, and `r8-banner` the `r8-logo` with its lines. A part of a line, a type, and a missing cell have the class of
 * their role, such as `r8-role-column_name` and `r8-role-missing`, which `styleRoles()`
 * gives its color.
 */
export function drawDocument(
  given: OutputDocument | TablePage,
  options: ViewOptions = {},
): HTMLElement | null {
  const { layout, openViewer } = options;
  const isOutput = given.kind === "table" && "output_id" in given;
  if (isOutput && given.lines && layout) {
    const box = tableInBox(given.lines, (width) => layout(given.output_id, width));
    return element("div", "r8-document", ...viewerButton(given.output_id, openViewer), box);
  }
  const content = contentOf(given, options);
  const button = isOutput ? viewerButton(given.output_id, openViewer) : [];
  return content && element("div", "r8-document", ...button, ...content);
}

function viewerButton(output: number, open: ViewOptions["openViewer"]): HTMLElement[] {
  if (!open) return [];
  const button = element("button", "r8-open-viewer", "Open viewer") as HTMLButtonElement;
  button.type = "button";
  button.title = "Shows the whole table, which can be sorted and filtered";
  button.onclick = () => open(output);
  return [button];
}

/**
 * Gives a page, or a shadow root, the colors of r8's prompt: a rule for the class of each
 * role, from `Session.roleStyles()`. The property `color-scheme` of an element chooses
 * between the colors for light and for dark.
 */
export function styleRoles({ styles }: RoleStylesDocument, of: DocumentOrShadowRoot = document): void {
  const rules = Object.entries(styles).map(([role, { light, dark }]) => {
    const [onLight, onDark] = [declarations(light), declarations(dark)];
    // `light-dark()` takes colors alone; the other properties of a role are the same on both.
    const all = [...new Map([...onDark, ...onLight])].map(([property, value]) => {
      if (property !== "color") return `${property}: ${value}`;
      const color = (on: Map<string, string>) => on.get("color") ?? "currentColor";
      return `color: light-dark(${color(onLight)}, ${color(onDark)})`;
    });
    return `.r8-role-${role} { ${all.join("; ")} }`;
  });
  // A page whose security policy refuses the text of a `style` element takes this sheet.
  const sheet = new CSSStyleSheet();
  sheet.replaceSync(rules.join("\n"));
  of.adoptedStyleSheets.push(sheet);
}

/** The value of each property in CSS declarations. */
const declarations = (css: string) =>
  new Map(css.split(";").map((d) => d.split(":", 2) as [property: string, value: string]));

type Child = Node | string;

function contentOf(given: OutputDocument | TablePage, options: ViewOptions): Child[] | null {
  switch (given.kind) {
    case "table":
      return table(given, options);
    case "value":
    case "binding":
    case "message":
    case "error":
      return [lines(given.lines, given.kind === "error" || given.severity === "error")];
    case "view":
      return [lines(given.lines, true)];
    case "chart":
    case "help":
    case "title":
      return [lines(given.lines, false)];
    case "banner":
      return [banner(given)];
    case "ended":
      return given.lines ? [lines(given.lines, true)] : null;
    case "values":
      return [plain(given.message, given.values.map((v) => `${v.name}: ${v.line}`))];
    case "log":
      return [plain(given.message, given.entries.map((e) => e.text))];
    default:
      return null;
  }
}

function element(name: string, className: string, ...children: Child[]): HTMLElement {
  const made = document.createElement(name);
  if (className) made.className = className;
  made.append(...children);
  return made;
}

/** A table as `given`, the lines of its box, until its place on the page has a width, and then
 * as those that `layout` gives for the characters that fit. */
function tableInBox(given: Span[][], layout: (width: number) => Promise<TextDocument>): HTMLElement {
  const box = (of: Span[][]) => {
    const drawn = lines(of, false);
    drawn.classList.add("r8-box");
    return drawn;
  };
  const made = element("div", "", box(given));
  let last = 0;
  const fit = async () => {
    const probe = element("pre", "r8-lines r8-box", "0".repeat(100));
    probe.style.cssText = "position: absolute; visibility: hidden";
    made.append(probe);
    const width = Math.floor((made.clientWidth / probe.getBoundingClientRect().width) * 100);
    probe.remove();
    // An element that is hidden or off the page has no width.
    if (!(width > 0 && Number.isFinite(width)) || width === last) return;
    last = width;
    const { kind, lines: fitted } = await layout(width);
    if (kind === "value" && last === width) made.replaceChildren(box(fitted));
  };
  let wait: ReturnType<typeof setTimeout> | undefined;
  new ResizeObserver(() => {
    clearTimeout(wait);
    // The lines before stay where r8 gives none, as after the end of its session.
    wait = setTimeout(() => fit().catch(() => {}), last === 0 ? 0 : PAUSE);
  }).observe(made);
  return made;
}

const spans = (line: Span[]) =>
  line.map(([text, role]) => element("span", `r8-role-${role}`, text));

function lines(of: Span[][], isError: boolean): HTMLElement {
  const children = of.map((line, i) => {
    const made = element("span", "r8-line", ...spans(line), i < of.length - 1 ? "\n" : "");
    // What a narrow pane wraps stays under the first word of its line.
    const { length } = /^ */.exec(line.map(([text]) => text).join(""))?.[0] ?? "";
    if (length > 0) Object.assign(made.style, { paddingLeft: `${length}ch`, textIndent: `-${length}ch` });
    return made;
  });
  return element("pre", isError ? "r8-lines r8-error r8-role-error_code" : "r8-lines", ...children);
}

/** The logo with its text beside it, which stands alone in a narrow place. */
function banner({ logo, colors, lines: text }: BannerDocument): HTMLElement {
  const drawn = element("pre", "r8-logo", logo.join("\n"));
  drawn.setAttribute("aria-hidden", "true");
  drawn.style.backgroundImage = `linear-gradient(90deg, ${colors.join(", ")})`;
  return element("div", "r8-banner", drawn, lines(text, false));
}

/** The message of an answer without an entry, or its entries. */
const plain = (message: string | null, entries: string[]) =>
  element("pre", "r8-lines", message ?? entries.join("\n"));

/** The header of a table, its page, its rules, and the buttons that turn it. */
function table(t: TablePage, options: ViewOptions): Child[] {
  const { rows = 50 } = options;
  const heads = t.columns.map((c) => head(c, t.missing_word));
  // A page of sensitive columns alone holds no cells, and its rows have their numbers.
  const cells = t.columns.find((c) => c.cells)?.cells;
  const count = cells?.length ?? Math.max(0, Math.min(rows, t.n_rows - t.row_offset));
  const body = Array.from({ length: count }, (_, i) => {
    const number = element("th", "r8-row r8-role-muted", `${t.first_row_number + i}`);
    number.setAttribute("scope", "row");
    return element("tr", "", number, ...t.columns.map((c) => cell(c, i)));
  });
  const drawn = element(
    "table",
    "r8-table",
    element("thead", "", element("tr", "", element("td", "r8-row"), ...heads)),
    element("tbody", "", ...body),
  );
  const isWhole = count === t.n_rows && t.columns.length === t.n_columns;
  return [
    element("div", "r8-header", ...spans(t.header)),
    element("div", "r8-scroll", drawn),
    ...(t.rules.length > 0 ? [lines(t.rules, false)] : []),
    ...("output_id" in t && options.turn && !isWhole ? [turns(t, count, options.turn, options)] : []),
  ];
}

function head(c: PageColumn, missingWord: string): HTMLElement {
  const parts = [
    [", ", c.type, c.role],
    [" ", c.unit && `(${c.unit})`, "muted"],
    [", ", c.qualifier, "muted"],
    [", ", c.missing ? `${c.missing.toLocaleString("en-US")} ${missingWord}` : null, "missing"],
  ];
  const about = parts.flatMap(([before, text, role]) => {
    return text && before ? [before, element("span", `r8-role-${role}`, text)] : [];
  });
  const made = element("th", c.is_number ? "r8-number" : "", c.name);
  made.setAttribute("scope", "col");
  made.append(element("small", "r8-about r8-role-muted", ...about.slice(1)));
  if (c.plot) made.append(element("span", "r8-plot r8-role-muted", c.plot.join("\n")));
  if (c.description) made.title = c.description;
  return made;
}

function cell(c: PageColumn, i: number): HTMLElement {
  const text = c.cells?.[i];
  const names = [c.is_number ? "r8-number" : "", text === null ? "r8-role-missing" : ""];
  const made = element("td", names.join(" ").trim(), text === null ? c.missing_text : (text ?? ""));
  const exact = c.exact?.[i];
  if (exact) made.title = exact;
  return made;
}

/** The buttons that turn the table `t`, whose page shows `shown` rows. */
function turns(
  t: TableDocument,
  shown: number,
  turn: NonNullable<ViewOptions["turn"]>,
  options: ViewOptions,
): HTMLElement {
  const { rows = 50, columns = 20 } = options;
  const { row_offset: row, column_offset: column } = t;
  const made = element("div", "r8-turns");
  const button = (label: string, isOff: boolean, firstRow: number, firstColumn: number) => {
    const one = element("button", "r8-turn", label) as HTMLButtonElement;
    one.type = "button";
    one.disabled = isOff;
    one.onclick = async () => {
      const on = [...made.querySelectorAll("button")].filter((b) => !b.disabled);
      for (const b of on) b.disabled = true;
      try {
        const next = await turn(
          t.output_id,
          { offset: Math.max(0, firstRow), count: rows },
          { offset: Math.max(0, firstColumn), count: columns },
        );
        made.parentElement?.replaceChildren(...(contentOf(next, options) ?? []));
      } finally {
        for (const b of on) b.disabled = false;
      }
    };
    return one;
  };
  const [nextRow, nextColumn] = [row + shown, column + t.columns.length];
  made.append(
    button("Rows before", row === 0, row - rows, column),
    button("Rows after", nextRow >= t.n_rows, nextRow, column),
    button("Columns before", column === 0, row, column - columns),
    button("Columns after", nextColumn >= t.n_columns, row, nextColumn),
  );
  return made;
}
