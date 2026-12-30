/** The page of a table in a viewer, whose scripts a page loads with its first one. */

/** A question of the page of a table, or what the user asks of its host. */
export type FromPage = { ready: true } | { write: string } | Record<"ask" | "arrange" | "condition" | "styles", unknown>;

/** The rows that a viewer shows of its table. */
export type Arrangement = { condition: string | null; by: { name: string; descending: boolean }[] };

type Shown = { output: number; text: string; note: string; arrangement?: Arrangement };

/** What the host tells the page. The page takes more, by the answers of r8. */
export type ToPage =
  | { show: Shown }
  | { note: string }
  | { distributions: boolean }
  | { arranged: Arrangement & { rows: number | null; message: string } }
  | { look: Look }
  | { faces: Face[] };

/** The colors and the font of the page, by its CSS variables, its scheme, and the features of its font,
 * such as the ligatures. */
export type Look = { scheme: "light" | "dark"; values: Record<string, string>; features: string };

/** A file of a font, with the descriptors of its rule `@font-face`. */
export type Face = { family: string; file: ArrayBuffer; descriptors: FontFaceDescriptors };

type Ask = <T>(method: string, params: object) => Promise<T | undefined>;

type Tables = {
  pageOf(host: { head: string; script: string; theme: string }): string;
  answer(tell: (told: ToPage) => void, message: FromPage, output: number, ended: string, ask: Ask): Promise<void>;
};

let loaded: Promise<Tables & { script: string }> | undefined;

/** Loads `tables.js` and the script of the page, `table-page.js`, which stand beside this script. */
export function loadTables(): Promise<Tables & { script: string }> {
  const at = (name: string) => new URL(name, import.meta.url).href;
  const script = async () => {
    const response = await fetch(at("table-page.js"));
    if (!response.ok) throw new Error(`table-page.js: ${response.status}`);
    return response.text();
  };
  loaded ??= Promise.all([import(at("tables.js")) as Promise<Tables>, script()]).then(([{ pageOf, answer }, script]) => {
    return { pageOf, answer, script };
  });
  loaded.catch(() => {
    // The next table loads the scripts again.
    loaded = undefined;
  });
  return loaded;
}

/** The names of a list of fonts, in lower case. */
const familiesOf = (list: string) => list.split(",").map((name) => name.trim().replace(/^["']|["']$/g, "").toLowerCase());

/** The rules `@font-face` of a sheet, and none for a sheet of another origin, which cannot be read. */
function faceRulesOf(sheet: CSSStyleSheet): CSSFontFaceRule[] {
  try {
    return [...sheet.cssRules].filter((rule) => rule instanceof CSSFontFaceRule);
  } catch {
    return [];
  }
}

/**
 * The files of the fonts that `list` names and the page declares by `@font-face`. A frame without the
 * origin of the page cannot load them. A file that does not load leaves the next font of the list.
 */
export async function facesOf(list: string): Promise<Face[]> {
  const families = familiesOf(list);
  const faces = [...document.styleSheets].flatMap((sheet) =>
    faceRulesOf(sheet).map(async ({ style }): Promise<Face[]> => {
      const valueOf = (name: string) => style.getPropertyValue(name);
      const [family] = familiesOf(valueOf("font-family"));
      const address = /url\(\s*["']?([^"')]+)/.exec(valueOf("src"))?.[1];
      if (!family || !address || !families.includes(family)) return [];
      const response = await fetch(new URL(address, sheet.href ?? document.baseURI)).catch(() => undefined);
      if (!response?.ok) return [];
      const descriptors = {
        style: valueOf("font-style") || "normal",
        weight: valueOf("font-weight") || "normal",
        unicodeRange: valueOf("unicode-range") || "U+0-10FFFF",
      };
      return [{ family, file: await response.arrayBuffer(), descriptors }];
    }),
  );
  return (await Promise.all(faces)).flat();
}

/** The variables that the page of a table reads: `--vscode-editor-background` and others. */
export const variablesOf = (page: string) => new Set(page.match(/--vscode-[\w-]+/g));

/**
 * The page of a table for an `iframe` without the origin of the page around it: `script` alone runs
 * there, and it reaches no server. The page takes messages of the window around it alone.
 */
export function frameOf({ pageOf, script }: Awaited<ReturnType<typeof loadTables>>, scheme: Look["scheme"]): string {
  const nonce = crypto.randomUUID();
  const policy = `default-src 'none'; script-src 'nonce-${nonce}'; style-src 'unsafe-inline'; base-uri 'none'; form-action 'none'`;
  const host = `(${around})(${JSON.stringify(location.origin)});`;
  // A closing tag in the script's texts would end its element.
  const inline = (text: string) => `<script nonce="${nonce}">${text.replaceAll("</script", "<\\/script")}</script>`;
  return pageOf({
    head: `<meta http-equiv="Content-Security-Policy" content="${policy}">
<style>:root { color-scheme: ${scheme}; }</style>
${inline(host)}`,
    script: inline(script),
    theme: `vscode-${scheme}`,
  });
}

/** Runs in the frame before the page's script, by its text, so it reads no name of this module. */
function around(origin: string): void {
  const post = (message: unknown) => parent.postMessage(message, origin);
  Object.assign(window, { acquireVsCodeApi: () => ({ postMessage: post }) });
  addEventListener("message", (event) => {
    const { source, data } = event;
    if (source === parent && !("look" in data) && !("faces" in data)) return;
    event.stopImmediatePropagation();
    if (source !== parent) return;
    if ("faces" in data) {
      for (const { family, file, descriptors } of data.faces as Face[]) {
        document.fonts.add(new FontFace(family, file, descriptors));
      }
      return;
    }
    const { scheme, values, features } = data.look as Look;
    const { style } = document.documentElement;
    style.colorScheme = scheme;
    for (const [name, value] of Object.entries(values)) style.setProperty(name, value);
    document.body.style.fontFeatureSettings = features;
    document.body.classList.toggle("vscode-light", scheme === "light");
    document.body.classList.toggle("vscode-dark", scheme === "dark");
  });
}
