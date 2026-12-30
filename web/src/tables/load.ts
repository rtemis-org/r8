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
  | { look: Look };

/** The colors and the font of the page, by its CSS variables, and its scheme. */
export type Look = { scheme: "light" | "dark"; values: Record<string, string> };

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

/** The variables that the page of a table reads: `--vscode-editor-background` and others. */
export const variablesOf = (page: string) => new Set(page.match(/--vscode-[\w-]+/g));

/**
 * The page of a table for an `iframe` without the origin of the page around it: `script` alone runs
 * there, and it reaches no server. The page takes messages of the window around it alone.
 */
export function frameOf({ pageOf, script }: Awaited<ReturnType<typeof loadTables>>, scheme: Look["scheme"]): string {
  const nonce = crypto.randomUUID();
  const policy = `default-src 'none'; script-src 'nonce-${nonce}'; style-src 'unsafe-inline'; font-src data:; base-uri 'none'; form-action 'none'`;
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
    if (source === parent && !("look" in data)) return;
    event.stopImmediatePropagation();
    if (source !== parent) return;
    const { scheme, values } = data.look as Look;
    const { style } = document.documentElement;
    style.colorScheme = scheme;
    for (const [name, value] of Object.entries(values)) style.setProperty(name, value);
    document.body.classList.toggle("vscode-light", scheme === "light");
    document.body.classList.toggle("vscode-dark", scheme === "dark");
  });
}
