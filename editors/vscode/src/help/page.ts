// The page of help: the help of a function as the language server lays it out, in the
// colors and the fonts of the editor. The page runs no script and loads nothing.

/** The page that shows `help`, HTML in which the server has escaped each text; `place`
 * names the colors of its background. */
export function pageOf(help: string, place: string): string {
  return `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; style-src 'unsafe-inline'">
<title>Help</title>
<style>
body { max-width: 56em; margin: 0; padding: 8px 16px 16px; background: var(--vscode-${place}-background); color: var(--vscode-foreground); font: var(--vscode-font-size) / 1.5 var(--vscode-font-family); }
header, footer { display: flex; flex-wrap: wrap; gap: 0 20px; color: var(--vscode-descriptionForeground); }
header { justify-content: space-between; padding-bottom: 6px; border-bottom: 1px solid var(--vscode-panel-border); }
header span:last-child { margin-left: auto; }
footer { margin-top: 20px; padding-top: 6px; border-top: 1px solid var(--vscode-panel-border); }
h1 { margin: 14px 0 18px; font-size: 1.5em; font-weight: normal; line-height: 1.35; overflow-wrap: anywhere; }
h2 { margin: 24px 0 8px; font-size: 1em; }
a { color: var(--vscode-textLink-foreground); text-decoration: none; }
a:hover, a:hover span { text-decoration: underline; }
p { margin: 0 0 12px; }
.empty { color: var(--vscode-descriptionForeground); }
.empty code { white-space: nowrap; }
/* The usage and the examples, which a reader looks for first. */
pre { margin: 0 0 12px; padding: 8px 12px; border: 1px solid var(--vscode-panel-border); border-radius: 4px; }
/* A long line wraps under its start, four characters in. */
pre div { padding-left: 4ch; text-indent: -4ch; white-space: pre-wrap; overflow-wrap: anywhere; }
pre, code { background: none; color: inherit; font-family: var(--vscode-editor-font-family); font-size: var(--vscode-editor-font-size); font-variant-ligatures: none; }
table { border-collapse: collapse; width: 100%; }
td { padding: 0; vertical-align: top; }
/* The sentences on an argument, and the heading of a block of arguments, placed as an h2. */
td[colspan] { padding-bottom: 8px; }
td[colspan="3"] { padding-top: 16px; }
tr:first-child > td[colspan="3"] { padding-top: 12px; }
td[align="right"] { white-space: nowrap; }
code { padding: 0; }
@media (max-width: 480px) {
  /* The name and the default share a line, and what the argument takes and means stand under
     them, each in the width of the page. */
  tr { display: grid; grid-template-columns: minmax(0, 1fr) auto; }
  td { overflow-wrap: anywhere; }
  td:empty { display: none; }
  td[colspan="3"] { grid-column: 1 / 3; }
  td:nth-child(2) { grid-column: 1 / 3; padding-left: 16px; }
  td:nth-child(2):not([colspan]) { grid-row: 2; }
}
</style>
</head>
<body>
${help}
</body>
</html>`;
}

/** The page before a function is asked for. */
export const EMPTY =
  "<p class=\"empty\">The help of a function shows here, by <code>?filter</code> in r8's terminal or <strong>r8: Open Help</strong> in a script.</p>";

/** The function whose title is `line`, as r8's prompt prints it for the function's name alone:
 * the name, two spaces, and what the function does. */
export function titled(line: string, functions: { name: string; about: string }[]): string | undefined {
  return functions.find(({ name, about }) => line.trimEnd() === `${name}  ${about}`)?.name;
}
