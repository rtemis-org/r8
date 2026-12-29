// The page of a table, which a tab of VS Code and one of JupyterLab show.

/** What a host adds to the page: `head`, such as its policy and its colors; the element of the
 * `script`; and `theme`, the class of a dark or a light page, where the host sets none itself. */
export type Host = { head: string; script: string; theme?: string };

export function pageOf({ head, script, theme = "" }: Host): string {
  return `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
${head}
<title>Table</title>
<style id="roles"></style>
<style>
html, body { height: 100%; margin: 0; padding: 0; overflow: hidden; }
body { display: flex; flex-direction: column; background: var(--vscode-editor-background); color: var(--vscode-editor-foreground); font: var(--vscode-editor-font-size) var(--vscode-editor-font-family); font-variant-ligatures: none; }
#sample { position: absolute; visibility: hidden; }
#band { flex: none; padding: 4px 0; background: var(--vscode-editorWidget-background); border-bottom: 1px solid var(--vscode-editorWidget-border, var(--vscode-panel-border)); }
#title { padding: 4px 12px; overflow: hidden; text-overflow: ellipsis; white-space: pre; }
/* The title, the field, and a text take a third of the tab at most, and a low tab keeps a line
 * of the text. */
#note, #message { max-height: max(1.4em, 33vh - 7em); padding: 2px 12px 4px; overflow: auto; white-space: pre-wrap; }
#note { color: var(--vscode-descriptionForeground); }
#note:empty, #message:empty { display: none; }
#bar { display: flex; align-items: center; gap: 1ch; padding: 2px 12px 4px; }
#field { position: relative; flex: 0 1 60ch; min-width: 10ch; color: var(--vscode-input-foreground); }
/* The text of the field is drawn by the layer over it, in its colors, and by a plain field
 * itself. */
#filter { box-sizing: border-box; width: 100%; padding: 2px 6px; font: inherit; color: transparent; caret-color: var(--vscode-input-foreground); background: var(--vscode-input-background); border: 1px solid var(--vscode-input-border, var(--vscode-panel-border)); }
#filter::selection { color: transparent; background: var(--vscode-editor-selectionBackground); }
.plain-filter #filter, .plain-filter #filter::selection { color: var(--vscode-input-foreground); }
.plain-filter #layer { display: none; }
#layer { position: absolute; inset: 3px 7px; overflow: hidden; pointer-events: none; white-space: pre; }
#colors { width: max-content; }
/* The colors of the terminal, where r8's prompt has the same ones. */
.code-function { color: var(--vscode-terminal-ansiBlue); }
.code-string { color: var(--vscode-terminal-ansiGreen); }
.code-number, .code-constant { color: var(--vscode-terminal-ansiCyan); }
.code-word { color: var(--vscode-terminal-ansiMagenta); }
.code-session_value, .code-parameter, .code-argument { color: var(--vscode-terminal-ansiYellow); }
.code-unknown, .code-error { color: var(--vscode-terminal-ansiRed); }
.code-error { text-decoration: underline; }
.code-comment { color: var(--vscode-descriptionForeground); }
#completions { position: absolute; z-index: 3; top: 100%; min-width: 24ch; max-width: 90vw; max-height: min(20em, 50vh); overflow: auto; color: var(--vscode-editorSuggestWidget-foreground); background: var(--vscode-editorSuggestWidget-background); border: 1px solid var(--vscode-editorSuggestWidget-border, var(--vscode-panel-border)); }
#completions [role="option"] { display: flex; justify-content: space-between; gap: 3ch; padding: 1px 6px; white-space: pre; cursor: pointer; }
#completions [role="option"]:hover { background: var(--vscode-list-hoverBackground); }
#completions [aria-selected="true"], #completions [aria-selected="true"] .muted { color: var(--vscode-editorSuggestWidget-selectedForeground); background: var(--vscode-editorSuggestWidget-selectedBackground); }
#filter::placeholder { color: var(--vscode-input-placeholderForeground); }
#refusal { padding: 8px 12px; overflow: auto; white-space: pre-wrap; }
body:not(.refused) > #refusal, .refused > :not(#refusal), .empty > #band:has(> #note:empty), .empty > #band > :not(#note) { display: none; }
#why { margin-bottom: 12px; }
#write, #open-text { padding: 2px 10px; font: inherit; white-space: nowrap; color: var(--vscode-button-secondaryForeground); background: var(--vscode-button-secondaryBackground); border: 1px solid var(--vscode-button-border, transparent); }
#write:enabled, #open-text { cursor: pointer; }
#write:enabled:hover, #open-text:hover { background: var(--vscode-button-secondaryHoverBackground); }
#write:disabled { opacity: 0.5; }
#filter:focus-visible, #write:focus-visible, #open-text:focus-visible { outline: 1px solid var(--vscode-focusBorder); outline-offset: -1px; }
#filter[aria-invalid="true"] { border-color: var(--vscode-errorForeground); outline-color: var(--vscode-errorForeground); }
#count { white-space: pre; }
#grid { flex: 1; margin-top: 10px; min-height: 0; overflow: auto; outline: none; }
#sight { position: sticky; top: 0; left: 0; overflow: hidden; }
.line, .cell, .corner, .row-number { position: absolute; top: 0; box-sizing: border-box; }
.line { height: var(--row); line-height: var(--row); }
.header, .corner { z-index: 1; background: var(--vscode-editor-background); }
.header .cell { cursor: pointer; }
.header { border: solid var(--vscode-panel-border); border-width: 1px 0; }
.cell { height: 100%; padding: 0 1ch; overflow: hidden; text-overflow: ellipsis; white-space: pre; }
.cell > div { overflow: hidden; text-overflow: ellipsis; }
.number { text-align: right; }
.name { font-weight: bold; }
/* The blocks of the two lines overlap, so the element is translucent and its color is not. */
.plot { position: absolute; bottom: 4px; left: 1ch; right: 1ch; line-height: 1; white-space: pre; opacity: 0.7; }
.muted, .row-number { color: color-mix(in srgb, var(--vscode-editor-foreground) 70%, transparent); }
.row-number { padding-right: 1ch; height: 100%; text-align: right; background: var(--vscode-editor-background); }
.corner { height: 100%; }
.line:not(.header):hover { background: var(--vscode-list-hoverBackground); }
#chosen { outline: 1px solid var(--vscode-focusBorder); outline-offset: -1px; }
</style>
</head>
<body class="${theme} empty">
<div id="sample" aria-hidden="true">${"0".repeat(100)}</div>
<div id="refusal"><div id="why" role="status"></div><button id="open-text" type="button">Open as Text</button></div>
<div id="band">
<div id="title"></div>
<div id="note" role="status"></div>
<div id="bar">
<label for="filter">Filter</label>
<div id="field">
<input id="filter" type="text" placeholder="age >= 18" spellcheck="false" autocomplete="off" aria-describedby="message" role="combobox" aria-autocomplete="list" aria-controls="completions" aria-expanded="false">
<div id="layer" aria-hidden="true"><div id="colors"></div></div>
<div id="completions" role="listbox" aria-label="Completions" hidden></div>
</div>
<button id="write" type="button" disabled title="Adds this filter and this order to the script as a statement, below the statement at the cursor. Nothing runs.">Write into Script</button>
<span id="count" role="status"></span>
</div>
<div id="message" role="status"></div>
</div>
<div id="grid" role="grid" tabindex="0" aria-activedescendant="chosen"><div id="space"><div id="sight"></div></div></div>
${script}
</body>
</html>`;
}
