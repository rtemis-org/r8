// The extension of r8's scripts: it starts the language server `r8 lsp`, and sends
// statements to r8 in a terminal. Nothing starts in a workspace that the user has not
// trusted.

import { execFile } from "node:child_process";
import { accessSync, constants, statSync } from "node:fs";
import * as path from "node:path";
import * as vscode from "vscode";
import { Besides } from "./beside.ts";
import { Cells } from "./cells.ts";
import { type Channel, registerChannel } from "./channel.ts";
import { registerCharts } from "./chart/pane.ts";
import { type Help, registerHelp } from "./help/view.ts";
import { LONGEST, Queue } from "./queue.ts";
import { faultOfVersion, INSERTS, type Insert, insertAt, runnable, sent } from "./text.ts";
import { registerServer, type Server } from "./server/view.ts";
import { registerFiles } from "./table/file.ts";
import { registerNotebooks } from "./table/notebook.ts";
import { registerTables } from "./table/tabs.ts";
import { registerTitles } from "./titles.ts";
import { registerValues } from "./values/view.ts";

const LANGUAGE = "r8";

/** The settings that the server starts with. */
const SETTINGS = ["r8.path", "r8.readColumns"];

/** What the statements in r8's terminals gave. */
let channel: Channel | undefined;

/** Their results, and the types of the statements, beside the code. */
let besides: Besides | undefined;

/** The help of the functions. */
let help: Help | undefined;

/** The buttons over the cells. */
let cells: Cells | undefined;

/** The texts for the terminals whose r8 starts, or runs a statement. */
const queue = new Queue<vscode.Terminal>((terminal, text) => terminal.sendText(text, false));

/** The language server. */
let server: Server | undefined;

/** The program r8 that was found last, by the settings as they are. */
let program: string | undefined;

/** The script that the cursor was in last, which a table's tab writes to. */
let script: vscode.TextDocument | undefined;

export function activate(context: vscode.ExtensionContext): void {
  const run = (command: (editor: vscode.TextEditor) => Promise<void>) => async () => {
    const editor = vscode.window.activeTextEditor;
    if (editor?.document.languageId === LANGUAGE && vscode.workspace.isTrusted) {
      await start();
      await command(editor);
    }
  };
  const runCellAtCursor = run(runCell);
  cells = new Cells(partsOf);
  context.subscriptions.push(
    cells,
    vscode.languages.registerCodeLensProvider({ language: LANGUAGE }, cells),
    vscode.commands.registerCommand("r8.runStatement", run(runStatement)),
    vscode.commands.registerCommand("r8.runCell", (part?: unknown, document?: vscode.TextDocument) =>
      part instanceof vscode.Range ? runPart(part, document) : runCellAtCursor(),
    ),
    vscode.commands.registerCommand("r8.runAbove", runPart),
    vscode.commands.registerCommand("r8.runFile", run(runFile)),
    ...INSERTS.map((what) =>
      vscode.commands.registerTextEditorCommand(`r8.insert${what}`, (editor) => insert(editor, what)),
    ),
    vscode.commands.registerCommand("r8.startRepl", startRepl),
    vscode.workspace.onDidGrantWorkspaceTrust(start),
    vscode.workspace.onDidChangeConfiguration(async (e) => {
      if (SETTINGS.some((s) => e.affectsConfiguration(s))) {
        program = undefined;
        await (vscode.workspace.isTrusted && server?.restartIfWanted());
      }
    }),
  );
  const show = registerCharts(context);
  channel = registerChannel(context, (terminal, drawn) => {
    const { document, title, code } = drawn;
    return show({ document, title, code, statement: besides?.drawer(terminal, drawn) });
  });
  context.subscriptions.push(
    channel.onDidStand((terminal) => queue.release(terminal)),
    channel.onDidChange(({ terminal, input }) => {
      if (!input.hasEnded && input.statements.at(-1)?.state === "interrupted") {
        dropWaiting(terminal);
      }
      queue.hold(terminal, input.hasEnded ? LONGEST.sign : LONGEST.run);
    }),
    vscode.window.onDidCloseTerminal((terminal) => queue.drop(terminal)),
  );
  besides = new Besides(channel, () => server?.client);
  context.subscriptions.push(besides);
  registerValues(context, channel, (terminal, statement) => queue.send(terminal, sent(statement)));
  registerTables(context, channel, writeStatement);
  registerNotebooks(context);
  registerTitles(context, channel);
  registerFiles(context, findRunnable);
  const follow = (editor?: vscode.TextEditor) => {
    script = editor?.document.languageId === LANGUAGE ? editor.document : script;
  };
  follow(vscode.window.activeTextEditor);
  context.subscriptions.push(vscode.window.onDidChangeActiveTextEditor(follow));
  help = registerHelp(context, () => server?.client, start);
  context.subscriptions.push(channel.onDidAskHelp((html) => void help?.show(html)));
  const options = () => ({
    documentSelector: [{ language: LANGUAGE }],
    initializationOptions: {
      readColumns: vscode.workspace.getConfiguration("r8").get("readColumns", true),
      takesHtml: true,
    },
    markdown: { supportHtml: true, isTrusted: { enabledCommands: ["r8.openHelp"] } },
    middleware: { ...besides?.middleware },
  });
  server = registerServer(context, findRunnable, options, (client) => {
    besides?.follow(client);
    cells?.refresh();
    help?.refresh();
  });
  // VS Code fills the extension's views once this function has returned.
  if (isForNotebook()) {
    const first = vscode.workspace.onDidOpenTextDocument(({ languageId }) => {
      if (languageId === LANGUAGE) {
        first.dispose();
        void start();
      }
    });
    context.subscriptions.push(first);
  } else {
    void start();
  }
}

/** Whether a notebook without a cell of r8, such as one of Python, started the extension. Its
 * tables open in tabs without the program r8, which the user may lack. */
function isForNotebook(): boolean {
  const { notebookDocuments, textDocuments } = vscode.workspace;
  return notebookDocuments.length > 0 && !textDocuments.some((d) => d.languageId === LANGUAGE);
}

export async function deactivate(): Promise<void> {
  await server?.stop();
}

/** Starts the server in a trusted workspace, where none runs and the user has stopped none. */
async function start(): Promise<void> {
  if (vscode.workspace.isTrusted) {
    await server?.startIfWanted();
  }
}

/** Whether the server runs, which finds the code for the command `name`. Where the user has
 * stopped it, a message offers to start it. */
async function hasServer(name: string): Promise<boolean> {
  if (server?.state.kind === "stopped") {
    const [startIt, told] = [
      "Start Language Server",
      `${name} finds the code at the cursor by r8's language server, which is stopped. Start it, or select the code to run.`,
    ];
    if ((await vscode.window.showWarningMessage(told, startIt)) === startIt) {
      await server.start();
    }
  }
  return server?.client !== undefined;
}

/** The program for a terminal, which needs no server, or a message why there is none. */
async function programForTerminal(): Promise<string | undefined> {
  const found = await findRunnable();
  if (found.fault !== undefined) {
    void vscode.window.showErrorMessage(found.fault);
  }
  return found.program;
}

/** The program r8 that the extension runs, or why it runs none. */
export type Runnable = { program: string; fault?: undefined } | { program?: undefined; fault: string };

async function findRunnable(): Promise<Runnable> {
  if (program !== undefined && isProgram(program)) {
    return { program };
  }
  const found = findProgram();
  const fault = found === undefined ? MISSING : await faultOf(found);
  program = fault === undefined ? found : undefined;
  return program === undefined ? { fault: fault ?? MISSING } : { program };
}

const MISSING =
  "r8 was not found on the PATH. Install r8, or write the full path of the program in the setting `r8.path`.";

/** The program of the setting `r8.path`, or else the first `r8` on the `PATH`, whose
 * folders inside the workspace are left out, so that no workspace gives a program. */
function findProgram(): string | undefined {
  const stated = vscode.workspace.getConfiguration("r8").get<string>("path", "").trim();
  if (stated !== "") {
    return stated;
  }
  const folders = (vscode.workspace.workspaceFolders ?? []).map((f) => f.uri.fsPath);
  const isInside = (directory: string, folder: string) => {
    const way = path.relative(folder, directory);
    return !way.startsWith("..") && !path.isAbsolute(way);
  };
  const name = process.platform === "win32" ? "r8.exe" : "r8";
  return (process.env["PATH"] ?? "")
    .split(path.delimiter)
    .filter((d) => path.isAbsolute(d) && !folders.some((f) => isInside(d, f)))
    .map((d) => path.join(d, name))
    .find(isProgram);
}

function isProgram(file: string): boolean {
  try {
    accessSync(file, constants.X_OK);
    return statSync(file).isFile();
  } catch {
    return false;
  }
}

/** Why the extension cannot run `program`. */
async function faultOf(program: string): Promise<string | undefined> {
  if (!path.isAbsolute(program)) {
    return `The setting \`r8.path\` must be a full path, such as /usr/local/bin/r8, not \`${program}\`.`;
  }
  if (!isProgram(program)) {
    return `The setting \`r8.path\` must name a program that exists. No program was found at \`${program}\`.`;
  }
  const told = await new Promise<string>((resolve) => {
    execFile(program, ["--version"], { timeout: 10_000 }, (_, out) => resolve(out));
  });
  return faultOfVersion(program, told);
}

/** Runs the selection, or the statement at the cursor or the next one, after which the
 * cursor goes to the statement that follows. */
async function runStatement(editor: vscode.TextEditor): Promise<void> {
  const { document, selection } = editor;
  if (!selection.isEmpty) {
    await send(document, selection);
    return;
  }
  const found = (await hasServer("Run Statement")) ? await statementAt(document, selection.active) : undefined;
  if (found !== undefined && (await send(document, found))) {
    await moveTo(editor, found.end.line + 1);
  }
}

/** Writes a section, a cell, a pipe, or `??` at the cursor, in place of the selection. */
async function insert(editor: vscode.TextEditor, what: Insert): Promise<void> {
  const { start } = editor.selection;
  const before = editor.document.lineAt(start.line).text.slice(0, start.character);
  await editor.insertSnippet(new vscode.SnippetString(insertAt(what, before, editor.document.languageId)));
}

/** Writes `statement` into the script after the statement at the cursor, or into a new
 * script where none is open, and puts the cursor on it. Nothing runs. */
async function writeStatement(statement: string): Promise<void> {
  const document =
    script?.isClosed === false ? script : await vscode.workspace.openTextDocument({ language: LANGUAGE });
  const shown = vscode.window.visibleTextEditors.find((e) => e.document === document);
  const editor = await vscode.window.showTextDocument(document, { viewColumn: shown?.viewColumn });
  const cursor = editor.selection.active;
  const around = await statementAt(document, cursor);
  const line = around?.contains(cursor) ? around.end.line : cursor.line;
  const { isEmptyOrWhitespace: isBlank, range } = document.lineAt(line);
  const isWritten = await editor.edit((e) =>
    isBlank ? e.replace(range, statement) : e.insert(range.end, `\n${statement}`),
  );
  if (isWritten) {
    const at = new vscode.Position(isBlank ? line : line + 1, 0);
    editor.selection = new vscode.Selection(at, at);
    editor.revealRange(new vscode.Range(at, at));
  }
}

/** The statement at `place`, or else the next one. */
async function statementAt(document: vscode.TextDocument, place: vscode.Position): Promise<vscode.Range | undefined> {
  const client = server?.client;
  const answer = await client?.sendRequest<Around[] | null>("textDocument/selectionRange", {
    textDocument: { uri: client.code2ProtocolConverter.asUri(document.uri) },
    positions: [place],
  });
  const found = answer?.[0];
  return found && rangeOf(found);
}

/** Runs the cell or the section at the cursor, or the whole text where none is marked,
 * after which the cursor goes to the next one. */
async function runCell(editor: vscode.TextEditor): Promise<void> {
  const { document, selection } = editor;
  if (!(await hasServer("Run Cell"))) {
    return;
  }
  const parts = await partsOf(document);
  // Text before the first mark that binds nothing is no cell.
  const cell = parts.findLast((c) => !c.start.isAfter(selection.active)) ?? parts[0];
  if ((await send(document, cell)) && cell !== undefined) {
    // A cell ends where the next one starts, and the last one after its last line's text.
    await moveTo(editor, cell.end.character === 0 ? cell.end.line : cell.end.line + 1);
  }
}

/** Runs `part` of `document`, that of a button, and leaves the cursor where it is. */
async function runPart(part: vscode.Range, document?: vscode.TextDocument): Promise<void> {
  if (document !== undefined && vscode.workspace.isTrusted) {
    await start();
    await send(document, part);
  }
}

/** The cells and the sections of `document`, in their order. */
async function partsOf(document: vscode.TextDocument): Promise<vscode.Range[]> {
  const client = server?.client;
  const found = await client?.sendRequest<Marked[] | null>("textDocument/documentSymbol", {
    textDocument: { uri: client.code2ProtocolConverter.asUri(document.uri) },
  });
  return (found ?? []).filter((s) => s.kind === MODULE).map(rangeOf);
}

/** Shows r8's terminal, with the cursor in it, and opens one where none runs. */
async function startRepl(): Promise<void> {
  await start();
  const program = vscode.workspace.isTrusted ? await programForTerminal() : undefined;
  if (program !== undefined) {
    terminalOf(program, vscode.window.activeTextEditor?.document).show();
  }
}

/** Saves the document, and runs its file by `r8 <file>`, whose output stays shown. The
 * terminal takes the keys, since r8 asks there before it runs a file that differs from its
 * record. */
async function runFile(editor: vscode.TextEditor): Promise<void> {
  const { document } = editor;
  const program = (await document.save()) ? await programForTerminal() : undefined;
  if (program === undefined) {
    return;
  }
  const file = document.uri.fsPath;
  const task = new vscode.Task(
    { type: LANGUAGE },
    vscode.TaskScope.Workspace,
    path.basename(file),
    LANGUAGE,
    new vscode.ProcessExecution(program, [file], { cwd: folderOf(document) }),
  );
  task.presentationOptions = { clear: true, focus: true };
  await vscode.tasks.executeTask(task);
}

/** The protocol's kind of a section or a cell. */
const MODULE = 2;

type Place = { line: number; character: number };
type Around = { range: { start: Place; end: Place } };
type Marked = Around & { kind: number };

/** The editor's range of an answer: both count lines and UTF-16 units from 0. */
function rangeOf({ range: { start, end } }: Around): vscode.Range {
  return new vscode.Range(start.line, start.character, end.line, end.character);
}

/** Moves the cursor to the first line from `line` on that holds more than a comment, or
 * else to an empty line at the end, which it adds where the text has none. */
async function moveTo(editor: vscode.TextEditor, line: number): Promise<void> {
  const { document } = editor;
  let next = line;
  while (next < document.lineCount && /^\s*(#(?!\s*%%).*)?$/.test(document.lineAt(next).text)) {
    next += 1;
  }
  const end = () => document.lineAt(document.lineCount - 1).range.end;
  if (next >= document.lineCount && !document.lineAt(document.lineCount - 1).isEmptyOrWhitespace) {
    await editor.edit((e) => e.insert(end(), "\n"));
  }
  const at = next < document.lineCount ? new vscode.Position(next, 0) : end();
  editor.selection = new vscode.Selection(at, at);
  editor.revealRange(new vscode.Range(at, at));
}

/** Runs the text at `range`, or the whole one, in r8's terminal, and gives whether it was
 * sent. */
async function send(document: vscode.TextDocument, range?: vscode.Range): Promise<boolean> {
  const checked = runnable(document.getText(range));
  if (typeof checked !== "string") {
    if (checked.fault !== undefined) {
      void vscode.window.showErrorMessage(checked.fault);
    }
    return false;
  }
  const program = await programForTerminal();
  if (program === undefined) {
    return false;
  }
  const terminal = terminalOf(program, document);
  terminal.show(true);
  besides?.sent(terminal, checked, document, range);
  queue.send(terminal, sent(checked));
  return true;
}

/** Leaves out what waits for the statement that Ctrl-C stopped, and says so. */
function dropWaiting(terminal: vscode.Terminal): void {
  const count = queue.drop(terminal).length;
  if (count > 0) {
    besides?.dropped(terminal);
    const waited = count === 1 ? "The text that waited" : `The ${count} texts that waited`;
    const were = count === 1 ? "was" : "were";
    vscode.window.setStatusBarMessage(`r8: ${waited} for the stopped statement ${were} not run.`, 10_000);
  }
}

/** The program of each terminal that this window opened. */
const opened = new WeakMap<vscode.Terminal, string>();

/** The open terminal of `program`, or a new one in the folder of `document`. */
function terminalOf(program: string, document?: vscode.TextDocument): vscode.Terminal {
  // A terminal that outlived a reload of the window states another program, and is known
  // by its r8, which answers over the channel.
  const isOpen = (t: vscode.Terminal) =>
    t.exitStatus === undefined &&
    (opened.has(t) ? opened.get(t) === program : channel?.sessions.includes(t) === true);
  const found = vscode.window.terminals.find(isOpen);
  if (found !== undefined) {
    return found;
  }
  const env = channel?.environment() ?? {};
  const terminal = vscode.window.createTerminal({
    name: "r8",
    shellPath: program,
    cwd: folderOf(document),
    env,
  });
  opened.set(terminal, program);
  // Without an address, no r8 tells that its prompt stands.
  if (Object.keys(env).length > 0) {
    queue.hold(terminal, LONGEST.start);
  }
  return terminal;
}

/** The folder of the workspace that holds `document`, from which its paths are read. */
function folderOf(document?: vscode.TextDocument): string | undefined {
  const folder = document && vscode.workspace.getWorkspaceFolder(document.uri);
  const first = vscode.workspace.workspaceFolders?.[0];
  const own = document?.uri.scheme === "file" ? path.dirname(document.uri.fsPath) : undefined;
  return folder?.uri.fsPath ?? first?.uri.fsPath ?? own;
}
