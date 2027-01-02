/** A session of r8 in a worker of the page. */

import type {
  ArraysDocument,
  BannerDocument,
  CallHelpDocument,
  ColumnsDocument,
  CompletionsDocument,
  ConditionTextDocument,
  EndedDocument,
  DistributionsDocument,
  HashDocument,
  HelpDocument,
  IsCompleteDocument,
  LevelsDocument,
  UnreadColumnsDocument,
  OutputDocument,
  Place,
  Range,
  RecipeCallsDocument,
  RecipeDocument,
  RecipeEntry,
  RoleStylesDocument,
  Span,
  TableDocument,
  TableMadeDocument,
  TextDocument,
  ValuesDocument,
  ViewDocument,
  ViewerAnswerDocument,
  WrittenDocument,
} from "./documents.ts";
import type { Answer, FunctionName, Question, StoredFile } from "./protocol.ts";
import { type Asks, type ColumnArray, type Expression, R8Error, InterruptedError, Table, arraysOf, checkFinite, placed } from "./table.ts";

export {
  type ColumnArray,
  type Expression,
  InterruptedError,
  R8Error,
  type Table,
  textsOf,
} from "./table.ts";

/** The levels of a factor, in order. */
export type FactorLevels = { levels: string[]; isOrdered?: boolean };

/**
 * A file that the page added, with the levels of its factors by the names of their columns, or
 * that a call of the page wrote, whose content is a copy of r8's.
 */
type File = { file: string; content: Blob; levels?: Record<string, FactorLevels>; isWritten?: true };

/** A statement that ended with a value, or a name that the page gave a table. */
type Statement = {
  /** The statement, or the name. */
  text: string;
  /** The call that made the table of the name. */
  of?: Call;
  /** The names that it bound: that of each argument for the block `args`. */
  names: string[];
  /** The values that the run gave for the arguments of a script. */
  given?: ArgumentTexts;
  /** The statements that made what it read: values, and files that they wrote. */
  reads: Statement[];
  /** The numbers of its tables on the page. */
  outputs: number[];
  /** Its places in r8's log: 0 for the block `metadata`, and 1 for each argument of `args`. */
  places: number;
};

/** What the user wrote for arguments of a script, by their names: `50` or `New York`. */
export type ArgumentTexts = Record<string, string>;

/** A table that a viewer shows, with the rows that the user filtered and sorted. */
export type TableViewer = {
  /**
   * The answer of r8 to a question of the page of the table, such as `r8/page` for the cells in sight
   * and `r8/arrange` for the rows of a condition and an order; `undefined` where r8 has let the
   * table go, as after a restart. `Session.interrupt()` ends `r8/arrange`, and the viewer then keeps its rows.
   */
  ask<T>(method: string, params: object): Promise<T | undefined>;
  /** Lets the table go. */
  close(): Promise<void>;
};

/** What a viewer shows: the table that a name holds, that of an output with the text of its
 * statement, or that of `:view`. */
export type Viewed = { name: string } | { output: number; text: string } | ViewDocument;

/** A call that made a table of the page. */
type Call = {
  call: FunctionName;
  /** The text of the call, for one that takes a text. */
  asked?: string;
  /** Its numbers after that of the table that it reads. */
  numbers?: number[];
  /** The arrays that the page gave, which a restart gives again. */
  bytes?: Blob;
  table: Table;
  /** The call that made the table that it reads. */
  of?: Call;
  /** The call that made the table whose rows it binds below those. */
  below?: Call;
  /** The statement that gave its table a name. */
  reads?: Statement;
};

/** The removal of a name whose latest value is lost. */
type Removal = { removed: string };

/** The removal of a file, which a statement before it can have read. */
type FileRemoval = { removedFile: string };

/** The command `:reset`, after which a session has no name and r8's log starts at 0. */
type Reset = { isReset: true };

/** What made the session, in its order. */
type Step = File | Statement | Call | Removal | FileRemoval | Reset;

/** A run or a call over a table, from the moment that the page asks for it. */
type Turn = { hasStarted: boolean; isStopped: boolean };

type Reply = Exclude<Answer, { document: string }>;
type Take = (document: OutputDocument, bytes?: ArrayBuffer) => void;

/** A request, an answer, or a notification of the Language Server Protocol. */
export type LspMessage = {
  id?: number | string;
  method?: string;
  params?: unknown;
  result?: unknown;
  error?: { code: number; message: string };
};

export type SessionOptions = {
  /** The script of the worker, with the module beside it. */
  worker?: URL;
  /** Called when r8 starts again, before it restores the session, which `Session.interrupt()` ends. */
  onRestoring?: () => void;
  /**
   * Called when r8 has started again, with the statements and the files that it could not
   * restore. Where one of the statements writes a file that an earlier one wrote as well,
   * the file holds what the earlier one wrote.
   */
  onRestored?: (notRestored: string[]) => void;
};

/**
 * A session of r8, which runs statements one after another.
 *
 * Where a statement ends r8 itself, as with a full memory, the session starts r8 in a new
 * worker, writes its files and runs its statements there again, and goes on. An output
 * keeps its number.
 */
export class Session {
  #options: SessionOptions;
  #worker: Worker | undefined;
  #flag: Int32Array | null;
  /** Ends the question that waits for the worker. */
  #reply: ((reply: Reply) => void) | undefined;
  #take: Take = () => {};
  /** The last question, which the next one follows. */
  #last: Promise<unknown> = Promise.resolve();
  #journal: Step[] = [];
  /** The worker's number of each output that the page shows. */
  #outputs = new Map<number, number>();
  #shown = 0;
  /** The worker's number of each table that the page holds. */
  #tables = new Map<Table, number>();
  /** The worker's number of the table of each viewer, by the number of a `view` document. */
  #viewers = new Map<number, number>();
  #viewed = 0;
  /** The last command that set whether tables have plots, which a restart gives again. */
  #plots: string | undefined;
  /** Whether statements or a call over a table run, which a stop then ends. */
  #isRunning = false;
  #isStopped = false;
  /** The runs and the calls over a table that have not ended, in the order of the queue. */
  #turns: Turn[] = [];
  #isClosed = false;

  private constructor(options: SessionOptions) {
    this.#options = options;
    this.#flag = globalThis.crossOriginIsolated ? new Int32Array(new SharedArrayBuffer(4)) : null;
  }

  static async start(options: SessionOptions = {}): Promise<Session> {
    const session = new Session(options);
    await session.#open();
    return session;
  }

  /**
   * Whether `interrupt()` ends the statement alone. Where it is `false`, on a page without the two
   * headers that isolate it, `interrupt()` ends r8, which starts again and runs the statements
   * before that one again.
   */
  get hasInPlaceInterrupt(): boolean {
    return this.#flag !== null;
  }

  /**
   * Runs the statements of `text`, and gives `take` each document as it comes. With `given`, the
   * block `args` of the text takes these values in place of its defaults, and r8 refuses a name
   * that the block does not have. A text without the block takes none of them.
   */
  run(text: string, take: Take, given?: ArgumentTexts): Promise<void> {
    const stopped = async () => take(await this.#document<EndedDocument>("restarted", "", 0, 1));
    return this.#stoppableTurn(stopped, async () => {
      let ended = 0;
      let outputs: number[] = [];
      const reply = await this.#running(text, given, (document) => {
        if (document.kind === "table") {
          this.#outputs.set(++this.#shown, document.output_id);
          document.output_id = this.#shown;
          outputs.push(this.#shown);
        } else if (document.kind === "view") {
          this.#viewers.set(++this.#viewed, document.output);
          document.output = this.#viewed;
        } else if (document.kind === "ended") {
          if (document.state === "value" && document.at) {
            const log = this.#log();
            const reads = (document.reads ?? []).flatMap((i) => log[i] ?? []);
            const { names = [], log_index } = document;
            const places = (log_index ?? log.length - 1) + 1 - log.length;
            this.#journal.push({ text: part(text, document.at), names, given, reads, outputs, places });
          }
          outputs = [];
          ended += 1;
        }
        if (document.kind === "message" && document.severity !== "error") {
          if (/^\s*:distributions\s+\S/.test(text)) this.#plots = text;
          if ("is_reset" in document) {
            this.#journal.push({ isReset: true });
            this.#plots = undefined;
          }
        }
        take(document);
      });
      if (!("lost" in reply)) return;
      if (this.#isClosed) throw new Error(reply.lost);
      const isStopped = this.#isStopped;
      const lost = (await this.#restart()).join("\n");
      take(await this.#document<EndedDocument>("restarted", lost, ended, +isStopped));
    });
  }

  /**
   * Ends the statement that runs, whose names keep their values, or the call over a table,
   * which rejects with `InterruptedError`. Where the first of them still waits for another
   * answer of r8, such as `values()`, it ends in the same way without starting. With none, it
   * does nothing.
   */
  interrupt(): void {
    if (!this.#isRunning) {
      const [first] = this.#turns;
      if (first && !first.hasStarted) first.isStopped = true;
      return;
    }
    this.#isStopped = true;
    if (this.#flag) Atomics.store(this.#flag, 0, 1);
    else this.#end("stopped");
  }

  /** Ends the worker, and with it the session. */
  close(): void {
    this.#isClosed = true;
    this.#end("the session is closed");
  }

  /**
   * Writes a file, which statements read by its name.
   *
   * A `File` that the user chose is read from the disk as statements ask for it. After it
   * changes on the disk, a read refuses it until the user chooses it again and the page adds
   * it. In Firefox, and in WebKit within the same second, a change that keeps the size and
   * the first and last 64 KB is read as it stands, and in Firefox a file that had grown
   * before the page added it is read up to its earlier size.
   *
   * With `levels`, for a Parquet file whose factors are stored as texts, the session writes
   * `<name>.r8h` beside it, by which a statement reads the factors with these levels in their
   * order: `read_table("labs.parquet", descriptor = "labs.parquet.r8h")`. Where a column holds
   * a text that is none of its levels, the promise rejects with a message that names both,
   * and no file is written.
   */
  addFile(
    name: string,
    content: Blob,
    { levels }: { levels?: Record<string, FactorLevels> } = {},
  ): Promise<void> {
    return this.#queued(async () => {
      const file = { file: name, content, levels };
      const refused = await this.#write(file);
      if (refused) throw new Error("lost" in refused ? refused.lost : refused.failed);
      this.#journal.push(file);
    });
  }

  /** Writes a file, with the descriptor of its levels, or gives why it is not written. */
  async #write({ file, content, levels }: File): Promise<Exclude<Reply, { done: unknown }> | null> {
    const ask = async (question: Question) => {
      let told: OutputDocument | undefined;
      const reply = await this.#ask(question, (document) => (told = document));
      if (!("done" in reply)) return reply;
      return told && "lines" in told ? { failed: textOf(told.lines ?? []) } : null;
    };
    if (!levels || Object.keys(levels).length === 0) {
      return ask({ ask: "write", name: file, content });
    }
    // The files take their names once the levels fit the cells.
    const draft = `${file}.new.parquet`;
    const fields = Object.entries(levels).flatMap(([column, of]) => {
      return [column, of.isOrdered ? "1" : "0", `${of.levels.length}`, ...of.levels];
    });
    const text = [draft, file, ...fields].map((field) => `${field}\0`).join("");
    const refused =
      (await ask({ ask: "write", name: draft, content })) ??
      (await ask({ ask: "call", name: "describe", text }));
    if (refused) {
      await this.#ask({ ask: "remove", name: draft });
      return refused;
    }
    return (
      (await ask({ ask: "rename", from: draft, to: file })) ??
      (await ask({ ask: "rename", from: `${draft}.r8h`, to: `${file}.r8h` }))
    );
  }

  /**
   * Removes a file, which frees its memory in r8. The tables that were read from it stay. The
   * page keeps the content of a file that a statement or a call can have read, which a restart
   * reads again.
   */
  removeFile(name: string): Promise<void> {
    return this.#queued(async () => {
      await this.#asked({ ask: "remove", name });
      const added = this.#journal.findLast((step) => "file" in step && step.file === name);
      this.#dropUnread(name);
      this.#journal.push({ removedFile: name });
      if (added && "levels" in added && added.levels) {
        await this.#ask({ ask: "remove", name: `${name}.r8h` });
        this.#journal.push({ removedFile: `${name}.r8h` });
      }
    });
  }

  /** The files of the session, those that statements wrote among them. */
  files(): Promise<StoredFile[]> {
    return this.#queued(async () => (await this.#asked({ ask: "files" })) as StoredFile[]);
  }

  readFile(name: string): Promise<Blob> {
    return this.#queued(async () => {
      const kept = this.#unread(name);
      return kept?.isWritten ? kept.content : ((await this.#asked({ ask: "read", name })) as Blob);
    });
  }

  /**
   * Another page of the table of an output: `count` rows and columns from the ones at `offset`,
   * which counts from 0.
   */
  page(
    output: number,
    rows: { offset: number; count: number },
    columns: { offset: number; count: number },
  ): Promise<TableDocument | TextDocument> {
    return this.#queued(async () => {
      // No output has the number 0, for which r8 answers that the table is gone.
      const number = this.#outputs.get(output) ?? 0;
      const range = [rows.offset, rows.count, columns.offset, columns.count];
      const page = await this.#document<TableDocument | TextDocument>(
        "page",
        undefined,
        number,
        ...range,
      );
      return page.kind === "table" ? { ...page, output_id: output } : page;
    });
  }

  /**
   * The table of an output as r8's prompt prints it: its first and last rows, and the columns that
   * fit in lines of `width` characters.
   */
  layout(output: number, width = 80): Promise<TextDocument> {
    return this.#queued(() =>
      this.#document("layout", undefined, this.#outputs.get(output) ?? 0, width),
    );
  }

  /** Keeps a table for a viewer, or gives `null` where `of` names none. */
  async viewer(of: Viewed): Promise<TableViewer | null> {
    const number = "kind" in of ? of.output : await this.#queued(() => this.#keepViewed(of));
    if (!this.#viewers.has(number)) return null;
    return {
      ask: (method, params) => this.#askViewer(number, method, params),
      close: () => this.#askViewer(number, "r8/close", {}).then(() => void this.#viewers.delete(number)),
    };
  }

  /** The number of the table that r8 keeps for a viewer, or 0, the number of none. */
  async #keepViewed(of: Exclude<Viewed, ViewDocument>): Promise<number> {
    const params = "name" in of ? of : { shown: this.#outputs.get(of.output) ?? 0, text: of.text };
    const text = JSON.stringify({ method: "r8/open", params });
    const { answer } = await this.#document<ViewerAnswerDocument>("viewer", text);
    const { output } = answer as { output: number | null };
    if (output === null) return 0;
    this.#viewers.set(++this.#viewed, output);
    return this.#viewed;
  }

  #askViewer<T>(number: number, method: string, params: object): Promise<T | undefined> {
    const isLong = method === "r8/arrange";
    const ask = async () => {
      const output = this.#viewers.get(number);
      if (output === undefined) return undefined;
      const text = JSON.stringify({ method, params: { ...params, output } });
      const { answer } = isLong
        ? (await this.#answer<ViewerAnswerDocument>({ name: "viewer", text })).document
        : await this.#document<ViewerAnswerDocument>("viewer", text);
      return (answer as T | null) ?? undefined;
    };
    return isLong ? this.#called(ask) : this.#queued(ask);
  }

  /** Lets the table of an output go, whose place on the page is cleared. */
  release(output: number): Promise<void> {
    return this.#queued(async () => {
      const number = this.#outputs.get(output);
      if (number === undefined) return;
      this.#outputs.delete(output);
      await this.#asked({ ask: "call", name: "release", numbers: [number] });
    });
  }

  /** The logo, the versions, and the first keys, as r8's prompt shows them where it starts. */
  banner(): Promise<BannerDocument> {
    return this.#queued(() => this.#document("banner"));
  }

  /** The help of a topic, or of r8 for an empty one. */
  help(topic: string): Promise<HelpDocument | TextDocument> {
    return this.#queued(() => this.#document<HelpDocument | TextDocument>("help", topic));
  }

  /** The names that complete `text` at a place. */
  completions(text: string, at: Place): Promise<CompletionsDocument> {
    return this.#queued(() => this.#document("complete", text, at.line, at.character));
  }

  /** The function in whose parentheses a place stands, and its arguments. */
  callHelp(text: string, at: Place): Promise<CallHelpDocument> {
    return this.#queued(() => this.#document("call_help", text, at.line, at.character));
  }

  /**
   * Gives r8's language server a message of an editor, one of the Language Server Protocol, and
   * answers with the messages that the server sends for it. The server knows the texts that the
   * editor opens, and the columns of the page's files, but no value of the session. It starts
   * again with r8, as `SessionOptions.onRestored` states, and the editor then opens its texts anew. The
   * answer waits for the statements that run.
   */
  sendLspMessage(message: LspMessage): Promise<LspMessage[]> {
    return this.#queued(async () => {
      const given: LspMessage[] = [];
      const text = JSON.stringify({ jsonrpc: "2.0", ...message });
      const take = (document: unknown) => given.push(document as LspMessage);
      const reply = await this.#ask({ ask: "call", name: "editor", text }, take);
      if (!("lost" in reply)) return given;
      if (!this.#isClosed) await this.#restart();
      throw new Error(reply.lost);
    });
  }

  /**
   * Whether `text` runs as it stands: `false` where a further line continues it, as within an
   * open bracket. A command and a text with a mistake are complete. The answer waits for the
   * statements that run.
   */
  isComplete(text: string): Promise<boolean> {
    return this.#queued(async () => {
      return (await this.#document<IsCompleteDocument>("is_complete", text)).is_complete;
    });
  }

  /** The spaces that a line after `text` begins with in r8's layout, `null` within a passage of
   * prose. The answer waits for the statements that run. */
  indentationAfter(text: string): Promise<number | null> {
    return this.#queued(async () => {
      return (await this.#document<IsCompleteDocument>("is_complete", text)).indentation;
    });
  }

  /** The styles of the roles in documents, which `styleRoles()` gives a page. */
  roleStyles(): Promise<RoleStylesDocument> {
    return this.#queued(() => this.#document("role_styles"));
  }

  values(): Promise<ValuesDocument> {
    return this.#queued(() => this.#document("values"));
  }

  /** `count` columns of the table that `name` holds, from the one at `offset`, from 0. */
  columns(name: string, offset: number, count: number): Promise<ColumnsDocument> {
    return this.#queued(() => this.#document("columns", name, offset, count));
  }

  /**
   * The levels of each factor of the table that `name` holds, by the names of the columns, in
   * the form that `addFile()` takes. A sensitive column is left out.
   */
  levels(name: string): Promise<Record<string, Required<FactorLevels>>> {
    return this.#queued(async () => {
      const { columns } = await this.#document<LevelsDocument>("levels", name);
      return Object.fromEntries(columns.map(({ name, levels, is_ordered: isOrdered }) => [name, { levels, isOrdered }]));
    });
  }

  /**
   * The table of a file that the page added, read as `read_table()` reads it: by the descriptor
   * beside it, or by `descriptor`, the name of another.
   *
   * With `columns`, the table has the columns named, in the order given, and no other column
   * is read, so that a column that r8 does not read refuses nothing where it is left out.
   *
   * With `filter`, the table has the rows where the condition is true, which can read any
   * column of the file. The promise rejects where it is missing in a row, as it does in
   * `Table.filter()`. Of a Parquet file, the parts that cannot hold such a row are not read.
   * The cells of the other rows are not checked, which a message of the table states.
   *
   * With `levels`, for a file whose factors are stored as texts, these text columns are factors
   * with these levels in their order, and no descriptor is written. Where a column
   * holds a text that is none of its levels, the promise rejects with a message that names
   * both.
   */
  readTable(
    file: string,
    options: {
      columns?: string[];
      filter?: Expression;
      descriptor?: string;
      levels?: Record<string, FactorLevels>;
    } = {},
  ): Promise<Table> {
    if (options.filter !== undefined) checkFinite(options.filter, "condition `filter` of `readTable()`");
    const levels = Object.entries(options.levels ?? {}).map(([column, of]) => {
      return [column, { levels: of.levels, is_ordered: of.isOrdered }];
    });
    const asked = JSON.stringify({ file, ...options, levels: Object.fromEntries(levels) });
    return this.#called(() => this.#made({ call: "open", asked }));
  }

  /**
   * The columns of a file that the page added and that r8 does not read, each with the reason,
   * such as `lists or records`: those that `columns` of `readTable()` has to leave out. It is empty
   * where the file reads whole. No cell is read.
   */
  unreadColumns(file: string): Promise<{ name: string; reason: string }[]> {
    return this.#queued(async () => {
      return (await this.#document<UnreadColumnsDocument>("unread_columns", file)).columns;
    });
  }

  /**
   * For each entry of the recipe of a view the columns that it reads and the form of its
   * condition in a filter panel, or its refusal. No table is read, so `Table.applyRecipe()`
   * alone tells whether a table has the columns and the levels.
   */
  recipeCalls(recipe: RecipeEntry[]): Promise<RecipeCallsDocument["entries"]> {
    return this.#called(async () => {
      const asked = JSON.stringify(recipe);
      return (await this.#answer<RecipeCallsDocument>({ name: "recipe_calls", text: asked })).document.entries;
    });
  }

  /**
   * The recipe with the column `from[i]` under the name `to[i]`, all of them at once, and the
   * rest of each text as it is written.
   */
  renameRecipe(recipe: RecipeEntry[], from: string[], to: string[]): Promise<RecipeEntry[]> {
    return this.#called(async () => {
      const text = JSON.stringify({ recipe, from, to });
      return (await this.#answer<RecipeDocument>({ name: "rename_recipe", text })).document.recipe;
    });
  }

  /** The text of a condition in r8, `age >= 40`, as an entry of a recipe holds it. */
  conditionText(condition: Expression): Promise<string> {
    return this.#called(async () => {
      checkFinite(condition, "condition of `conditionText()`");
      const text = JSON.stringify(condition);
      return (await this.#answer<ConditionTextDocument>({ name: "condition_text", text })).document.text;
    });
  }

  /** The table of a `.r8d` file that the page added or a table wrote, with its type. */
  read(file: string): Promise<Table> {
    return this.#called(() => this.#made({ call: "read", asked: file }));
  }

  /**
   * Gives `name` the table, which statements then read, in place of the value that it has. The
   * answer is the line that `name = value` prints. The rows of a filtered or a sorted table are
   * copied.
   */
  bind(name: string, table: Table): Promise<TextDocument> {
    return this.#called(async () => {
      const of = this.#journal.find((s) => "call" in s && s.table === table) as Call | undefined;
      const numbers = [this.#tables.get(table) ?? 0];
      const { document } = await this.#answer<TextDocument>({ name: "bind", text: name, numbers });
      this.#journal.push({ text: name, names: [name], of, reads: [], outputs: [], places: 1 });
      return document;
    });
  }

  /** The table that `name` holds, which stays with the page when the name takes another value. */
  table(name: string): Promise<Table> {
    return this.#called(() => {
      const reads = this.#journal.findLast((s) => "text" in s && s.names.includes(name));
      return this.#made({ call: "table", asked: name, reads: reads as Statement | undefined });
    });
  }

  /**
   * The table of `columns`, in their order, whose cells r8 copies. It has no declared type
   * and no rules. `Table.set()` checks arrays against the type of the table that it is called on.
   *
   * `Table.arrays()` gives the same form. The session keeps a copy of the arrays while the
   * table, or one made from it, is held.
   */
  tableFromArrays(columns: ColumnArray[]): Promise<Table> {
    return this.#called(async () => {
      const { places, bytes } = placed(columns);
      const asked = JSON.stringify({ columns: places });
      return this.#made({ call: "table_from_arrays", asked, bytes });
    });
  }

  /** What the tables of the page ask. No table has the number 0, which r8 refuses. */
  #asks: Asks = {
    columns: (table, { offset, count }) =>
      this.#called(async () => {
        const at = this.#tables.get(table) ?? 0;
        const numbers = [at, offset, count];
        return (await this.#answer<ColumnsDocument>({ name: "table_columns", numbers })).document;
      }),
    page: (table, rows, columns) =>
      this.#called(async () => {
        const range = [rows.offset, rows.count, columns.offset, columns.count];
        const at = this.#tables.get(table);
        // The answer of `page` to a lost output names a statement, which a table has not.
        if (at === undefined) await this.#answer({ name: "table_columns", numbers: [0, 0, 0] });
        const numbers = [at ?? 0, ...range];
        // The number of the answer is the worker's, which could name an output of the session.
        const { document } = await this.#answer<TableDocument>({ name: "page", numbers });
        const { output_id: _, ...page } = document;
        return page;
      }),
    make: (name, asked, table, bytes) =>
      this.#called(() => {
        const step = { call: name, asked: JSON.stringify(asked), bytes, of: this.#maker(table) };
        return this.#made(step, table);
      }),
    slice: ({ offset, count }, table) =>
      this.#called(() => {
        const step = { call: "slice" as const, numbers: [offset, count], of: this.#maker(table) };
        return this.#made(step, table);
      }),
    bindRows: (below, table) =>
      this.#called(() => {
        const [of, under] = [this.#maker(table), this.#maker(below)];
        return this.#made({ call: "bind_rows", of, below: under }, table, below);
      }),
    distributions: (asked, table) =>
      this.#called(async () => {
        const numbers = [this.#tables.get(table) ?? 0];
        const call = { name: "distributions" as const, text: JSON.stringify(asked), numbers };
        return (await this.#answer<DistributionsDocument>(call)).document;
      }),
    hash: (table, include) =>
      this.#called(async () => {
        const numbers = [this.#tables.get(table) ?? 0, include ? 1 : 0];
        return (await this.#answer<HashDocument>({ name: "hash", numbers })).document.hash;
      }),
    arrays: (names, table) =>
      this.#called(async () => {
        const at = this.#tables.get(table) ?? 0;
        const text = JSON.stringify(names);
        const { document, bytes } = await this.#answer<ArraysDocument>({
          name: "arrays",
          text,
          numbers: [at],
        });
        return arraysOf(document.n_rows, document.columns, bytes ?? new ArrayBuffer(0));
      }),
    write: (name, asked, table) =>
      this.#called(async () => {
        const numbers = [this.#tables.get(table) ?? 0];
        const text = JSON.stringify(asked);
        const { document } = await this.#answer<WrittenDocument>({ name, text, numbers });
        await this.#keep(asked.file);
        const beside = `${asked.file}.r8h`;
        if (asked.descriptor && (await this.#names()).includes(beside)) await this.#keep(beside);
        return document.messages;
      }),
    release: (table) =>
      this.#queued(async () => {
        const number = this.#tables.get(table);
        if (number === undefined) return;
        this.#tables.delete(table);
        this.#forget();
        await this.#asked({ ask: "call", name: "release", numbers: [number] });
      }),
  };

  async #names(): Promise<string[]> {
    return ((await this.#asked({ ask: "files" })) as StoredFile[]).map((f) => f.name);
  }

  /**
   * Keeps the content of a file that a call wrote, which a restart writes again. It takes the
   * place of the one kept before, unless a statement or a call since then can have read that.
   */
  async #keep(file: string): Promise<void> {
    const content = (await this.#asked({ ask: "read", name: file })) as Blob;
    this.#dropUnread(file);
    this.#journal.push({ file, content, isWritten: true });
  }

  /**
   * The last content kept of a file, where no step since then can have read it or written
   * another: a statement, a read, or the levels of a file, which are written beside it.
   */
  #unread(name: string): File | undefined {
    const isUse = (s: Step) => {
      if ("text" in s) return !s.of;
      if ("file" in s) return Boolean(s.levels) && `${s.file}.r8h` === name;
      return "call" in s && (s.call === "open" || s.call === "read");
    };
    const last = this.#journal.findLast((s) => ("file" in s && s.file === name) || isUse(s));
    return last && "file" in last && last.file === name ? last : undefined;
  }

  /** Lets the content go that no step of a restart reads. */
  #dropUnread(name: string): void {
    const unread = this.#unread(name);
    if (unread) this.#journal.splice(this.#journal.indexOf(unread), 1);
  }

  /** The statement at each place of r8's log, since the last `:reset`. */
  #log(): Statement[] {
    const from = this.#journal.findLastIndex((s) => "isReset" in s) + 1;
    return this.#journal.slice(from).flatMap((s) => ("text" in s ? Array<Statement>(s.places).fill(s) : []));
  }

  /** The call that made a table of the page. */
  #maker(table: Table): Call | undefined {
    return this.#journal.find((s): s is Call => "call" in s && s.table === table);
  }

  /** The table that a call makes, of the tables `from` that it reads. */
  async #made(step: Omit<Call, "table">, ...from: Table[]): Promise<Table> {
    const numbers = [...from.map((t) => this.#tables.get(t) ?? 0), ...(step.numbers ?? [])];
    const { call: name, asked: text, bytes } = step;
    const { document } = await this.#answer<TableMadeDocument>({ name, text, numbers, bytes });
    const table = new Table(this.#asks, document);
    this.#tables.set(table, document.table);
    this.#journal.push({ ...step, table });
    return table;
  }

  /** Takes out of the journal each call whose table is released, and which made no table that stays. */
  #forget(): void {
    const kept = new Set<Step>();
    for (const step of this.#journal.toReversed()) {
      if ("call" in step && !this.#tables.has(step.table) && !kept.has(step)) continue;
      kept.add(step);
      if ("of" in step && step.of) kept.add(step.of);
      if ("below" in step && step.below) kept.add(step.below);
    }
    this.#journal = this.#journal.filter((s) => kept.has(s));
  }

  /**
   * The document of a call over a table, with the bytes beside it. A refusal rejects, and so
   * does a stop. A call that ends r8 rejects once the session runs again, with its tables.
   */
  async #answer<T extends OutputDocument>(
    call: Omit<Question & { ask: "call" }, "ask">,
  ): Promise<{ document: T; bytes?: ArrayBuffer }> {
    let given: { document: OutputDocument; bytes?: ArrayBuffer } | undefined;
    const reply = await this.#stoppable({ ask: "call", ...call }, (document, bytes) => {
      given = { document, bytes };
    });
    if ("lost" in reply) {
      if (this.#isClosed) throw new Error(reply.lost);
      const isStopped = this.#isStopped;
      await this.#restart();
      if (isStopped) throw new InterruptedError();
      const why =
        "r8 stopped during this call, which may need more memory than a web page has, and started again.";
      throw new Error(`${why}\n  Suggestion: ask for fewer columns or rows`, { cause: reply.lost });
    }
    if (!given) throw new Error("failed" in reply ? reply.failed : `r8 gave no answer to ${call.name}`);
    const { document } = given;
    if (document.kind === "ended") throw new InterruptedError();
    if ("severity" in document && document.severity === "error") throw new R8Error(document);
    return given as { document: T; bytes?: ArrayBuffer };
  }

  #queued<T>(work: () => Promise<T>): Promise<T> {
    const next = this.#last.then(work);
    this.#last = next.catch(() => {});
    return next;
  }

  /** Queues a run or a call, in whose place `stopped` gives the answer where a stop comes first. */
  #stoppableTurn<T>(stopped: () => Promise<T>, work: () => Promise<T>): Promise<T> {
    const turn: Turn = { hasStarted: false, isStopped: false };
    this.#turns.push(turn);
    return this.#queued(async () => {
      turn.hasStarted = true;
      try {
        return await (turn.isStopped ? stopped() : work());
      } finally {
        this.#turns.shift();
      }
    });
  }

  /** Queues a call over a table, which `interrupt()` ends. */
  #called<T>(work: () => Promise<T>): Promise<T> {
    return this.#stoppableTurn(() => Promise.reject(new InterruptedError()), work);
  }

  async #open(): Promise<void> {
    if (this.#isClosed) throw new Error("the session is closed");
    const worker = this.#options.worker ?? new URL("worker.js", import.meta.url);
    this.#worker = new Worker(worker, { type: "module" });
    this.#worker.onmessage = ({ data }: MessageEvent<Answer>) => {
      if ("document" in data) this.#take(JSON.parse(data.document), data.bytes);
      else this.#reply?.(data);
    };
    this.#worker.onerror = (event) => this.#end(event.message || "the worker failed");
    await this.#asked({ ask: "start", flag: (this.#flag?.buffer as SharedArrayBuffer) ?? null });
  }

  /** Ends the worker, whose question gets no answer. */
  #end(reason: string): void {
    this.#worker?.terminate();
    this.#worker = undefined;
    this.#reply?.({ lost: reason });
  }

  #ask(question: Question, take: Take = () => {}): Promise<Reply> {
    const worker = this.#worker;
    if (!worker) return Promise.resolve({ lost: "the worker has ended" });
    if (this.#flag) Atomics.store(this.#flag, 0, 0);
    this.#take = take;
    return new Promise((resolve) => {
      this.#reply = (reply) => {
        this.#reply = undefined;
        this.#take = () => {};
        resolve(reply);
      };
      worker.postMessage(question);
    });
  }

  /** The answer to a question that starts no statement. */
  async #asked(question: Question): Promise<Blob | StoredFile[] | null> {
    const reply = await this.#ask(question);
    if ("done" in reply) return reply.done;
    throw new Error("lost" in reply ? reply.lost : reply.failed);
  }

  /** The one document that the exported function `name` gives. */
  async #document<T extends OutputDocument>(
    name: FunctionName,
    text?: string,
    ...numbers: number[]
  ): Promise<T> {
    let given: OutputDocument | undefined;
    const question: Question = { ask: "call", name, text, numbers };
    let reply = await this.#ask(question, (document) => (given = document));
    if ("lost" in reply && !this.#isClosed) {
      await this.#restart();
      reply = await this.#ask(question, (document) => (given = document));
    }
    if (given) return given as T;
    throw new Error("lost" in reply ? reply.lost : `r8 gave no document for ${name}`);
  }

  #running(text: string, given: ArgumentTexts | undefined, take: Take): Promise<Reply> {
    if (!given) return this.#stoppable({ ask: "call", name: "run", text }, take);
    const asked = [text, ...Object.entries(given).flat()].join("\0");
    return this.#stoppable({ ask: "call", name: "run_with_arguments", text: asked }, take);
  }

  /** The answer to a question that `interrupt()` ends. */
  async #stoppable(question: Question, take: Take): Promise<Reply> {
    this.#isStopped = false;
    this.#isRunning = true;
    const reply = await this.#ask(question, take);
    this.#isRunning = false;
    return reply;
  }

  /**
   * Starts r8 in a new worker, takes the steps of the journal there again, and gives the
   * names whose values are lost.
   *
   * A statement that writes a file runs again as well: the files of a worker end with it,
   * and the same statements write the same bytes. A step that fails leaves the journal
   * with every statement that read what it made, which would otherwise read an earlier
   * value of the name. One that ends r8 again leaves it before r8 starts once more, and a
   * stop leaves out the statement that runs and those after it. A name whose latest value is
   * lost is removed, also where an earlier statement gave it a value. A call that made a table
   * of the page is taken again in its place among the statements.
   *
   * The statements before a `:reset` run again as well: they made the tables that the page
   * still shows or holds, and the files that later statements read.
   */
  async #restart(): Promise<string[]> {
    this.#options.onRestoring?.();
    const shown = new Set(this.#outputs.keys());
    const held = new Set(this.#tables.keys());
    // The worker's number of the table of each call.
    const made = new Map<Call, number>();
    const dropped = new Set<Step>();
    let isWhole = false;
    while (!isWhole) {
      isWhole = true;
      this.#worker?.terminate();
      this.#outputs.clear();
      this.#tables.clear();
      this.#viewers.clear();
      made.clear();
      await this.#open();
      for (const step of this.#journal) {
        if (dropped.has(step)) continue;
        const reads =
          "text" in step
            ? [step.of, ...step.reads]
            : "call" in step
              ? [step.of, step.below, step.reads]
              : [];
        if (reads.some((s) => s && dropped.has(s))) {
          dropped.add(step);
          continue;
        }
        const state = await ("call" in step
          ? this.#callAgain(step, made)
          : "of" in step && step.of
            ? this.#bindAgain(step, made.get(step.of))
            : this.#again(step, shown));
        if (state === "done") continue;
        dropped.add(step);
        if (("text" in step || "call" in step) && this.#isStopped) {
          const after = this.#journal.slice(this.#journal.indexOf(step));
          for (const s of after) if ("text" in s || "call" in s) dropped.add(s);
        }
        if (state === "lost") {
          isWhole = false;
          break;
        }
      }
    }
    // The last statement that bound or removed a name decides what it holds.
    const last = new Map<string, Statement>();
    for (const s of this.#log()) for (const name of [...s.names, ...removedBy(s)]) last.set(name, s);
    const absent = [...last].filter(([, s]) => dropped.has(s));
    const lost = absent.flatMap(([name, s]) => (s.names.length ? [name] : []));
    this.#journal = this.#journal.filter((s) => !dropped.has(s));
    for (const [{ table }, number] of made) {
      if (held.has(table)) this.#tables.set(table, number);
      else await this.#ask({ ask: "call", name: "release", numbers: [number] });
    }
    this.#forget();
    for (const [removed] of absent) {
      await this.#ask({ ask: "call", name: "remove", text: removed });
      this.#journal.push({ removed });
    }
    if (this.#plots) await this.#ask({ ask: "call", name: "run", text: this.#plots });
    this.#options.onRestored?.(
      [...dropped].flatMap((s) => ("text" in s ? [s.text] : "file" in s ? [s.file] : [])),
    );
    return lost;
  }

  /** Makes the table of a call again, whose number `made` takes. */
  async #callAgain(step: Call, made: Map<Call, number>): Promise<"done" | "failed" | "lost"> {
    const { call: name, asked: text, bytes, of, below } = step;
    let number: number | undefined;
    const from = [of, below].flatMap((call) => (call ? [made.get(call) ?? 0] : []));
    const numbers = [...from, ...(step.numbers ?? [])];
    const reply = await this.#stoppable({ ask: "call", name, text, numbers, bytes }, (document) => {
      if (document.kind === "table_made") number = document.table;
    });
    if ("lost" in reply) return "lost";
    if (number === undefined) return "failed";
    made.set(step, number);
    return "done";
  }

  /** Gives the name of a step its table again, which the worker keeps under `number`. */
  async #bindAgain({ text }: Statement, number = 0): Promise<"done" | "failed" | "lost"> {
    let isBound = false;
    const question: Question = { ask: "call", name: "bind", text, numbers: [number] };
    const reply = await this.#stoppable(question, ({ kind }) => (isBound = kind === "binding"));
    if ("lost" in reply) return "lost";
    return isBound ? "done" : "failed";
  }

  /** Takes a step again. The outputs of a statement keep their numbers. */
  async #again(step: Exclude<Step, Call>, shown: Set<number>): Promise<"done" | "failed" | "lost"> {
    if ("file" in step) {
      const refused = await this.#write(step);
      if (!refused) return "done";
      if ("lost" in refused) return "lost";
      // An earlier file of the name would be read in place of this one.
      await this.#ask({ ask: "remove", name: step.file });
      return "failed";
    }
    if ("removed" in step) {
      const reply = await this.#ask({ ask: "call", name: "remove", text: step.removed });
      return "lost" in reply ? "lost" : "done";
    }
    if ("removedFile" in step) {
      const reply = await this.#ask({ ask: "remove", name: step.removedFile });
      return "lost" in reply ? "lost" : "done";
    }
    if ("isReset" in step) {
      // r8 refuses the first of two where a statement is not saved, and the second resets.
      for (const text of [":reset", ":reset"]) {
        const reply = await this.#ask({ ask: "call", name: "run", text });
        if ("lost" in reply) return "lost";
      }
      return "done";
    }
    let state = "failed";
    const given: number[] = [];
    const reply = await this.#running(step.text, step.given, (document) => {
      if (document.kind === "table") given.push(document.output_id);
      if (document.kind === "ended") state = document.state;
    });
    if ("lost" in reply) return "lost";
    if (state !== "value") return "failed";
    for (const [i, number] of given.entries()) {
      const output = step.outputs[i];
      if (output !== undefined && shown.has(output)) this.#outputs.set(output, number);
      else await this.#ask({ ask: "call", name: "release", numbers: [number] });
    }
    return "done";
  }
}

/** The text of the lines of a message. */
const textOf = (lines: Span[][]) =>
  lines.map((line) => line.map(([text]) => text).join("")).join("\n");

/**
 * The names that a statement `remove(labs, high)` took out, which are those that it read, and of the
 * arguments of a block `args` those that it states.
 */
const removedBy = ({ text, reads }: Statement) => {
  if (!/^\s*remove\s*\(/.test(text)) return [];
  const words: string[] = text.match(/[\p{L}\p{N}_]+/gu) ?? [];
  return reads.flatMap(({ names }) => (names.length > 1 ? names.filter((n) => words.includes(n)) : names));
};

/** The part `at` of `text`. */
function part(text: string, at: Range): string {
  const starts = [0, ...Array.from(text.matchAll(/\r\n|\r|\n/g), (m) => m.index + m[0].length)];
  const offset = (place: Place) => (starts[place.line] ?? text.length) + place.character;
  return text.slice(offset(at.start), offset(at.end));
}
