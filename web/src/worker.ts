/** The worker that holds the module of r8, and answers one question after another. */

import { type Files, copyDuring, place, readsInPlace } from "./place.ts";
import type { Answer, Question, StoredFile } from "./protocol.ts";

/** The module that Emscripten writes, as far as this worker uses it. */
type Module = {
  FS: Files & {
    mkdir(path: string): void;
    chdir(path: string): void;
    readdir(path: string): string[];
    stat(path: string): { mode: number; size: number };
    isFile(mode: number): boolean;
    readFile(path: string): Uint8Array<ArrayBuffer>;
    unlink(path: string): void;
    rename(from: string, to: string): void;
    writeFile(path: string, content: Uint8Array, options: { canOwn: boolean }): void;
  };
  lengthBytesUTF8(text: string): number;
  stringToNewUTF8(text: string): number;
  _free(pointer: number): void;
  [exported: `_r8_${string}`]: (...numbers: number[]) => void;
};

/** The folder of the page's files, which a statement names without a folder. */
const FOLDER = "/files";

let module: Module;

/** The bytes of the arrays of the call that runs, which go with its document. */
let taken: Uint8Array<ArrayBuffer> | undefined;

/** The bytes of the arrays that the page gives the call that runs. */
let given = new Uint8Array();

/** Takes the text that the module sends, in place of the page. */
let hear: ((text: string) => void) | undefined;

const tell = (answer: Answer) => postMessage(answer);

async function start(flag: SharedArrayBuffer | null): Promise<void> {
  const script = new URL("r8-web.mjs", import.meta.url).href;
  const { default: create } = await import(script);
  module = await create({
    stop: flag && new Int32Array(flag),
    send: (document: string) => {
      if (hear) return hear(document);
      const bytes = taken?.buffer;
      taken = undefined;
      const answer: Answer = { document, bytes };
      postMessage(answer, { transfer: bytes ? [bytes] : [] });
    },
    take: (bytes: Uint8Array, at: number, total: number) => {
      taken ??= new Uint8Array(total);
      taken.set(bytes, at);
    },
    give: (bytes: Uint8Array, at: number) => {
      bytes.set(given.subarray(at, at + bytes.length));
    },
  });
  module.FS.mkdir(FOLDER);
  module.FS.chdir(FOLDER);
}

function call(name: string, text: string | undefined, numbers: number[]): void {
  const run = module[`_r8_${name}`];
  if (!run) throw new Error(`the module has no function ${name}`);
  if (text === undefined) return run(...numbers);
  const pointer = module.stringToNewUTF8(text);
  run(pointer, module.lengthBytesUTF8(text), ...numbers);
  module._free(pointer);
}

/** The files that a call reads whole, as far as its text names them. */
function wholeFiles({ name, text }: Question & { ask: "call" }): string[] {
  if (text === undefined || !readsInPlace) return [];
  if (name === "read") return [text];
  if (name === "run_with_arguments") [text = ""] = text.split("\0");
  else if (name !== "run" && name !== "open") return [];
  let names = "";
  hear = (text) => {
    names = text;
  };
  try {
    call("whole_files", text, [name === "open" ? 1 : 0]);
  } finally {
    hear = undefined;
  }
  return names.split("\0").filter((name) => name !== "");
}

function files(): StoredFile[] {
  const { FS } = module;
  const all = FS.readdir(FOLDER).map((name) => ({ name, ...FS.stat(`${FOLDER}/${name}`) }));
  return all.filter((f) => FS.isFile(f.mode)).map(({ name, size }) => ({ name, size }));
}

async function answer(question: Question): Promise<Blob | StoredFile[] | null> {
  switch (question.ask) {
    case "start":
      await start(question.flag);
      return null;
    case "write": {
      const { name, content } = question;
      if (readsInPlace) {
        if (files().some((file) => file.name === name)) module.FS.unlink(`${FOLDER}/${name}`);
        place(module.FS, FOLDER, name, content);
      } else {
        const bytes = new Uint8Array(await content.arrayBuffer());
        module.FS.writeFile(`${FOLDER}/${name}`, bytes, { canOwn: true });
      }
      return null;
    }
    case "read":
      return new Blob([module.FS.readFile(`${FOLDER}/${question.name}`)]);
    case "remove":
      module.FS.unlink(`${FOLDER}/${question.name}`);
      return null;
    case "rename":
      module.FS.rename(`${FOLDER}/${question.from}`, `${FOLDER}/${question.to}`);
      return null;
    case "files":
      return files();
    case "call":
      if (question.bytes) given = new Uint8Array(await question.bytes.arrayBuffer());
      try {
        await copyDuring(module.FS, wholeFiles(question), () =>
          call(question.name, question.text, question.numbers ?? []),
        );
      } finally {
        given = new Uint8Array();
      }
      return null;
  }
}

onmessage = async ({ data }: MessageEvent<Question>) => {
  try {
    tell({ done: await answer(data) });
  } catch (error) {
    // r8 catches its own faults, so an exception of a call is one of the module: its
    // memory is full, or its stack.
    tell(data.ask === "call" ? { lost: String(error) } : { failed: String(error) });
  }
};
