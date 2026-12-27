/**
 * The files that a page gives, read where they are.
 *
 * A read of some columns takes their bytes alone from the disk (`place()`). A read of a
 * whole file takes a copy of it for its time (`copyDuring()`): part by part, WebKit needs
 * more time and more memory for it.
 */

/** Emscripten's node of a file in memory, as far as this module uses it. */
type Node = {
  usedBytes: number;
  stream_ops: Operations;
};
type Stream = { node: Node };
type Operations = {
  read(s: Stream, into: Uint8Array, at: number, length: number, from: number): number;
  open?(s: Stream): void;
  dup?(s: Stream): void;
  close?(s: Stream): void;
};
export type Files = {
  createFile(folder: string, name: string, options: object, reads: boolean, writes: boolean): Node;
  lookupPath(path: string): { node: Node };
  ErrnoError: new (code: number) => Error;
};

/** The reader of a worker, which the library of a page's types leaves out. */
declare const FileReaderSync: new () => { readAsArrayBuffer(content: Blob): ArrayBuffer };

/** A file read where it is, and the copy of it that a call holds. */
type Placed = { content: Blob; copy?: Uint8Array<ArrayBuffer> };

const placed = new WeakMap<Node, Placed>();

/** The bytes that a small read takes from the disk, for the reads near it. */
const BLOCK = 256 << 10;

/**
 * The blocks kept, 32 MB: a Parquet file is read column by column, each from every group of
 * rows, so that the reads go forward at as many places as it has groups.
 */
const KEPT = 128;

/**
 * The bytes that a long read takes at a time, so that no read asks for a buffer of GBs, and
 * the most that small reads which go forward take.
 */
const PART = 8 << 20;

/** Emscripten's code of a file that changed after it was opened, `ESTALE`. */
const ESTALE = 72;

/** Whether this worker reads a part of a blob while r8 waits for it. */
export const readsInPlace = typeof FileReaderSync !== "undefined";

/**
 * Puts `content` into `folder` under `name`, of which r8 reads the parts it asks for and
 * writes none: another file can take the name. A read fails with `ESTALE` where the file
 * behind `content` changed after the page took it.
 */
export function place(files: Files, folder: string, name: string, content: Blob): void {
  const { size } = content;
  const node = files.createFile(folder, name, {}, true, false);
  const reader = new FileReaderSync();
  const bytes = (start: number, end: number): Uint8Array<ArrayBuffer> => {
    try {
      return new Uint8Array(reader.readAsArrayBuffer(content.slice(start, end)));
    } catch {
      throw new files.ErrnoError(ESTALE);
    }
  };
  const file: Placed = { content };
  placed.set(node, file);
  // Where the last small read of the disk ended, and the bytes that it took.
  let after = -1;
  let taken = BLOCK;
  const blocks = new Map<number, Uint8Array<ArrayBuffer>>();
  const block = (first: number): Uint8Array<ArrayBuffer> => {
    let kept = blocks.get(first);
    if (!kept) {
      taken = first === after ? Math.min(2 * taken, PART) : BLOCK;
      after = first + taken;
      const run = bytes(first, Math.min(after, size));
      kept = run.subarray(0, BLOCK);
      for (let at = BLOCK; at < run.length; at += BLOCK) {
        blocks.set(first + at, run.subarray(at, at + BLOCK));
      }
    }
    // The last one used is the last of the map.
    blocks.delete(first);
    blocks.set(first, kept);
    for (const oldest of blocks.keys()) {
      if (blocks.size <= KEPT) break;
      blocks.delete(oldest);
    }
    return kept;
  };
  let handles = 0;
  node.usedBytes = size;
  node.stream_ops = {
    ...node.stream_ops,
    read(_, into, at, length, from) {
      const end = Math.min(from + length, size);
      if (from >= end) return 0;
      if (file.copy) into.set(file.copy.subarray(from, end), at);
      else if (end - from < BLOCK) {
        for (let next = from; next < end; ) {
          const first = next - (next % BLOCK);
          const part = block(first).subarray(next - first, end - first);
          into.set(part, at + next - from);
          next += part.length;
        }
      } else {
        for (let start = from; start < end; start += PART) {
          into.set(bytes(start, Math.min(start + PART, end)), at + start - from);
        }
      }
      return end - from;
    },
    open: () => void handles++,
    dup: () => void handles++,
    close() {
      handles -= 1;
      if (handles === 0) blocks.clear();
    },
  };
}

/**
 * Runs `call`, which reads the files at `paths` whole, while each of them that is read
 * where it is has a copy in memory. The copies go as the call ends, however it ends.
 */
export async function copyDuring(files: Files, paths: Iterable<string>, call: () => void): Promise<void> {
  const copied = new Set<Placed>();
  try {
    for (const path of paths) {
      const file = placedAt(files, path);
      if (!file || copied.has(file)) continue;
      copied.add(file);
      // A file that changed gives no copy, and the read of r8 states it.
      const copy = await file.content.arrayBuffer().catch(() => undefined);
      if (copy) file.copy = new Uint8Array(copy);
    }
    call();
  } finally {
    for (const file of copied) file.copy = undefined;
  }
}

function placedAt(files: Files, path: string): Placed | undefined {
  try {
    return placed.get(files.lookupPath(path).node);
  } catch {
    return undefined;
  }
}
