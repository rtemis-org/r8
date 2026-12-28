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
  mtime: number;
  ctime: number;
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

/**
 * A file read where it is, its first and last bytes as the page gave it, and the copy of it
 * that a call holds, read from its start up to `copyRead`. A file that had changed by then
 * has no first and last bytes.
 */
type Placed = { content: Blob; ends?: Uint8Array[]; copy?: Uint8Array<ArrayBuffer>; copyRead: number };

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

/** The bytes at each end of a file that tell whether it changed. */
const END = 64 << 10;

/** Emscripten's code of a file that changed after it was opened, `ESTALE`. */
const ESTALE = 72;

/** The last time that JavaScript holds, in milliseconds from 1970. */
const LAST_TIME = 8.64e15;

/** Whether this worker reads a part of a blob while r8 waits for it. */
export const readsInPlace = typeof FileReaderSync !== "undefined";

/**
 * Puts `content` into `folder` under `name`, of which r8 reads the parts it asks for and
 * writes none: another file can take the name. A read fails with `ESTALE` where the file
 * behind `content` changed after the page took it.
 *
 * Chromium refuses to read a file that changed. Firefox gives the bytes that the file has,
 * fewer than asked where it became shorter. WebKit compares its time in whole seconds, and
 * gives as many bytes as asked of a file that became shorter within its second, with NUL
 * after its end. So a read of fewer bytes than asked is refused, and the first read after
 * each opening compares both ends of the file. A change between them that keeps the size is
 * read as it stands, as r8 reads a file outside the browser. A file that became shorter in
 * WebKit's second, before this call, has the same ends at both times: r8 refuses it by its
 * first NUL.
 *
 * r8 keeps the hash of a file by its times, and keeps none of a file whose change is recent.
 * No browser tells a page the times of a file on the disk, so the node states a change at the
 * last time there is: each `File()` reads the contents, and none gives an earlier hash.
 */
export function place(files: Files, folder: string, name: string, content: Blob): void {
  const { size } = content;
  const node = files.createFile(folder, name, {}, true, false);
  const reader = new FileReaderSync();
  const bytes = (start: number, end: number): Uint8Array<ArrayBuffer> => {
    let read: ArrayBuffer | undefined;
    try {
      read = reader.readAsArrayBuffer(content.slice(start, end));
    } catch {}
    if (read?.byteLength !== end - start) throw new files.ErrnoError(ESTALE);
    return new Uint8Array(read);
  };
  const file: Placed = { content, copyRead: 0 };
  try {
    file.ends = endsOf(size, bytes);
  } catch {}
  placed.set(node, file);
  let isCompared = false;
  const compare = (): void => {
    if (!isCompared && !hasEnds(file, bytes)) throw new files.ErrnoError(ESTALE);
    isCompared = true;
  };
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
      // A block is a copy, since a part of a run would hold the whole run in memory.
      kept = run.length > BLOCK ? run.slice(0, BLOCK) : run;
      for (let at = BLOCK; at < run.length; at += BLOCK) {
        blocks.set(first + at, run.slice(at, at + BLOCK));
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
  if (content instanceof File) node.mtime = content.lastModified;
  node.ctime = LAST_TIME;
  node.stream_ops = {
    ...node.stream_ops,
    read(_, into, at, length, from) {
      const end = Math.min(from + length, size);
      if (from >= end) return 0;
      if (file.copy) {
        into.set(file.copy.subarray(from, end), at);
        if (from <= file.copyRead) file.copyRead = Math.max(end, file.copyRead);
        if (file.copyRead === size) dropCopy(file);
        return end - from;
      }
      compare();
      if (end - from < BLOCK) {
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
      if (handles > 0) return;
      blocks.clear();
      isCompared = false;
    },
  };
}

/**
 * Runs `call`, which reads the files at `paths` whole, while each of them that is read
 * where it is has a copy in memory. A copy goes once every byte of it is read from the first
 * to the last, as r8 reads a CSV file, whose text it then holds itself: a later read takes the
 * file from the disk. A Parquet file, which is read from its end and then by columns, keeps
 * its copy. The other copies go as the call ends, however it ends.
 */
export async function copyDuring(files: Files, paths: Iterable<string>, call: () => void): Promise<void> {
  const copied = new Set<Placed>();
  try {
    for (const path of paths) {
      const file = placedAt(files, path);
      if (!file || copied.has(file)) continue;
      copied.add(file);
      // A file that changed gives no copy, and the read of r8 states it.
      const whole = await wholeOf(file.content).catch(() => undefined);
      if (whole && hasEnds(file, (start, end) => whole.subarray(start, end))) file.copy = whole;
    }
    call();
  } finally {
    for (const file of copied) dropCopy(file);
  }
}

/**
 * The bytes of `content`, or `undefined` where the file has another size. The memory is one
 * that a transfer frees: Chromium holds that of `Blob.arrayBuffer()` until a collection.
 */
async function wholeOf(content: Blob): Promise<Uint8Array<ArrayBuffer> | undefined> {
  const whole = new Uint8Array(content.size);
  let end = 0;
  for (const reader = content.stream().getReader(); ; ) {
    const { done, value } = await reader.read();
    if (done) return end === whole.length ? whole : undefined;
    // A longer file ends the copy, since the part does not fit.
    whole.set(value, end);
    end += value.length;
  }
}

/** Gives the memory of a copy back at once: a collection waits for the call to end. */
function dropCopy(file: Placed): void {
  file.copy?.buffer.transfer?.(0);
  file.copy = undefined;
  file.copyRead = 0;
}

type Bytes = (start: number, end: number) => Uint8Array;

/** The first and the last bytes of a file of `size` bytes, which `bytes` reads. */
function endsOf(size: number, bytes: Bytes): Uint8Array[] {
  return [bytes(0, Math.min(END, size)), bytes(Math.max(0, size - END), size)];
}

/** Whether `bytes` gives the ends that `file` had as the page gave it. */
function hasEnds({ content, ends }: Placed, bytes: Bytes): boolean {
  if (!ends) return false;
  return endsOf(content.size, bytes).every((end, i) => end.every((byte, at) => byte === ends[i]?.[at]));
}

function placedAt(files: Files, path: string): Placed | undefined {
  try {
    return placed.get(files.lookupPath(path).node);
  } catch {
    return undefined;
  }
}
