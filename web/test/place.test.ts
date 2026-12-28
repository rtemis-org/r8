/** The files that r8 reads where they are, over a worker's reader that counts its reads. */

import assert from "node:assert/strict";
import { beforeEach, test } from "node:test";
import { type Files, copyDuring, place } from "../src/place.ts";

const SIZE = 3 << 20;
const END = 64 << 10;
let content = new Uint8Array(SIZE).map((_, i) => i % 251);

/** The bytes of each read of the disk but those that compare its ends, and the number of copies. */
let reads: number[] = [];
let copies = 0;

/** The part of a file that the reader of a worker reads at once. */
type Part = { start: number; end: number };

Object.assign(globalThis, {
  FileReaderSync: class {
    readAsArrayBuffer({ start, end }: Part): ArrayBuffer {
      if (end - start !== END) reads.push(end - start);
      return content.slice(start, end).buffer;
    }
  },
});

type Node = ReturnType<Files["createFile"]>;
const files = {
  nodes: new Map<string, Node>(),
  createFile(folder: string, name: string) {
    const node = { usedBytes: 0, mtime: 0, ctime: 0, stream_ops: { read: () => 0 } };
    this.nodes.set(`${folder}/${name}`, node);
    return node;
  },
  lookupPath(path: string) {
    const node = this.nodes.get(path);
    if (!node) throw new Error("no such file");
    return { node };
  },
  ErrnoError: Error as unknown as Files["ErrnoError"],
};

/** Reads `length` bytes from `from` on, and checks them. */
function read(from: number, length: number): void {
  const node = files.nodes.get("/files/a") as Node;
  const into = new Uint8Array(length);
  assert.equal(node.stream_ops.read({ node }, into, 0, length, from), length);
  assert.ok(into.every((byte, i) => byte === (from + i) % 251));
}

beforeEach(() => {
  content = new Uint8Array(SIZE).map((_, i) => i % 251);
  const blob = {
    size: SIZE,
    slice: (start: number, end: number) => ({ start, end }),
    arrayBuffer: async () => {
      copies++;
      return content.slice().buffer;
    },
  };
  place(files, "/files", "a", blob as unknown as Blob);
  reads = [];
  copies = 0;
});

test("small reads that go forward take more at a time, and a read elsewhere one block", () => {
  for (let at = 0; at < SIZE; at += 8192) read(at, 8192);
  assert.deepEqual(
    reads.map((bytes) => bytes >> 10),
    [256, 512, 1024, 1280],
  );
  read(8192, 100);
  assert.equal(reads.length, 4);
});

test("a call that reads a file whole and by parts copies it once, and leaves no copy", async () => {
  await copyDuring(files, ["/files/a", "/files/none", "/files/a"], () => {
    read(0, SIZE);
    read(SIZE - 8, 8);
  });
  assert.deepEqual([copies, reads.length], [1, 0]);
  read(0, 8);
  assert.equal(reads.length, 1);
});

test("a call that fails leaves no copy", async () => {
  const failed = copyDuring(files, ["/files/a"], () => {
    read(0, 8);
    throw new Error("the module ended");
  });
  await assert.rejects(failed, /the module ended/);
  assert.equal(reads.length, 0);
  read(0, 8);
  assert.equal(reads.length, 1);
});

test("a file that changed is refused where the browser reads it as it stands", async () => {
  const changes: [string, () => void][] = [
    ["shorter", () => void (content = content.slice(0, 100))],
    ["another start", () => void (content[5] = 255)],
    ["another end", () => void (content[SIZE - 5] = 255)],
  ];
  const node = files.nodes.get("/files/a") as Node;
  for (const [what, change] of changes) {
    const { stream_ops: at } = node;
    at.open?.({ node });
    read(0, 8);
    at.close?.({ node });
    const kept = content.slice();
    change();
    at.open?.({ node });
    assert.throws(() => read(SIZE / 2, 8), Error, what);
    await copyDuring(files, ["/files/a"], () => assert.throws(() => read(0, SIZE), Error, what));
    at.close?.({ node });
    content = kept;
  }
});

test("a file states its own time, and a change that is never past", () => {
  const lastModified = Date.UTC(2026, 0, 2);
  place(files, "/files", "b", new File(["ACGT"], "b", { lastModified }));
  const node = files.nodes.get("/files/b") as Node;
  assert.equal(node.mtime, lastModified);
  assert.ok(new Date(node.ctime).getTime() > Date.now() + 1e12);
});
