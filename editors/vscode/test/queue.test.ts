import assert from "node:assert/strict";
import { test } from "node:test";
import { Queue } from "../src/queue.ts";

test("texts wait for the prompt of a new terminal, and stay in their order", (t) => {
  t.mock.timers.enable({ apis: ["setTimeout"] });
  const written: string[] = [];
  const queue = new Queue<string>((terminal, text) => written.push(`${terminal}: ${text}`), 100);
  queue.send("open", "a");
  assert.deepEqual(written.splice(0), ["open: a"]);

  queue.hold("new");
  queue.send("new", "b");
  queue.send("open", "c");
  queue.send("new", "d");
  assert.deepEqual(written.splice(0), ["open: c"]);
  queue.release("new");
  queue.send("new", "e");
  // Neither the limit nor a second sign writes a text again.
  t.mock.timers.tick(200);
  queue.release("new");
  assert.deepEqual(written.splice(0), ["new: bd", "new: e"]);

  // An r8 that tells nothing gets the text after the limit.
  queue.hold("silent");
  queue.send("silent", "f");
  t.mock.timers.tick(99);
  assert.deepEqual(written, []);
  t.mock.timers.tick(1);
  assert.deepEqual(written.splice(0), ["silent: f"]);

  // A terminal that closes takes its texts with it.
  queue.hold("closed");
  queue.send("closed", "g");
  queue.drop("closed");
  t.mock.timers.tick(200);
  assert.deepEqual(written, []);
});
