import assert from "node:assert/strict";
import { test } from "node:test";
import { LONGEST, Queue } from "../src/queue.ts";

test("each text waits for the prompt before it, and all stay in their order", (t) => {
  t.mock.timers.enable({ apis: ["setTimeout"] });
  const written: string[] = [];
  const queue = new Queue<string>((terminal, text) => written.push(`${terminal}: ${text}`));
  const wrote = (...texts: string[]) => assert.deepEqual(written.splice(0), texts);

  queue.hold("new", LONGEST.start);
  queue.send("new", "a");
  queue.send("open", "b");
  queue.send("new", "c");
  wrote("open: b");
  queue.release("new");
  wrote("new: a");
  // The statement `a` runs, and `c` waits for its end.
  queue.hold("new", LONGEST.run);
  t.mock.timers.tick(LONGEST.sign);
  queue.send("new", "d");
  wrote();
  queue.release("new");
  wrote("new: c");
  queue.release("new");
  wrote("new: d");
  queue.release("new");
  t.mock.timers.tick(LONGEST.run);
  wrote();

  // An r8 that tells nothing gets each text after a limit.
  queue.hold("silent", LONGEST.start);
  queue.send("silent", "e");
  queue.send("silent", "f");
  t.mock.timers.tick(LONGEST.start - 1);
  wrote();
  t.mock.timers.tick(1);
  wrote("silent: e");
  t.mock.timers.tick(LONGEST.sign);
  wrote("silent: f");

  // A terminal that closes takes its texts with it.
  queue.hold("closed", LONGEST.start);
  queue.send("closed", "g");
  assert.deepEqual(queue.drop("closed"), ["g"]);
  t.mock.timers.tick(LONGEST.start);
  wrote();
});
