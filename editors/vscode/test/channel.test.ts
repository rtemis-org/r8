import assert from "node:assert/strict";
import { chmodSync, rmSync, statSync } from "node:fs";
import * as net from "node:net";
import * as path from "node:path";
import { test } from "node:test";
import type { MessageConnection } from "vscode-jsonrpc/node";
import { type Hello, Listener } from "../src/listener.ts";
import { Inputs } from "../src/results.ts";

const text = (method: string, params: object) => {
  const body = JSON.stringify({ jsonrpc: "2.0", method, params });
  return `Content-Length: ${Buffer.byteLength(body)}\r\n\r\n${body}`;
};
const hello = (secret: string) => text("r8/hello", { secret, version: "0.8.0", process: 7 });

test("an input typed by hand gives its names, and one that began before the window has no text", () => {
  const inputs = new Inputs();
  assert.equal(inputs.isRunning, false);
  const statement = { state: "value", text: "1", messages: [], name: "a", log_index: 0, reads: [], lines: [0, 0] };
  inputs.take("r8/statement", { input: 4, ...statement } as never);
  assert.equal(inputs.isRunning, true);
  inputs.take("r8/ready", { input: 4 });
  assert.equal(inputs.isRunning, false);
  inputs.take("r8/input", { input: 5, text: "b = @a" } as never);
  assert.equal(inputs.isRunning, true);
  const changed = inputs.take("r8/statement", { input: 5, ...statement, name: "b", reads: [0] } as never);
  assert.equal(inputs.take("r8/other", { input: 5 }), undefined);
  assert.deepEqual(inputs.all[0], { number: 4, statements: [statement], hasEnded: true });
  assert.equal(changed, inputs.all[1]);
  assert.deepEqual([changed?.text, changed?.statements[0]?.name, changed?.hasEnded], ["b = @a", "b", false]);
});

test("a program with a secret is heard, and any other one is closed", { timeout: 5000 }, async () => {
  const heard: [Hello, string][] = [];
  let next = () => {};
  let asked: (connection: MessageConnection) => void = () => {};
  const listener = new Listener((from, method) => {
    heard.push([from, method]);
    next();
  }, (_, connection) => asked(connection));
  listener.secrets.add("known");
  const address = await listener.listen();
  if (process.platform !== "win32") {
    assert.equal(statSync(path.dirname(address)).mode & 0o777, 0o700);
  }
  for (const first of [hello("guessed"), text("r8/input", { input: 1 })]) {
    const socket = net.connect(address);
    socket.write(first + text("r8/ready", { input: 1 }));
    await new Promise((resolve) => socket.on("close", resolve).on("error", () => {}));
  }
  assert.equal(heard.length, 0);
  const socket = net.connect(address);
  const told = new Promise<void>((resolve) => (next = resolve));
  socket.write(hello("known") + text("r8/ready", { input: 1 }));
  await told;
  assert.deepEqual([heard[0]?.[0].process, heard[0]?.[1]], [7, "r8/ready"]);
  // An r8 that answers is asked over its own connection.
  const answered = new Promise<unknown>((resolve) => {
    asked = (connection) => resolve(connection.sendRequest("r8/values", {}));
  });
  const second = net.connect(address);
  second.on("data", (data) => {
    if (String(data).includes("r8/values")) {
      const body = JSON.stringify({ jsonrpc: "2.0", id: 0, result: { input: 1 } });
      second.write(`Content-Length: ${body.length}\r\n\r\n${body}`);
    }
  });
  second.write(text("r8/hello", { secret: "known", version: "0.8.0", process: 7, answers: true }));
  assert.deepEqual(await answered, { input: 1 });
  listener.close();

  // A window that is loaded again takes its address again, and another window does not.
  const again = new Listener(() => {}, () => {});
  assert.equal(await again.listen(address), address);
  const other = new Listener(() => {}, () => {});
  const another = await other.listen(address);
  assert.notEqual(another, address);
  again.close();
  other.close();
  // A folder that others enter is left, since one of them could listen there.
  if (process.platform !== "win32") {
    chmodSync(path.dirname(address), 0o777);
    const third = new Listener(() => {}, () => {});
    const own = await third.listen(address);
    assert.notEqual(own, address);
    third.close();
    rmSync(path.dirname(own), { recursive: true });
  }
  for (const each of process.platform === "win32" ? [] : [address, another]) {
    rmSync(path.dirname(each), { recursive: true });
  }
});
