import assert from "node:assert/strict";
import { test } from "node:test";
import { type Open, ServerControl, type ServerState } from "../src/server/control.ts";

const RUNNING: ServerState = { kind: "running", version: "0.8.0", program: "/bin/r8" };

/** A control over servers that start or fail as `plan` says, and what became of them. */
function controlled(...plan: (string | undefined)[]) {
  const told: string[] = [];
  const tells: ((state: ServerState) => void)[] = [];
  let count = 0;
  const open: Open<number> = async (tell) => {
    const fault = plan.shift();
    await new Promise(setImmediate);
    if (fault !== undefined) {
      if (fault === "thrown") throw new Error(fault);
      return { reason: fault };
    }
    tells.push(tell);
    count += 1;
    const client = count;
    return { client, state: RUNNING, close: async () => void told.push(`closed ${client}`) };
  };
  const control = new ServerControl(open, (state) => told.push(state.kind));
  return { control, tells, took: () => told.splice(0) };
}

test("a server that the user stopped starts for the user alone", async () => {
  const { control, took } = controlled();
  await control.startIfWanted();
  await control.startIfWanted();
  assert.deepEqual([took(), control.client], [["starting", "running"], 1]);
  await control.stop();
  await control.startIfWanted();
  await control.restartIfWanted();
  assert.deepEqual([took(), control.client], [["closed 1", "stopped"], undefined]);
  await control.start();
  await control.restart();
  assert.deepEqual(took(), ["starting", "running", "closed 2", "starting", "running"]);
  assert.equal(control.client, 3);
});

test("a start and a stop that are asked for at once follow one another", async () => {
  const { control, took } = controlled();
  await Promise.all([control.start(), control.start(), control.stop()]);
  assert.deepEqual(took(), ["starting", "running", "closed 1", "stopped"]);
  await Promise.all([control.stop(), control.restart()]);
  assert.equal(control.state.kind, "running");
});

test("a failed start keeps its reason, and the next command tries again", async () => {
  const { control, took } = controlled("r8 was not found.", "thrown");
  await control.startIfWanted();
  assert.deepEqual(control.state, { kind: "failed", reason: "r8 was not found." });
  await control.startIfWanted();
  assert.deepEqual(control.state, { kind: "failed", reason: "thrown" });
  await control.startIfWanted();
  assert.deepEqual([took().at(-1), control.client], ["running", 1]);
});

test("a server that ended has no client, and tells nothing once another one runs", async () => {
  const { control, tells } = controlled();
  await control.start();
  tells[0]?.({ kind: "failed", reason: "ended" });
  assert.deepEqual([control.state.kind, control.client], ["failed", undefined]);
  await control.start();
  tells[0]?.({ kind: "failed", reason: "ended" });
  assert.deepEqual([control.state.kind, control.client], ["running", 2]);
});
