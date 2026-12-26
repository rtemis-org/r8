// The local address at which r8's prompts tell the extension what their statements gave.

import { lstatSync, mkdtempSync, unlinkSync } from "node:fs";
import * as net from "node:net";
import { tmpdir } from "node:os";
import * as path from "node:path";
import { createMessageConnection, type MessageConnection, SocketMessageReader, SocketMessageWriter } from "vscode-jsonrpc/node";

/** The first message of r8, which tells over one connection and `answers` over another. */
export type Hello = { secret: string; version: string; process: number; answers?: boolean };

/** How long a program that connects has for its first message, in milliseconds. */
const FIRST_WAIT = 5000;

/** An address that no other program has: a socket in a folder that only the user opens, or
 * a pipe of Windows. */
export function newAddress(): string {
  return process.platform === "win32"
    ? `\\\\.\\pipe\\r8-${crypto.randomUUID()}`
    : path.join(mkdtempSync(path.join(tmpdir(), "r8-")), "editor");
}

/** Whether the folder of `address` is still the user's alone. */
function isOwn(address: string): boolean {
  if (process.platform === "win32") {
    return true;
  }
  const folder = lstatSync(path.dirname(address), { throwIfNoEntry: false });
  return folder?.isDirectory() === true && folder.uid === process.getuid?.() && (folder.mode & 0o077) === 0;
}

export class Listener {
  readonly #server = net.createServer((socket) => this.#connect(socket));
  readonly #sockets = new Set<net.Socket>();
  readonly #take: (hello: Hello, method: string, message: never) => void;
  readonly #answer: (hello: Hello, connection: MessageConnection) => void;
  /** The secrets of the terminals. Any other connection is closed. */
  readonly secrets = new Set<string>();

  /** `take` gets each message that r8 tells, and `answer` each connection over which it
   * answers. */
  constructor(
    take: (hello: Hello, method: string, message: never) => void,
    answer: (hello: Hello, connection: MessageConnection) => void,
  ) {
    this.#take = take;
    this.#answer = answer;
  }

  /** Listens at `held`, the address of the window before it was loaded again, or at a new
   * one, and gives the address. */
  async listen(held?: string): Promise<string> {
    if (held !== undefined && isOwn(held)) {
      try {
        // The socket of an extension that ended without closing it.
        if (process.platform !== "win32" && !(await answers(held))) {
          unlinkSync(held);
        }
      } catch {
        // There is none.
      }
      if (await this.#bind(held).then(() => true, () => false)) {
        return held;
      }
    }
    const address = newAddress();
    await this.#bind(address);
    return address;
  }

  #bind(address: string): Promise<void> {
    return new Promise((resolve, reject) => {
      this.#server.once("error", reject);
      this.#server.listen(address, () => {
        this.#server.off("error", reject);
        resolve();
      });
    });
  }

  close(): void {
    this.#server.close();
    for (const socket of this.#sockets) {
      socket.destroy();
    }
  }

  #connect(socket: net.Socket): void {
    this.#sockets.add(socket);
    const connection = createMessageConnection(
      new SocketMessageReader(socket),
      new SocketMessageWriter(socket),
    );
    const late = setTimeout(() => socket.destroy(), FIRST_WAIT);
    let hello: Hello | undefined;
    connection.onNotification((method: string, message: unknown) => {
      if (hello !== undefined) {
        this.#take(hello, method, message as never);
        return;
      }
      clearTimeout(late);
      if (method === "r8/hello" && this.secrets.has((message as Hello).secret)) {
        hello = message as Hello;
        if (hello.answers === true) {
          this.#answer(hello, connection);
        }
      } else {
        socket.destroy();
      }
    });
    connection.onError(() => socket.destroy());
    connection.onClose(() => connection.dispose());
    socket.on("close", () => {
      clearTimeout(late);
      this.#sockets.delete(socket);
    });
    connection.listen();
  }
}

/** Whether a program listens at `address`. */
function answers(address: string): Promise<boolean> {
  return new Promise((resolve) => {
    const socket = net.connect(address, () => {
      socket.destroy();
      resolve(true);
    });
    socket.on("error", () => resolve(false));
  });
}
