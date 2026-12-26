/**
 * Serves the built page at 127.0.0.1 alone: `node serve.ts <folder> [port] [--shared]`.
 * `--shared` sends the two headers that give the page shared memory, with which a stop
 * keeps the worker.
 */

import { createReadStream, statSync } from "node:fs";
import { createServer, type Server } from "node:http";
import { extname, resolve, sep } from "node:path";

const TYPES: Record<string, string> = {
  ".css": "text/css",
  ".html": "text/html",
  ".js": "text/javascript",
  ".mjs": "text/javascript",
  ".wasm": "application/wasm",
};

/** The server of the files under `folder`, and its address, at any free port by default. */
export async function serve(folder: string, isShared: boolean, port = 0) {
  const root = resolve(folder);
  const server: Server = createServer((request, response) => {
    const { pathname } = new URL(request.url ?? "/", "http://127.0.0.1");
    const file = resolve(root, `.${pathname === "/" ? "/index.html" : pathname}`);
    const isFile = file.startsWith(root + sep) && statSync(file, { throwIfNoEntry: false })?.isFile();
    if (!isFile) return void response.writeHead(404).end();
    if (isShared) {
      response.setHeader("Cross-Origin-Opener-Policy", "same-origin");
      response.setHeader("Cross-Origin-Embedder-Policy", "require-corp");
    }
    response.setHeader("Content-Type", TYPES[extname(file)] ?? "application/octet-stream");
    createReadStream(file).pipe(response);
  });
  await new Promise<void>((done) => server.listen(port, "127.0.0.1", done));
  const address = server.address();
  if (!address || typeof address === "string") throw new Error("the server has no port");
  return { server, address: `http://127.0.0.1:${address.port}/` };
}

if (import.meta.filename === process.argv[1]) {
  const [folder = "../target/web", port] = process.argv.slice(2).filter((a) => !a.startsWith("--"));
  const { address } = await serve(folder, process.argv.includes("--shared"), Number(port ?? 0));
  console.log(address);
}
