/** The site the network tests ask: no test reaches the internet. */

import { createServer } from "node:http";

/** Starts it on a free port of this machine. `/slow` never answers. */
export async function startSite() {
  const waiting = new Map();
  const server = createServer((request, response) => {
    waiting.get(request.url)?.();
    if (request.url === "/slow") return;
    response.writeHead(200, {
      "access-control-allow-origin": "*",
      "x-method": request.method,
    });
    response.end(`site answers ${request.url}`);
  });
  await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  const host = `127.0.0.1:${server.address().port}`;
  return {
    host,
    url: `http://${host}`,
    /** Resolves when a script asks for `path`, which tells a test how far the script is. */
    asked: (path) => new Promise((resolve) => waiting.set(path, resolve)),
    async close() {
      server.closeAllConnections();
      await new Promise((resolve) => server.close(resolve));
    },
  };
}
