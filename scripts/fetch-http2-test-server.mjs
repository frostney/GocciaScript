// The HTTP/2 servers of scripts/fetch-e2e.sh, on Node.js's own implementation.
// Usage: node scripts/fetch-http2-test-server.mjs <port file> <certificate> <key>
// The port file holds the port of a server without a limit on the requests at once, and of one that allows one.
import { readFileSync, renameSync, writeFileSync } from "node:fs";
import { createSecureServer } from "node:http2";
import { gzipSync } from "node:zlib";

const [portFile, certificateFile, keyFile] = process.argv.slice(2);
const LARGE_BYTES = 3 * 1024 * 1024;
const SLOW_MILLISECONDS = 20;

let waiting = [];

function serve(request, response) {
  const url = new URL(request.url, "https://localhost");
  const port = String(request.socket.remotePort);
  response.setHeader("x-version", request.httpVersion);
  if (url.pathname === "/together") {
    // Answers once as many requests as ?count= are open, the last one first.
    waiting.push(() => response.end(port));
    if (waiting.length === Number(url.searchParams.get("count"))) {
      for (const answer of waiting.reverse()) answer();
      waiting = [];
    }
    return;
  }
  if (url.pathname === "/slow") {
    setTimeout(() => response.end("slow"), SLOW_MILLISECONDS);
    return;
  }
  if (url.pathname === "/large") {
    response.end(Buffer.alloc(LARGE_BYTES, "x"));
    return;
  }
  if (url.pathname === "/gzip") {
    response.setHeader("content-encoding", "gzip");
    response.end(gzipSync("unpacked"));
    return;
  }
  if (url.pathname === "/moved") {
    response.writeHead(302, { location: "/about" });
    response.end();
    return;
  }
  const body = [];
  request.on("data", (chunk) => body.push(chunk));
  request.on("end", () => {
    response.end(
      JSON.stringify({
        method: request.method,
        name: request.headers["x-name"],
        bytes: Buffer.concat(body).length,
        port,
      }),
    );
  });
}

function listen(settings) {
  const server = createSecureServer(
    { cert: readFileSync(certificateFile), key: readFileSync(keyFile), allowHTTP1: true, settings },
    serve,
  );
  return new Promise((resolve) => server.listen(0, "127.0.0.1", () => resolve(server.address().port)));
}

const ports = [await listen({}), await listen({ maxConcurrentStreams: 1 })];
// Renamed, so that whoever waits for the file finds the ports in it.
writeFileSync(`${portFile}.new`, `${ports.join(" ")}\n`);
renameSync(`${portFile}.new`, portFile);
