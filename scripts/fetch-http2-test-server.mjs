// The HTTP/2 server of scripts/fetch-e2e.sh, on Node.js's own implementation.
// Usage: node scripts/fetch-http2-test-server.mjs <port file> <certificate> <key>
import { readFileSync, renameSync, writeFileSync } from "node:fs";
import { createSecureServer } from "node:http2";
import { gzipSync } from "node:zlib";

const [portFile, certificateFile, keyFile] = process.argv.slice(2);
const LARGE_BYTES = 3 * 1024 * 1024;

const server = createSecureServer({
  cert: readFileSync(certificateFile),
  key: readFileSync(keyFile),
  allowHTTP1: true,
});

let waiting = [];

server.on("request", (request, response) => {
  const url = new URL(request.url, "https://localhost");
  if (url.pathname === "/together") {
    // Answers once as many requests as ?count= are open, the last one first.
    waiting.push(response);
    if (waiting.length === Number(url.searchParams.get("count"))) {
      for (const each of waiting.reverse()) each.end(String(request.socket.remotePort));
      waiting = [];
    }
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
    response.setHeader("x-server", "http2");
    response.end(
      JSON.stringify({
        version: request.httpVersion,
        method: request.method,
        name: request.headers["x-name"],
        bytes: Buffer.concat(body).length,
        port: request.socket.remotePort,
      }),
    );
  });
});

server.listen(0, "127.0.0.1", () => {
  // Renamed, so that whoever waits for the file finds the port in it.
  writeFileSync(`${portFile}.new`, String(server.address().port));
  renameSync(`${portFile}.new`, portFile);
});
